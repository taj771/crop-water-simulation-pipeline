# Water production functions fitted to the AquaCrop-OS simulations.
# For each crop: Y_itq = a_it + b1 * W_itq + b2 * W_itq^2 + e_itq, with field-year fixed effects a_it,
# where Y is yield (t/ha) and W the seasonal irrigation actually applied (mm). Each field-year contributes
# the rain-fed run (wheat and canola), the quota runs, and the full-irrigation run, all with the same setup.
# Also reports the simulated marginal value between consecutive irrigation levels (Equation 5) and draws
# a figure of simulated yield-water relationships and marginal values (not used in the manuscript; see RB.2).

suppressMessages({
  library(tidyverse)
  library(fixest)
  library(glue)
  library(priceR)
  library(patchwork)
})

BASE    <- "./Data Main Analysis"
YEARS   <- 2018:2023
OUT_TAB <- Sys.getenv("WPF_TAB", "./results/Tables/water_production_function.csv")
OUT_FIG <- Sys.getenv("WPF_FIG", "./manuscript/Figures2/fig_simulated_mv.png")
Q0      <- 150   # per-field quota in the flexible allocation scenario (mm)
M3_PER_ACRE_INCH <- 25.4 * 4046.86 / 1000   # 102.79 m3

# ── simulated yields ──────────────────────────────────────────────────────────

read_quota <- function(crop) {
  map_dfr(YEARS, ~ read_csv(glue("{BASE}/merged_simulation_results_{crop}_marginal_{.x}_irrigation.csv"),
                            show_col_types = FALSE) %>% mutate(year = .x)) %>%
    transmute(year, site = Site_ID, level = as.character(Max_Irrigation_mm),
              W = Total_Irrigation_mm, Y = Yield_tonne_per_ha)
}

read_rainfed <- function(crop) {
  map_dfr(YEARS, ~ read_csv(glue("{BASE}/{crop}_rainfed_{.x}.csv"), show_col_types = FALSE) %>%
            mutate(year = .x)) %>%
    transmute(year, site = Site, level = "rain-fed", W = 0, Y = `Dry yield (tonne/ha)`)
}

read_full <- function(crop) {
  ycol <- if (crop == "potato") "Fresh yield (tonne/ha)" else "Dry yield (tonne/ha)"
  map_dfr(YEARS, ~ read_csv(glue("{BASE}/{crop}_netirridemand_{.x}.csv"), show_col_types = FALSE) %>%
            mutate(year = .x)) %>%
    transmute(year, site = Site, level = "full", W = `Seasonal irrigation (mm)`, Y = .data[[ycol]])
}

sim <- map_dfr(c("wheat", "canola", "potato"), function(crop) {
  bind_rows(if (crop != "potato") read_rainfed(crop), read_quota(crop), read_full(crop)) %>%
    mutate(crop = crop)
}) %>% filter(is.finite(Y), is.finite(W))

# ── prices and pumping cost: 2018-2023 averages in 2023 CAD (as in Figures 3-5) ─

infl <- function(x, yr) adjust_for_inflation(x, yr, "CA", to_date = 2023)

prices <- bind_rows(
  read.csv(glue("{BASE}/CropReturnDarkBrown.csv")) %>%
    mutate(price = infl(price.bu, year), c_in = infl(irri_cost_var_ac, year)) %>%
    group_by(crop) %>% summarise(price = mean(price), c_in = mean(c_in), .groups = "drop") %>%
    mutate(price_t = price * if_else(crop == "wheat", 36.74, 44.09)),      # $/bu -> $/t
  read.csv(glue("{BASE}/CropReturnPotato.csv")) %>%
    mutate(price = infl(price.ton, year), c_in = infl(irri_cost_var_ac, year)) %>%
    summarise(price_t = mean(price), c_in = mean(c_in)) %>% mutate(crop = "potato")
) %>%
  transmute(crop, price_t, c_m3 = c_in / M3_PER_ACRE_INCH)

# ── simulated marginal values between consecutive levels (Equation 5) ─────────
# Yield in t/ha and water in mm: 1 mm on 1 ha = 10 m3.

levels_mean <- sim %>%
  group_by(crop, level) %>%
  summarise(W = mean(W), Y = mean(Y), .groups = "drop") %>%
  arrange(crop, W)

steps <- levels_mean %>%
  left_join(prices, by = "crop") %>%
  group_by(crop) %>%
  mutate(W_mid = (W + lag(W)) / 2,
         mv    = price_t * (Y - lag(Y)) / (W - lag(W)) / 10 - c_m3) %>%
  filter(!is.na(mv)) %>% ungroup()

sim_mv_at <- function(crop, w) with(filter(steps, crop == !!crop), approx(W_mid, mv, xout = w)$y)

# ── quadratic water production function ───────────────────────────────────────

fits <- sim %>% split(.$crop) %>%
  map(~ feols(Y ~ W + I(W^2) | site^year, data = .x, cluster = ~site))

tab <- imap_dfr(fits, function(f, crop) {
  ct <- coeftable(f)
  p  <- filter(prices, crop == !!crop)
  b1 <- ct["W", 1]; b2 <- ct["I(W^2)", 1]
  tibble(crop,
         b1_per100mm = 100 * b1,  se_b1 = 100 * ct["W", 2],
         b2_per100mm2 = 1e4 * b2, se_b2 = 1e4 * ct["I(W^2)", 2],
         within_r2 = unname(r2(f, "wr2")), n = nobs(f),
         w_full_mean = mean(sim$W[sim$crop == crop & sim$level == "full"]),
         fitted_mv_150 = p$price_t * (b1 + 2 * b2 * Q0) / 10 - p$c_m3,
         simulated_mv_150 = sim_mv_at(crop, Q0))
})

dir.create(dirname(OUT_TAB), showWarnings = FALSE, recursive = TRUE)
write_csv(tab, OUT_TAB)
print(tab %>% mutate(across(where(is.numeric), ~ signif(.x, 4))), width = Inf)
cat("\nSimulated marginal values by step ($/m3):\n")
print(steps %>% transmute(crop, level, W_mid = round(W_mid), mv = round(mv, 3)) %>% as.data.frame(), row.names = FALSE)

# ── figure: simulated yield-water relationships and marginal values ──────────

cols   <- c(Potato = "goldenrod3", Canola = "firebrick3", Wheat = "springgreen4")
labcap <- function(x) factor(str_to_title(x), levels = names(cols))

rel <- sim %>%
  group_by(crop, year, site) %>% mutate(rel_y = 100 * Y / Y[level == "full"][1]) %>%
  group_by(crop, level) %>% summarise(W = mean(W), rel_y = mean(rel_y), .groups = "drop") %>%
  mutate(crop = labcap(crop))

theme_fig <- theme_classic(base_size = 12) +
  theme(legend.position = "inside", legend.position.inside = c(0.8, 0.25), legend.title = element_blank())

pA <- ggplot(rel, aes(W, rel_y, colour = crop)) +
  geom_vline(xintercept = Q0, linetype = "dotted", colour = "grey40") +
  geom_line(linewidth = 0.9) + geom_point(size = 1.6) +
  scale_colour_manual(values = cols) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(x = "Seasonal irrigation water applied (mm)", y = "Yield (% of full-irrigation yield)") +
  theme_fig

pB <- steps %>% mutate(crop = labcap(crop)) %>%
  ggplot(aes(W_mid, mv, colour = crop)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_vline(xintercept = Q0, linetype = "dotted", colour = "grey40") +
  geom_line(linewidth = 0.9) + geom_point(size = 1.6) +
  scale_colour_manual(values = cols) +
  labs(x = "Seasonal irrigation water applied (mm)",
       y = expression("Marginal value of water ($ m"^{-3}*")")) +
  theme_fig + theme(legend.position.inside = c(0.8, 0.8))

dir.create(dirname(OUT_FIG), showWarnings = FALSE, recursive = TRUE)
ggsave(OUT_FIG, (pA | pB) + plot_annotation(tag_levels = "A"), width = 11, height = 4.5, dpi = 300)
