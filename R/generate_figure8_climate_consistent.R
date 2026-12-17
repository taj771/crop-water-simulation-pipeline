# Figure 8: net benefit of flexible over rigid irrigation water allocation under projected climate
# (CanDCS-U6, SSP2-4.5, 20% reduced precipitation), from the consistent re-simulation
# (python/simulate_candscu6_consistent.py -> CanDCSU6_results_consistent/RedPrcp).
# Same method as Figure 7 (generate_figure7_reallocation_benefits.R): 2018-2023 average prices and
# costs in 2023 CAD (Data Main Analysis budget files), variable-cost profit, per-site interpolation to
# 1 mm, grid search at 1 mm (two-crop) and 5 mm (three-crop), rigid = 150 mm per crop, benefits capped
# at 100% per site-year.
# Also rebuilds the appendix mechanism figure (median gross revenue, rigid vs flexible, three-crop).

rm(list = ls())
suppressMessages({
  library(tidyverse)
  library(glue)
  library(priceR)
  library(patchwork)
})

BASE    <- "./Data Main Analysis"
CLIM    <- "./CanDCSU6_results_consistent/RedPrcp"
YEARS   <- c(2031, 2044, 2050)
FIG_DIR <- "./manuscript/Figures2"
TAB_DIR <- "./results/Tables"

YEAR_LABS <- c("2031" = "Driest\n(2031, P5)", "2044" = "Average\n(2044, P50)",
               "2050" = "Wettest\n(2050, P95)")
year_cols <- setNames(c("#d73027", "#f4a582", "#4575b4"), YEAR_LABS)

# ── crop budgets (as in Figure 7) ─────────────────────────────────────────────

inflate_cols <- function(df, cols, country = "CA", to = 2023) {
  yrs <- df$year
  for (col in cols) df[[col]] <- adjust_for_inflation(df[[col]], yrs, country, to_date = to)
  df
}

budget_grain <- read.csv(glue("{BASE}/CropReturnDarkBrown.csv")) %>%
  inflate_cols(c("irri_cost_var_ac", "price.bu")) %>%
  group_by(crop) %>%
  summarise(across(c(irri_cost_var_ac, price.bu), mean), .groups = "drop")
bw <- filter(budget_grain, crop == "wheat")
bc <- filter(budget_grain, crop == "canola")

bp <- read.csv(glue("{BASE}/CropReturnPotato.csv")) %>%
  inflate_cols(c("irri_cost_var_ac", "price.ton")) %>%
  summarise(across(c(irri_cost_var_ac, price.ton), mean))

# ── per-site profit and revenue (variable cost only), interpolated to 1 mm ────

load_site <- function(crop, yr) {
  prefix <- c(wheat = "Wheat", canola = "Canola", potato = "Potato")[[crop]]
  d <- read_csv(glue("{CLIM}/{prefix}CanDCSU6_RedPrcp{yr}.csv"), show_col_types = FALSE)
  if (crop == "potato") {
    rev <- d$Yield_tonne_per_ha / 2.47 * bp$price.ton
    cv  <- bp$irri_cost_var_ac
  } else {
    b    <- if (crop == "wheat") bw else bc
    conv <- if (crop == "wheat") 36.74 else 44.09
    rev  <- d$Yield_tonne_per_ha * conv / 2.47 * b$price.bu
    cv   <- b$irri_cost_var_ac
  }
  d %>%
    mutate(revenue = rev, profit = rev - cv * Total_Irrigation_mm * 0.03937) %>%
    arrange(Site_ID, Max_Irrigation_mm) %>%
    group_by(Site_ID) %>%
    reframe(
      irr     = seq(min(Max_Irrigation_mm), max(Max_Irrigation_mm), by = 1),
      profit  = approx(Max_Irrigation_mm, profit,  xout = irr)$y,
      revenue = approx(Max_Irrigation_mm, revenue, xout = irr)$y
    )
}

# ── two-crop allocation (300 mm pooled) ───────────────────────────────────────

process_two_crop <- function(yr) {
  w <- load_site("wheat", yr)  %>% rename(w_irr = irr, w_profit = profit, w_rev = revenue)
  c <- load_site("canola", yr) %>% rename(c_irr = irr, c_profit = profit, c_rev = revenue)
  best <- expand.grid(w_irr = seq(10, 190, 1), c_irr = seq(10, 190, 1),
                      Site_ID = intersect(unique(w$Site_ID), unique(c$Site_ID))) %>%
    filter(w_irr + c_irr <= 300) %>%
    left_join(w, by = c("Site_ID", "w_irr")) %>%
    left_join(c, by = c("Site_ID", "c_irr")) %>%
    mutate(total_profit = w_profit + c_profit) %>%
    drop_na(total_profit) %>%
    group_by(Site_ID) %>%
    slice_max(total_profit, n = 1, with_ties = FALSE) %>%
    ungroup()
  s1 <- w %>% filter(w_irr == 150) %>% select(Site_ID, s1_w = w_profit) %>%
    left_join(c %>% filter(c_irr == 150) %>% select(Site_ID, s1_c = c_profit), by = "Site_ID")
  best %>%
    left_join(s1, by = "Site_ID") %>%
    transmute(Site_ID, year = yr, wheat_irrigation = w_irr, canola_irrigation = c_irr,
              s1 = s1_w + s1_c, s2 = total_profit, net_benefit = s2 - s1,
              net_benefit_percent_raw = net_benefit / abs(s1) * 100,
              net_benefit_percent = pmin(net_benefit_percent_raw, 100))
}

# ── three-crop allocation (450 mm pooled) ─────────────────────────────────────

process_three_crop <- function(yr) {
  w <- load_site("wheat", yr); c <- load_site("canola", yr); p <- load_site("potato", yr)
  sites <- Reduce(intersect, list(unique(w$Site_ID), unique(c$Site_ID), unique(p$Site_ID)))
  grid <- expand.grid(w_irr = seq(10, 190, 5), c_irr = seq(10, 190, 5), p_irr = seq(10, 250, 5)) %>%
    filter(w_irr + c_irr + p_irr <= 450)
  map_dfr(sites, function(sid) {
    ws <- filter(w, Site_ID == sid); cs <- filter(c, Site_ID == sid); ps <- filter(p, Site_ID == sid)
    best <- grid %>%
      left_join(select(ws, w_irr = irr, w_profit = profit, w_rev = revenue), by = "w_irr") %>%
      left_join(select(cs, c_irr = irr, c_profit = profit, c_rev = revenue), by = "c_irr") %>%
      left_join(select(ps, p_irr = irr, p_profit = profit, p_rev = revenue), by = "p_irr") %>%
      mutate(total_profit = w_profit + c_profit + p_profit) %>%
      drop_na(total_profit) %>%
      slice_max(total_profit, n = 1, with_ties = FALSE)
    at150 <- function(s, col) approx(s$irr, s[[col]], xout = 150)$y
    s1 <- at150(ws, "profit") + at150(cs, "profit") + at150(ps, "profit")
    tibble(Site_ID = sid, year = yr,
           wheat_irrigation = best$w_irr, canola_irrigation = best$c_irr, potato_irrigation = best$p_irr,
           s1 = s1, s2 = best$total_profit, net_benefit = best$total_profit - s1,
           net_benefit_percent_raw = (best$total_profit - s1) / abs(s1) * 100,
           net_benefit_percent = pmin(net_benefit_percent_raw, 100),
           rev_rigid = at150(ws, "revenue") + at150(cs, "revenue") + at150(ps, "revenue"),
           rev_flex  = best$w_rev + best$c_rev + best$p_rev)
  })
}

cat("Running two-crop allocation (1 mm grid)...\n")
df2 <- map_dfr(YEARS, process_two_crop)
cat("Running three-crop allocation (5 mm grid)...\n")
df3 <- map_dfr(YEARS, process_three_crop)

dir.create(TAB_DIR, showWarnings = FALSE, recursive = TRUE)
write_csv(df2, file.path(TAB_DIR, "reallocation_climate_2crop_site_level.csv"))
write_csv(df3, file.path(TAB_DIR, "reallocation_climate_3crop_site_level.csv"))

# ── key numbers ───────────────────────────────────────────────────────────────

summ <- function(df) {
  df %>% group_by(year) %>% summarise(
    n = n(),
    median_pct     = round(median(net_benefit_percent, na.rm = TRUE), 1),
    mean_pct       = round(mean(net_benefit_percent, na.rm = TRUE), 1),
    median_raw_pct = round(median(net_benefit_percent_raw, na.rm = TRUE), 1),
    share_at_cap   = round(mean(net_benefit_percent_raw >= 100, na.rm = TRUE) * 100, 1),
    median_gain_ac = round(median(net_benefit, na.rm = TRUE), 0),
    median_rigid_profit_ac = round(median(s1, na.rm = TRUE), 0),
    pct_positive   = round(mean(net_benefit > 0, na.rm = TRUE) * 100, 1),
    .groups = "drop")
}
cat("\n=== Two-crop (wheat-canola, 300 mm) ===\n");        print(as.data.frame(summ(df2)))
cat("\n=== Three-crop (wheat-canola-potato, 450 mm) ===\n"); print(as.data.frame(summ(df3)))
cat("\n=== Median optimal allocation, three-crop (mm) ===\n")
print(as.data.frame(df3 %>% group_by(year) %>% summarise(across(ends_with("_irrigation"), median), .groups = "drop")))
cat("\n=== Median optimal allocation, two-crop (mm) ===\n")
print(as.data.frame(df2 %>% group_by(year) %>% summarise(across(ends_with("_irrigation"), median), .groups = "drop")))
rev_med <- df3 %>% group_by(year) %>% summarise(
  rigid_med = median(rev_rigid, na.rm = TRUE), flex_med = median(rev_flex, na.rm = TRUE),
  benefit_med = median(rev_flex - rev_rigid, na.rm = TRUE), .groups = "drop")
cat("\n=== Median gross revenue, three-crop (CAD/ac) ===\n"); print(as.data.frame(mutate(rev_med, across(-year, round))))

# ── Figure 8 (same style as before) ───────────────────────────────────────────

make_panel <- function(df, panel_lab) {
  df %>%
    mutate(year_lab = factor(YEAR_LABS[as.character(year)], levels = YEAR_LABS)) %>%
    ggplot(aes(x = year_lab, y = net_benefit, fill = year_lab)) +
    geom_boxplot(width = 0.55, outlier.size = 0.6, outlier.alpha = 0.4, linewidth = 0.4) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = 0.4) +
    scale_fill_manual(values = year_cols) +
    scale_y_continuous(labels = scales::dollar_format()) +
    labs(tag = panel_lab,
         x = "Representative climate year (growing-season precipitation quantile)",
         y = "Net benefit of flexible allocation\n(2023 CAD per acre, summed over crops)") +
    theme_bw(base_size = 11) +
    theme(legend.position = "none", panel.grid.minor = element_blank(),
          axis.text.x = element_text(size = 10), plot.tag = element_text(face = "bold", size = 11))
}
ggsave(file.path(FIG_DIR, "fig_redprcp_main.png"),
       make_panel(df2, "A") | make_panel(df3, "B"), width = 12, height = 6, dpi = 300)
cat("\nSaved:", file.path(FIG_DIR, "fig_redprcp_main.png"), "\n")

# ── appendix mechanism figure (median gross revenue, three-crop) ──────────────

bar_df <- rev_med %>%
  mutate(year_lab = factor(YEAR_LABS[as.character(year)], levels = YEAR_LABS)) %>%
  pivot_longer(c(rigid_med, flex_med), names_to = "allocation", values_to = "revenue") %>%
  mutate(allocation = factor(allocation, levels = c("rigid_med", "flex_med"),
                             labels = c("Rigid (equal 150 mm per crop)", "Flexible (optimal reallocation)")))
lab_df <- rev_med %>%
  mutate(year_lab = factor(YEAR_LABS[as.character(year)], levels = YEAR_LABS),
         label = paste0("+$", round(benefit_med), "/ac"))
p_mech <- ggplot(bar_df, aes(x = year_lab, y = revenue, fill = allocation)) +
  geom_col(position = position_dodge(0.72), width = 0.65, colour = "grey25", linewidth = 0.3) +
  geom_text(data = lab_df, aes(x = year_lab, y = flex_med + max(rev_med$flex_med) * 0.04, label = label),
            inherit.aes = FALSE, size = 3.2, colour = "grey15", vjust = 0) +
  scale_fill_manual(values = c("Rigid (equal 150 mm per crop)" = "#d73027",
                               "Flexible (optimal reallocation)" = "#4575b4"), name = NULL) +
  scale_y_continuous(labels = scales::dollar_format(suffix = "/ac"), expand = expansion(mult = c(0, 0.20))) +
  labs(x = "Representative climate year (growing-season precipitation quantile)",
       y = "Median gross revenue (CAD/ac)") +
  theme_bw(base_size = 12) +
  theme(legend.position = "top", legend.text = element_text(size = 11),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        axis.text.x = element_text(size = 11))
ggsave(file.path(FIG_DIR, "fig_mechanism_final.png"), p_mech, width = 9, height = 6, dpi = 300)
cat("Saved:", file.path(FIG_DIR, "fig_mechanism_final.png"), "\n")
