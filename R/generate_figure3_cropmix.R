# Figure 3: simulated crop water-yield relationships for wheat and canola on one irrigated field.
# Illustrates Section 4.2: under equal per-field quotas the marginal values differ, so moving water
# between the two fields raises joint net return. Two crops, to parallel the two-crop reallocation
# in Figure 2 and Equation 5.
#
# The field-year shown (site 170, 2019) was selected from the 2,052 site-years because both yield
# curves are monotone and the profit-maximising split is interior rather than at a grid corner.
#
# Output: manuscript/Figures2/cropmix_simulated.pdf (and .png)

rm(list = ls())
library(tidyverse)
library(glue)
library(priceR)
library(patchwork)

BASE  <- "./Data Main Analysis"
OUT   <- "./manuscript/Figures2"
YEARS <- 2018:2023

SITE  <- 170      # illustrative field
YEAR  <- 2019
QUOTA <- 150      # per-field quota, mm
TOTAL <- 300      # the two fields share this, mm
M3    <- 4.04686  # m3 per acre per mm
BU    <- c(wheat = 36.74 / 2.47, canola = 44.09 / 2.47)   # t/ha -> bu/ac

inflate_cols <- function(df, cols, country = "CA", to = 2023) {
  yrs <- df$year
  for (col in cols) df[[col]] <- adjust_for_inflation(df[[col]], yrs, country, to_date = to)
  df
}

# ── budgets: 2018-2023 means in 2023 CAD, as in Figures 4-8 ──────────────────
budget <- read.csv(glue("{BASE}/CropReturnDarkBrown.csv")) %>%
  inflate_cols(c("irri_cost_fix_ac", "irri_cost_var_ac", "price.bu")) %>%
  group_by(crop) %>%
  summarise(across(c(irri_cost_fix_ac, irri_cost_var_ac, price.bu), mean), .groups = "drop")

# ── simulated response for this field-year, interpolated to 1 mm ─────────────
# Linear interpolation to 1 mm matches the reallocation analysis (generate_figure7).
load_crop <- function(cr) {
  b     <- filter(budget, crop == cr)
  conv  <- BU[[cr]]
  price <- b$price.bu; cvar <- b$irri_cost_var_ac; cfix <- b$irri_cost_fix_ac
  read_csv(glue("{BASE}/merged_simulation_results_{cr}_marginal_{YEAR}_irrigation.csv"),
           show_col_types = FALSE) %>%
    filter(Site_ID == SITE) %>%
    arrange(Max_Irrigation_mm) %>%
    transmute(crop    = cr,
              water   = Total_Irrigation_mm,
              yield_t = Yield_tonne_per_ha,
              profit  = Yield_tonne_per_ha * conv * price -
                        (cvar * Total_Irrigation_mm * 0.03937 + cfix))
}
levels_raw <- map_dfr(c("wheat", "canola"), load_crop)

grid <- seq(min(levels_raw$water), max(levels_raw$water), by = 1)
curves <- map_dfr(c("wheat", "canola"), function(cr) {
  g <- filter(levels_raw, crop == cr)
  tibble(crop    = cr,
         water   = grid,
         yield_t = approx(g$water, g$yield_t, grid)$y,
         profit  = approx(g$water, g$profit,  grid)$y)
})

# ── marginal values: change in net return over a 40 mm window (Section 6.2) ──
# Each step's marginal value is assigned to the midpoint of that step and interpolated between
# midpoints, matching sim_mv_at() in estimate_water_production_function.R.
mv_at <- function(cr, x) {
  g <- filter(levels_raw, crop == !!cr)
  mid <- (g$water + lag(g$water)) / 2
  mv  <- (g$profit - lag(g$profit)) / ((g$water - lag(g$water)) * M3)
  approx(mid[-1], mv[-1], x, rule = 2)$y
}

# ── profit-maximising split of the shared TOTAL ──────────────────────────────
pf    <- function(cr, x) approx(filter(curves, crop == cr)$water,
                                filter(curves, crop == cr)$profit, x)$y
feas  <- grid[grid >= TOTAL - max(grid) & grid <= max(grid)]
joint <- map_dbl(feas, ~ pf("wheat", .x) + pf("canola", TOTAL - .x))
opt_w <- feas[which.max(joint)]
opt_c <- TOTAL - opt_w
gain  <- max(joint) - (pf("wheat", QUOTA) + pf("canola", QUOTA))

message(glue("site {SITE}, {YEAR}: optimum wheat {opt_w} / canola {opt_c} mm, ",
             "gain ${round(gain, 2)} per acre of each field"))
message(glue("  MV at the {QUOTA} mm quota : wheat ${round(mv_at('wheat', QUOTA), 2)} / ",
             "canola ${round(mv_at('canola', QUOTA), 2)}"))
message(glue("  MV at the optimum          : wheat ${round(mv_at('wheat', opt_w), 2)} / ",
             "canola ${round(mv_at('canola', opt_c), 2)}"))

# ── figure ───────────────────────────────────────────────────────────────────
OPT_COL <- "#b35806"
spec <- list(
  wheat  = list(ttl = "(a) Wheat",  col = "#c00000", opt = opt_w),
  canola = list(ttl = "(b) Canola", col = "#1f4e79", opt = opt_c))

panel <- function(cr) {
  s   <- spec[[cr]]
  g   <- filter(curves, crop == cr)
  yq  <- approx(g$water, g$yield_t, QUOTA)$y
  yo  <- approx(g$water, g$yield_t, s$opt)$y
  top <- max(g$yield_t)
  ggplot(g, aes(water, yield_t)) +
    geom_line(linewidth = 0.9, colour = s$col) +
    annotate("segment", x = QUOTA, xend = QUOTA, y = 0, yend = yq,
             linetype = "dashed", colour = "grey50") +
    annotate("segment", x = s$opt, xend = s$opt, y = 0, yend = yo,
             linetype = "dotted", colour = OPT_COL) +
    annotate("point", x = QUOTA, y = yq, size = 2.6, shape = 21,
             fill = "white", colour = "grey20", stroke = 0.9) +
    annotate("point", x = s$opt, y = yo, size = 2.6, colour = OPT_COL) +
    annotate("text", x = 8, y = top * 1.19, hjust = 0, size = 3.15, colour = "grey30",
             label = sprintf("%d mm quota:  MV = $%.2f per m³", QUOTA, mv_at(cr, QUOTA))) +
    annotate("text", x = 8, y = top * 1.08, hjust = 0, size = 3.15, colour = OPT_COL,
             label = sprintf("flexible %d mm:  MV = $%.2f per m³", s$opt, mv_at(cr, s$opt))) +
    expand_limits(y = c(0, top * 1.26)) +
    labs(title = s$ttl, x = "Applied irrigation water (mm)",
         y = "Yield (tonnes per hectare)") +
    theme_classic(base_size = 11) +
    theme(plot.title = element_text(size = 11, face = "plain"),
          panel.grid.major.y = element_line(colour = "grey93", linewidth = 0.3))
}

p <- panel("wheat") + panel("canola")
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
ggsave(glue("{OUT}/cropmix_simulated.pdf"), p, width = 9, height = 4.1, device = cairo_pdf)
ggsave(glue("{OUT}/cropmix_simulated.png"), p, width = 9, height = 4.1, dpi = 200)
message(glue("written: {OUT}/cropmix_simulated.pdf"))
