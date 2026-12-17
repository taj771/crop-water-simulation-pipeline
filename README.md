# Crop–Water Simulation Pipeline

Replication data and code for:

> Jayalath, T. A. and Lloyd-Smith, P. "The Economic Value of Irrigation Water
> under Policy and Environmental Changes." *Journal of Water Economics*
> (accepted 2026).

The pipeline estimates the economic value of irrigation water by simulating
crop yield–water response at field scale and valuing the difference between
irrigated and rain-fed net revenue. It then solves for the profit-maximising
allocation of a fixed water budget across crops, under both historical and
projected climate.

## Pipeline

```
 gridded climate + soil          process-based simulation        economic analysis
┌──────────────────────┐        ┌──────────────────────┐        ┌──────────────────┐
│ ERA5-Land  (hist.)   │        │ AquaCrop-OS          │        │ net revenue      │
│ CanDCS-U6  (proj.)   │──────▶ │ yield = f(water)     │──────▶ │ average value    │
│ SoilGrids  (soil)    │        │ per site/year/crop   │        │ marginal value   │
└──────────────────────┘        └──────────────────────┘        │ optimal alloc.   │
      R/era5_*.R                   python/simulate_*.py          └──────────────────┘
      R/extract_soilgrids.R        (local or Databricks)               R/
```

**Scale.** 342 irrigated ERA5-Land grid cells (0.1°, ~9 km) intersecting the
Lake Diefenbaker Irrigation Development Area × 6 years (2018–2023) × 3 crops
(wheat, canola, potato), each simulated across a sweep of irrigation levels —
10–190 mm in 20 mm steps for wheat and canola, 10–260 mm in 10 mm steps for
potato, whose response curve is steeper early. Roughly 94,000 crop-season
simulations, plus rain-fed baselines and the 2030–2050 climate projections.

Site-specific soil texture comes from SoilGrids at 250 m; planting dates are
derived per site and year from a thermal-threshold rule on ERA5-Land
temperatures. Reference evapotranspiration uses FAO-56 Penman–Monteith with
site-specific wind speed rather than a climatological constant.

## Layout

| Path | Contents |
|------|----------|
| `python/` | AquaCrop-OS simulation. `config.py` holds crop parameters, years and the irrigation sweep; `simulate_*.py` run the sweeps locally (joblib) or on Databricks |
| `R/` | Data preparation (`era5_*.R`, `extract_soilgrids.R`, `fetch_crop_budgets.R`), analysis, and the figure scripts |
| `CanDCSU6_results/` | CanDCS-U6 simulation output, original precipitation |
| `CanDCSU6_results_consistent/` | CanDCS-U6 output, reduced-precipitation scenario |
| `scripts/` | Manuscript build pipeline (see note below) |
| `databricks.yml` | Databricks bundle for the heavy simulation sweeps |

## Figures in the paper

| Figure | Script |
|--------|--------|
| 1 — Study area | `R/generate_studyarea_map.R` |
| 2 — Two-crop allocation diagram | `R/generate_figure7_graphexplain.R` |
| 3 — Simulated crop mix | `R/generate_figure3_cropmix.R` |
| 4 — Precipitation and irrigation use | `R/generate_figure2.R` |
| 5 — Average value of irrigation water | `R/generate_figure3_avg_shadow_price.R` |
| 6 — Average value, spatial | `R/generate_figure4_shadow_price_map.R` |
| 7 — Marginal value curves | `R/generate_figure5_marginal_value.R` |
| 8 — Reallocation benefits | `R/generate_figure7_reallocation_benefits.R` |
| 9 — Reduced-precipitation scenario | `R/generate_figure8_climate_consistent.R` |
| A1 — Reallocation mechanism | `R/generate_figure8_climate_consistent.R` |

Yield validation against ICDC benchmarks: `R/validate_aquacrop_yields.R`.

## Data

Input data is **not redistributed here** — all of it is public, and the
primary sources are authoritative:

| Source | Used for |
|--------|----------|
| [ERA5-Land](https://cds.climate.copernicus.eu/) (Copernicus) | Daily weather, 2018–2023 |
| [CanDCS-U6](https://climatedata.ca/) (CCCma) | SSP2-4.5 projections, 2030–2050 |
| [SoilGrids](https://soilgrids.org/) | Soil hydraulic properties and texture |
| Saskatchewan Crop Planning Guide; ICDC Irrigation Economics and Agronomics | Crop budgets, prices and costs |

`R/era5_download.R` and `python/download_candscu6_pavics.py` retrieve the
climate inputs; `R/extract_soilgrids.R` and `R/fetch_crop_budgets.R` the rest.

## Running it

```bash
# Python
pip install aquacrop pandas numpy scipy joblib

# Heavy sweeps on Databricks
databricks bundle deploy
databricks bundle run simulate_marginal
```

```r
# R — see utils.R for the package list
source("R/Run All.R")
```

`python/old_code/` holds superseded CMIP5/CanESM5 scripts, kept for provenance.

## A note on `scripts/`

`scripts/` builds the *manuscript*, not the results: it converts the LaTeX
source to the journal's template and produces a Word copy for co-author
review. It operates on a `manuscript/` directory that is not distributed here,
so these are documentation of how the submission was produced rather than
runnable code.

## License

Code is available for reuse with attribution. Please cite the paper above.
