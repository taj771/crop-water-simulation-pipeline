"""
Consistent re-simulation of the CanDCS-U6 climate quota runs (SSP2-4.5, 20% reduced precipitation).

Why: the original climate result files (CanDCSU6_results/) merged several runs with different quota
levels, yield columns, and settings (a single soil type and a fixed May 1 planting date). This script
re-runs them with the same set-up as the historical quota runs (simulate_marginal.py):
  - site-specific soils (Data/ERA5/era5_soil_types.csv), mapped to AquaCrop-OS names as before;
  - planting dates held at each site's 2018-2023 average (the thermal-rule dates of R/era5_planting_dates.R
    used in the historical runs), so management is fixed at historical practice and only the weather changes;
  - 70% initial soil water, the same crop parameters (config.CROPS), and the same harvest dates;
  - the optimiser settings of the historical Databricks run (simulate_marginal_databricks.py): 4 random
    starting points, then Nelder-Mead on the four soil-moisture thresholds capped at 60 evaluations, with a
    3-minute timeout per task;
  - the quota levels of the historical files used in the paper: wheat and canola 10-190 mm (20 mm steps),
    potato 10-250 mm (40 mm steps);
  - fresh yield for potato and dry yield for wheat and canola.

Output ({OUT}/RedPrcp/):
  {Crop}CanDCSU6_RedPrcp{year}.csv  columns Site_ID, Max_Irrigation_mm, Yield_tonne_per_ha, Total_Irrigation_mm
  planting_dates_RedPrcp.csv        planting dates used for each site and year
  task_timing.csv                   seconds per optimisation task (for run-time estimates)
Each quota level is saved as it finishes (parts/), so an interrupted run resumes where it stopped.

Usage:
  python simulate_candscu6_consistent.py                                   # full run
  python simulate_candscu6_consistent.py --sites 1-5 --years 2044 --out ../CanDCSU6_results_consistent_test
"""
import argparse
import gc
import os
import signal
import time

import numpy as np
import pandas as pd
from joblib import Parallel, delayed
from scipy.optimize import fmin
from aquacrop import AquaCropModel, Soil, Crop, InitialWaterContent, IrrigationManagement
from aquacrop.utils import prepare_weather

from config import SOIL_CSV, SOIL_TYPE, CROPS, PLANT_CSV

HERE = os.path.dirname(os.path.abspath(__file__))
ONEDRIVE_BASE = (
    "/Users/tharakajayalath/Library/CloudStorage"
    "/OneDrive-UniversityofSaskatchewan"
    "/Chapter II-IrrigationValue/Chapter-II/AquaCropOPSyData"
)
CLIMATE_CSV = os.path.join(
    ONEDRIVE_BASE,
    "ClimateData/CMIP6/ClimateProjforAquaCrop/CMIP245_ET_candscu6_CanESM5_20redPrcp.csv",
)
SCENARIO = "RedPrcp"
WEATHER_DIR = os.path.join(HERE, "ClimateData_CanDCSU6_RedPrcp")

LEVELS = {
    "wheat":  list(range(10, 210, 20)),   # 10, 30, ..., 190 mm
    "canola": list(range(10, 210, 20)),
    "potato": list(range(10, 290, 40)),   # 10, 50, ..., 250 mm
}
FILE_PREFIX = {"wheat": "Wheat", "canola": "Canola", "potato": "Potato"}

# Optimiser settings of the historical quota runs (simulate_marginal_databricks.py)
N_STARTS = 4          # random starting points
MAX_FUN = 60          # Nelder-Mead evaluations
TASK_TIMEOUT = 180    # seconds; a hung AquaCrop task is dropped

# ── site soils (as in simulate_marginal.py) ───────────────────────────────────
_sdf = pd.read_csv(SOIL_CSV)[["grid_id", "soil_type"]]
SITE_SOIL = dict(zip(_sdf["grid_id"], _sdf["soil_type"]))
_SOIL_MAP = {"SiltyClayLoam": "SiltClayLoam", "SiltyClay": "SiltClay",
             "Silt": "SiltLoam", "Sandy": "LoamySand"}

# ── planting dates: each site's 2018-2023 average ─────────────────────────────
# The historical runs use the thermal-rule dates of R/era5_planting_dates.R for each site and year.
# For the projected years, planting is held at each site's 2018-2023 average date for each crop.
def historical_mean_planting(plant_csv=PLANT_CSV):
    df = pd.read_csv(plant_csv)
    out = {}
    for crop in LEVELS:
        doy = pd.to_datetime(df[f"{crop}_plant"]).dt.dayofyear
        mean_doy = doy.groupby(df["site"]).mean().round().astype(int)
        for site, d in mean_doy.items():
            out.setdefault(site, {})[crop] = (pd.Timestamp("2021-01-01") + pd.Timedelta(days=int(d) - 1)).strftime("%m/%d")
    return out


# ── model runner (as in simulate_marginal.py) ─────────────────────────────────
def make_crop(params):
    kw = {k: v for k, v in params.items() if k != "crop_type"}
    return Crop(params["crop_type"], **kw)


def run_model(smts, max_irr, year, wdf, crop_params, site_id, plant_md):
    soil_name = SITE_SOIL.get(site_id, SOIL_TYPE)
    soil_name = _SOIL_MAP.get(soil_name, soil_name)
    params_local = {**crop_params, "planting_date": plant_md}
    model = AquaCropModel(
        f"{year}/{plant_md}", f"{year}/{crop_params['harvest_date']}",
        wdf, Soil(soil_name), make_crop(params_local),
        irrigation_management=IrrigationManagement(irrigation_method=1, SMT=smts, MaxIrrSeason=max_irr),
        initial_water_content=InitialWaterContent(wc_type="Pct", value=[70]),
    )
    model.run_model(till_termination=True)
    return model.get_simulation_results()


def evaluate(smts, max_irr, year, wdf, crop_params, site_id, plant_md, test=False):
    out = run_model(smts, max_irr, year, wdf, crop_params, site_id, plant_md)
    ycol = "Fresh yield (tonne/ha)" if crop_params["crop_type"] == "Potato" else "Dry yield (tonne/ha)"
    yld = out[ycol].mean()
    tirr = out["Seasonal irrigation (mm)"].mean()
    return (yld, tirr) if test else -yld


def process_task(site_id, crop, max_irr, year, wdf, plant_md):
    t0 = time.time()
    crop_params = CROPS[crop]
    signal.signal(signal.SIGALRM, _timeout_handler)
    signal.alarm(TASK_TIMEOUT)
    try:
        # reproducible random starts (the historical runs were unseeded; the method is unchanged)
        np.random.seed(site_id * 100003 + max_irr * 101 + year + list(LEVELS).index(crop))
        x0list = np.random.rand(N_STARTS, 4) * 100
        losses = [evaluate(x, max_irr, year, wdf, crop_params, site_id, plant_md) for x in x0list]
        x0 = x0list[np.argmin(losses)]
        smts = fmin(evaluate, x0, args=(max_irr, year, wdf, crop_params, site_id, plant_md),
                    disp=False, maxfun=MAX_FUN).reshape(4)
        yld, tirr = evaluate(smts, max_irr, year, wdf, crop_params, site_id, plant_md, test=True)
        signal.alarm(0)
        return {"Site_ID": site_id, "Max_Irrigation_mm": max_irr, "Yield_tonne_per_ha": yld,
                "Total_Irrigation_mm": tirr, "seconds": time.time() - t0}
    except (Exception, TimeoutError) as e:  # noqa: BLE001
        signal.alarm(0)
        print(f"    FAILED site={site_id} crop={crop} max_irr={max_irr} year={year}: {e}", flush=True)
        return None


def _timeout_handler(signum, frame):
    raise TimeoutError("AquaCrop task timeout")


def parse_sites(spec, available):
    if spec == "all":
        return sorted(available)
    out = []
    for part in spec.split(","):
        a, _, b = part.partition("-")
        out += list(range(int(a), int(b) + 1)) if b else [int(a)]
    return [s for s in out if s in available]


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--sites", default="all", help='e.g. "all", "1-5", "1,7,20"')
    ap.add_argument("--years", default="2031,2044,2050")
    ap.add_argument("--crops", default="wheat,canola,potato")
    ap.add_argument("--n-jobs", type=int, default=max(1, (os.cpu_count() or 2) - 1))
    ap.add_argument("--out", default=os.path.join(HERE, "..", "CanDCSU6_results_consistent"))
    args = ap.parse_args()

    years = [int(y) for y in args.years.split(",")]
    crops = args.crops.split(",")
    out_dir = os.path.join(args.out, SCENARIO)
    parts_dir = os.path.join(out_dir, "parts")
    os.makedirs(parts_dir, exist_ok=True)
    os.makedirs(WEATHER_DIR, exist_ok=True)

    print("Loading CanDCS-U6 climate data (20% reduced precipitation)...", flush=True)
    clim = pd.read_csv(CLIMATE_CSV, parse_dates=["Date"]).dropna(subset=["Date"])
    sites = parse_sites(args.sites, set(clim["site"].unique()))
    clim = clim[clim["site"].isin(sites)]
    print(f"  {len(sites)} sites, years {years}, crops {crops}, {args.n_jobs} parallel jobs", flush=True)

    # weather files and planting dates
    col_map = {"MinTemp": "Tmin(c)", "MaxTemp": "Tmax(c)", "Precipitation": "Prcp(mm)", "ReferenceET": "Et0(mm)"}
    hist_plant = historical_mean_planting()
    wdfs, pdates = {}, []
    for s in sites:
        df_s = clim[clim["site"] == s]
        wf = os.path.join(WEATHER_DIR, f"site_{s}_weather.txt")
        (df_s[["Day", "Month", "Year", "MinTemp", "MaxTemp", "Precipitation", "ReferenceET"]]
         .rename(columns=col_map).to_csv(wf, sep="\t", index=False))
        wdfs[s] = prepare_weather(wf)
        for y in years:
            pdates.append({"site": s, "year": y, **{f"{c}_plant": hist_plant[s][c] for c in LEVELS}})
    pdates = pd.DataFrame(pdates)
    pdates.to_csv(os.path.join(out_dir, "planting_dates_RedPrcp.csv"), index=False)
    pmap = {(r.site, r.year): r for r in pdates.itertuples()}

    timing = []
    for crop in crops:
        for year in years:
            final = os.path.join(out_dir, f"{FILE_PREFIX[crop]}CanDCSU6_{SCENARIO}{year}.csv")
            if os.path.exists(final):
                print(f"[{crop} {year}] SKIP (exists)", flush=True)
                continue
            part_files = []
            for lvl in LEVELS[crop]:
                pf = os.path.join(parts_dir, f"{crop}_{year}_L{lvl}.csv")
                part_files.append(pf)
                if os.path.exists(pf):
                    continue
                t0 = time.time()
                tasks = [delayed(process_task)(s, crop, lvl, year, wdfs[s], getattr(pmap[(s, year)], f"{crop}_plant"))
                         for s in sites]
                res = [r for r in Parallel(n_jobs=args.n_jobs, backend="loky")(tasks) if r is not None]
                df = pd.DataFrame(res)
                df.to_csv(pf, index=False)
                timing.append(df.assign(crop=crop, year=year)[["crop", "year", "Site_ID", "Max_Irrigation_mm", "seconds"]])
                print(f"[{crop} {year}] level {lvl:>3} mm: {len(df)}/{len(sites)} sites, "
                      f"{time.time() - t0:6.1f}s wall, {df['seconds'].mean():5.1f}s per task", flush=True)
                gc.collect()
            merged = pd.concat([pd.read_csv(p) for p in part_files], ignore_index=True)
            merged.drop(columns="seconds").sort_values(["Max_Irrigation_mm", "Site_ID"]).to_csv(final, index=False)
            print(f"[{crop} {year}] saved {len(merged)} rows -> {os.path.basename(final)}", flush=True)

    if timing:
        tlog = os.path.join(out_dir, "task_timing.csv")
        tdf = pd.concat(timing, ignore_index=True)
        tdf.to_csv(tlog, mode="a", header=not os.path.exists(tlog), index=False)
    print("Done.", flush=True)


if __name__ == "__main__":
    main()
