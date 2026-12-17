"""Illustrative water-response curves for the conceptual section (RB.2).

NOT part of the analysis. The production runs cover quotas of 10-190 mm (wheat, canola) and
10-250 mm (potato), which stops near the peak of the marginal-value curve. For the figure that
motivates the theory, we simulate one site across the full range, from rain-fed to beyond full
demand, with a finer grid and a stronger optimiser so the curves are smooth.

Site 106 is the site whose 2018-2023 average value of irrigation water equals the district median
($0.382/m3). Everything else matches the production runs: site soil, site-year planting dates,
70% initial soil water, config crop parameters, fresh yield for potato and dry yield for the others.

Output: results/illustrative_curves_site<site>_<year>.csv
"""
import argparse, os, signal, time
import numpy as np, pandas as pd
from joblib import Parallel, delayed
from scipy.optimize import fmin
from aquacrop import AquaCropModel, Soil, Crop, InitialWaterContent, IrrigationManagement
from aquacrop.utils import prepare_weather
from config import SOIL_CSV, SOIL_TYPE, CROPS, PLANT_CSV

HERE = os.path.dirname(os.path.abspath(__file__))
N_STARTS, MAX_FUN, TASK_TIMEOUT = 8, 150, 420      # stronger search than the production runs
_SOIL_MAP = {"SiltyClayLoam": "SiltClayLoam", "SiltyClay": "SiltClay", "Silt": "SiltLoam", "Sandy": "LoamySand"}
SITE_SOIL = dict(zip(*pd.read_csv(SOIL_CSV)[["grid_id", "soil_type"]].values.T))

def _timeout(signum, frame): raise TimeoutError("task timeout")

_WCACHE = {}
def weather(site):
    if site not in _WCACHE:
        _WCACHE[site] = prepare_weather(os.path.join(HERE, "ClimateData", f"site_{site}_weather_data.txt"))
    return _WCACHE[site]

def run_model(smts, max_irr, year, wdf, cp, site, plant):
    soil = _SOIL_MAP.get(SITE_SOIL.get(site, SOIL_TYPE), SITE_SOIL.get(site, SOIL_TYPE))
    kw = {k: v for k, v in {**cp, "planting_date": plant}.items() if k != "crop_type"}
    m = AquaCropModel(f"{year}/{plant}", f"{year}/{cp['harvest_date']}", wdf, Soil(soil),
                      Crop(cp["crop_type"], **kw),
                      irrigation_management=IrrigationManagement(irrigation_method=1, SMT=smts, MaxIrrSeason=max_irr),
                      initial_water_content=InitialWaterContent(wc_type="Pct", value=[70]))
    m.run_model(till_termination=True)
    return m.get_simulation_results()

def evaluate(smts, max_irr, year, wdf, cp, site, plant, test=False):
    out = run_model(smts, max_irr, year, wdf, cp, site, plant)
    col = "Fresh yield (tonne/ha)" if cp["crop_type"] == "Potato" else "Dry yield (tonne/ha)"
    y, t = out[col].mean(), out["Seasonal irrigation (mm)"].mean()
    return (y, t) if test else -y

def task(site, crop, lvl, year, plant, fixed_smt=None):
    t0 = time.time(); cp = CROPS[crop]; wdf = weather(site)
    signal.signal(signal.SIGALRM, _timeout); signal.alarm(TASK_TIMEOUT)
    try:
        if lvl == 0:                                  # rain-fed: nothing to optimise
            smts = np.zeros(4)
        elif fixed_smt is not None:                   # fixed management: no optimisation
            smts = np.full(4, float(fixed_smt))
        else:
            np.random.seed(site * 1009 + lvl * 7 + year)
            x0 = np.random.rand(N_STARTS, 4) * 100
            best = x0[np.argmin([evaluate(x, lvl, year, wdf, cp, site, plant) for x in x0])]
            smts = fmin(evaluate, best, args=(lvl, year, wdf, cp, site, plant), disp=False, maxfun=MAX_FUN).reshape(4)
        y, t = evaluate(smts, lvl, year, wdf, cp, site, plant, test=True)
        signal.alarm(0)
        return {"site": site, "crop": crop, "year": year, "level_mm": lvl,
                "yield_t_ha": y, "irrigation_mm": t, "seconds": round(time.time() - t0, 1)}
    except Exception as e:
        signal.alarm(0); print(f"  FAILED {crop} {lvl}mm {year}: {e}", flush=True); return None

if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--site", default="106", help='site id, or "all" for every site with weather data')
    ap.add_argument("--years", default="2022")
    ap.add_argument("--step", type=int, default=25)
    ap.add_argument("--max-mm", type=int, default=550)
    ap.add_argument("--n-jobs", type=int, default=9)
    ap.add_argument("--fixed-smt", type=float, default=None,
                    help="hold soil-moisture targets at this percent in all four stages instead of "
                         "optimising them; removes the optimiser artifact that makes single-site curves kinky")
    ap.add_argument("--tag", default="")
    a = ap.parse_args()
    years = [int(y) for y in a.years.split(",")]
    levels = [0] + list(range(a.step, a.max_mm + 1, a.step))
    if str(a.site).lower() == "all":
        sites = sorted(int(f.split("_")[1]) for f in os.listdir(os.path.join(HERE, "ClimateData"))
                       if f.startswith("site_") and f.endswith("_weather_data.txt"))
        stag = "all"
    else:
        sites, stag = [int(a.site)], str(a.site)
    pl = pd.read_csv(PLANT_CSV)
    jobs = []
    for site in sites:
        for year in years:
            row = pl[(pl.site == site) & (pl.year == year)]
            if row.empty: continue
            row = row.iloc[0]
            for crop in CROPS:
                p = pd.to_datetime(row[f"{crop}_plant"]).strftime("%m/%d")
                jobs += [delayed(task)(site, crop, lvl, year, p, a.fixed_smt) for lvl in levels]
    print(f"{len(sites)} site(s), years {years}, {len(levels)} levels (0-{a.max_mm} by {a.step}), {len(jobs)} tasks", flush=True)
    t0 = time.time()
    res = [r for r in Parallel(n_jobs=a.n_jobs, backend="loky")(jobs) if r]
    out = os.path.join(HERE, "..", "results",
                       f"illustrative_curves_site{stag}_{'_'.join(map(str, years))}{a.tag}.csv")
    pd.DataFrame(res).sort_values(["crop", "year", "site", "level_mm"]).to_csv(out, index=False)
    print(f"done in {(time.time()-t0)/60:.1f} min -> {os.path.relpath(out)}  ({len(res)}/{len(jobs)} tasks)", flush=True)
