"""M4 demand with 2024 as the base year (2024 calendar and 2024 level), two paths.

Path 1, Eduardo's weather: standard (2030 from 2024), extreme (2030 from 1991) and the
standard year with each of the 8 heat events inserted, mapped onto 2024 by calendar date.
29 February 2024 (absent in the 2030 files) gets the mean of 28 Feb and 1 Mar.
Path 2, artificial changes to ACTUAL 2024 degree days, only in literal winter (Dec-Feb, HDD)
and summer (Jun-Aug, CDD): base (unchanged), 10_pp (HDD -10%, CDD +10%),
20_pp (HDD -20%, CDD +20%), lit (HDD -8%, CDD +19%).

M4 is re-estimated in Python (scripts/m4_python.py; identical to the R estimates).
Prediction: exp(M4 linear predictor with year effect 2024) x smearing factor.
2024 has 8,784 hours; the Energeia template is extended to 8,784 rows.
Output: output/projections_2024base/. Run from the repository root.
"""
import datetime as dt
import re
import sys
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import numpy as np
import openpyxl
import pandas as pd

sys.path.insert(0, "scripts")
import m4_python as M  # noqa: E402

YEAR = 2024
OUT = Path("output/projections_2024base")
P1, P2 = OUT / "path1_eduardo_weather", OUT / "path2_artificial_changes"
for p in (P1, P2):
    p.mkdir(parents=True, exist_ok=True)
DATES = pd.date_range(f"{YEAR}-01-01", f"{YEAR}-12-31")
m = M.fit()
print(f"M4 refit: n={m['n']}, R2={m['r2']:.4f}, year effect 2024 vs 2025 = {m['delta'][2024] - m['delta'][2025]:+.4f}")


def on_2024(nat2030):
    """Map a 365-day series (any year) onto 2024 by month-day; 29 Feb = mean(28 Feb, 1 Mar)."""
    s = nat2030.copy()
    s.index = s.index.strftime("%m-%d")
    s.loc["02-29"] = (s.loc["02-28"] + s.loc["03-01"]) / 2
    out = s.reindex(DATES.strftime("%m-%d"))
    out.index = DATES
    return out


# ---- Path 1: Eduardo ---------------------------------------------------------
std = on_2024(M.national(M.provincial("raw_data/province_daily_degree_days_HDD14_CDD21_2030_from_2024.xlsx")))
ext = on_2024(M.national(M.provincial("raw_data/province_daily_degree_days_HDD14_CDD21_2030_from_1991.xlsx")))
path1 = {"standard": std, "extreme": ext}
book = pd.read_excel("raw_data/heat_events_2030.xlsx", sheet_name=None)
event_info = {}
for name, e in book.items():
    if name == "Summary":
        continue
    md = pd.to_datetime(e.iloc[:, 0]).dt.strftime("%m-%d")
    idx = pd.to_datetime(f"{YEAR}-" + md)
    ev = pd.DataFrame(index=idx)
    for v, tag in [("cdd", "CDD21"), ("hdd", "HDD14")]:
        cols = [c for c in e.columns if f"{tag} (" in c and not c.startswith("Mainland")]
        ev[v] = sum(e[c].values * M.W[M.norm(c.split(f" {tag}")[0])] for c in cols)
    k = int(name.split()[0])
    lab = f"event{k}_" + re.sub(r"[^A-Za-z0-9]", "", " ".join(name.split()[1:]).replace("September", "Sep"))
    s = std.copy()
    s.loc[ev.index, ["hdd", "cdd"]] = ev[["hdd", "cdd"]].values
    path1[lab] = s
    event_info[lab] = (name, ev.index.min().date(), ev.index.max().date())

# ---- Path 2: artificial ---------------------------------------------------------
act = M.national(M.provincial("raw_data/HDD14_CDD21.xlsx", YEAR)).reindex(DATES)
win, summ = DATES.month.isin([12, 1, 2]), DATES.month.isin([6, 7, 8])
FACT = {"base": (1.00, 1.00), "10_pp": (0.90, 1.10), "20_pp": (0.80, 1.20), "lit": (0.92, 1.19)}
path2 = {}
for k, (kh, kc) in FACT.items():
    s = act.copy()
    s["hdd"] = np.where(win, act.hdd * kh, act.hdd)
    s["cdd"] = np.where(summ, act.cdd * kc, act.cdd)
    path2[k] = s

# ---- Actual 2024 demand (reference) ------------------------------------------------
dem = pd.read_csv("raw_data/hourly_demand_community_2015_2025.csv", usecols=["datetime", "peninsula"])
loc = pd.to_datetime(dem.datetime.str[:19])
dem = pd.DataFrame({"t": loc.dt.floor("h"), "mw": dem.peninsula}).groupby("t").mw.mean()
hours = pd.date_range(f"{YEAR}-01-01", f"{YEAR}-12-31 23:00", freq="h")
actual = dem.reindex(hours).interpolate().values


# ---- Energeia writer (8,784 rows) ------------------------------------------------------
def energeia(values, path):
    wb = openpyxl.load_workbook("raw_data/energeia_demand_template.xlsx")
    for n in [n for n in wb.sheetnames if n != "Template_demand"]:
        del wb[n]
    ws = wb["Template_demand"]
    ws["E1"] = YEAR
    ws["D5"] = None
    ws.cell(6, 2).value = dt.datetime(YEAR, 1, 1)
    for i, v in enumerate(values):
        r = 6 + i
        if r > 8765:  # extend index and timestamp formulas for the leap-year hours
            ws.cell(r, 1).value = f"=A{r - 1}+1"
            ws.cell(r, 2).value = f'=MROUND(B{r - 1}+$E$4,"1:00")'
            ws.cell(r, 2).number_format = ws.cell(8765, 2).number_format
        ws.cell(r, 3).value = float(round(v, 1))
        ws.cell(r, 4).value = None
    wb.save(path)


def run(paths, folder, prefix, descr, labels):
    demand, rows = {}, []
    for k, s in paths.items():
        p = M.predict(m, DATES, s.hdd.values, s.cdd.values, YEAR)
        assert len(p) == 8784
        demand[k] = p.mw.values
        energeia(p.mw.values, folder / f"energeia_demand_{YEAR}_{prefix}{k}_M4.xlsx")
    D = pd.DataFrame({"datetime": hours, "actual_2024": actual, **demand})
    base_key = list(paths)[0] if prefix else "base"
    for c in ["actual_2024", *paths]:
        i = D[c].idxmax()
        mo = D.datetime.dt.month
        rows.append({"series": c, "TWh": D[c].sum() / 1e6,
                     f"vs_{'base' if 'base' in paths else 'standard'}_TWh": (D[c].sum() - D["base" if "base" in paths else "standard"].sum()) / 1e6,
                     "winter_DJF_TWh": D[c][mo.isin([12, 1, 2])].sum() / 1e6, "summer_JJA_TWh": D[c][mo.isin([6, 7, 8])].sum() / 1e6,
                     "annual_peak_MW": D[c].max(), "annual_peak_hour": f"{D.datetime[i]:%Y-%m-%d %Hh}",
                     "HDD_year": paths[c].hdd.sum() if c in paths else act.hdd.sum(),
                     "CDD_year": paths[c].cdd.sum() if c in paths else act.cdd.sum(),
                     "HDD_Dec_Feb": (paths[c] if c in paths else act).hdd[win].sum(),
                     "CDD_Jun_Aug": (paths[c] if c in paths else act).cdd[summ].sum()})
    S = pd.DataFrame(rows)
    dd = pd.DataFrame({"date": DATES.date, "hdd_actual_2024": act.hdd.values, "cdd_actual_2024": act.cdd.values})
    for k, s in paths.items():
        dd[f"hdd_{k}"] = s.hdd.values
        dd[f"cdd_{k}"] = s.cdd.values
    mdd = dd.assign(month=DATES.month).drop(columns="date").groupby("month").sum()
    mdd.loc["Year"] = mdd.sum()
    mdem = D.assign(month=D.datetime.dt.month).drop(columns="datetime").groupby("month").sum() / 1e6
    mdem.loc["Year"] = mdem.sum()
    readme = pd.DataFrame({"item": list(descr), "explanation": list(descr.values())})
    with pd.ExcelWriter(folder / f"degree_days_and_demand_{YEAR}base_{folder.name}.xlsx") as xw:
        readme.to_excel(xw, sheet_name="README", index=False)
        S.round(3).to_excel(xw, sheet_name="Summary", index=False)
        mdd.round(1).reset_index().to_excel(xw, sheet_name="Monthly_degree_days", index=False)
        mdem.round(3).reset_index().to_excel(xw, sheet_name="Monthly_demand_TWh", index=False)
        dd.round(3).to_excel(xw, sheet_name="Daily_degree_days", index=False)
        D.round(1).to_excel(xw, sheet_name="Hourly_demand_MW", index=False)
    print(S.round(2).to_string())
    return D, dd, S


common = {
    "Base year": "2024: 2024 dates, weekdays and national holidays (Holy Thursday 28 Mar, Good Friday 29 Mar), and the 2024 demand level (2024 year effect of M4). 8,784 hours (leap year), 24 hours every day.",
    "Model": "M4: log hourly peninsular demand on national HDD and CDD with a separate effect for each hour of the day, plus hour x month, hour x day-type and year fixed effects. Estimated on June 2021-December 2025. Prediction = exp(linear prediction) x smearing factor.",
    "National HDD / CDD": "Weighted mean of the 47 provincial values (HDD base 14 °C, CDD base 21 °C), weights = each province's share of small-consumer electricity demand (Madrid 13.2%, Barcelona 11.6%), as in M4.",
    "Units": "Degree days per day (daily sheets), sums by month/year (monthly sheets, Summary). Demand in MW = MWh per hour; TWh in summaries.",
    "actual_2024 columns": "Observed 2024 degree days and observed 2024 peninsular demand (REE), for reference. The missing clock-change hour is interpolated.",
}
d1 = {**common,
      "Scenarios": "Eduardo's 2030 weather placed on 2024 by calendar date. standard = 2030 from 2024; extreme = 2030 from 1991; event<k> = standard year with heat event k on its dates (one event per file). 29 February takes the mean of 28 Feb and 1 Mar.",
      "Events": "; ".join(f"{k}: {v[0]}, {v[1]:%d %b} to {v[2]:%d %b}" for k, v in event_info.items())}
d2 = {**common,
      "Scenarios": "Actual 2024 degree days changed only in winter (Dec-Feb: HDD) and summer (Jun-Aug: CDD); other months unchanged. base = actual 2024 (M4 fitted value). 10_pp: HDD -10%, CDD +10%. 20_pp: HDD -20%, CDD +20%. lit: HDD -8%, CDD +19% (literature-based)."}
D1, dd1, S1 = run(path1, P1, "", d1, None)
D2, dd2, S2 = run(path2, P2, "", d2, None)
energeia(actual, OUT / f"energeia_demand_{YEAR}_actual.xlsx")

# ---- Plots ----------------------------------------------------------------------------
def dd_plot(dd, keys, col, fname, title):
    fig, ax = plt.subplots(2, 1, figsize=(13, 8), sharex=True)
    for var, a, t in [("cdd", ax[0], "CDD (base 21 °C)"), ("hdd", ax[1], "HDD (base 14 °C)")]:
        for k in keys:
            s = dd[f"{var}_{k}"].rolling(7, center=True, min_periods=1).mean()
            a.plot(DATES, s, color=col[k], lw=2.2 if k in ("actual_2024", "base") else 1.6,
                   label=f"{k}: {dd[f'{var}_{k}'].sum():.0f} per year")
        a.set_title(f"{title}: national {t}, 7-day average")
        a.set_ylabel("Degree days per day")
        a.set_ylim(0, 11)
        a.grid(alpha=0.3)
        a.legend(fontsize=8.5, loc="upper left" if var == "cdd" else "upper center", ncol=1)
    ax[1].xaxis.set_major_locator(mdates.MonthLocator())
    ax[1].xaxis.set_major_formatter(mdates.DateFormatter("%b"))
    fig.tight_layout()
    fig.savefig(fname, dpi=150, facecolor="white")
    plt.close(fig)


def dem_plot(D, keys, col, fname, title, ref):
    mon = D.assign(month=D.datetime.dt.month).groupby("month")[keys].sum() / 1e3
    fig, ax = plt.subplots(figsize=(13, 5.5))
    others = [k for k in keys if k != ref]
    bw = 0.8 / len(others)
    for j, k in enumerate(others):
        tot = (D[k].sum() - D[ref].sum()) / 1e6
        ax.bar(mon.index + (j - (len(others) - 1) / 2) * bw, mon[k] - mon[ref], width=bw, color=col[k],
               label=f"{k}: {tot:+.2f} TWh/yr, peak {D[k].max() / 1e3:.1f} GW")
    ax.axhline(0, color="black", lw=0.8)
    ax.set_title(f"{title}: monthly demand vs {ref} (M4, 2024 calendar and level; {ref} peak {D[ref].max() / 1e3:.1f} GW)")
    ax.set_ylabel(f"GWh vs {ref}")
    ax.set_xticks(range(1, 13), ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"])
    ax.legend(fontsize=8, ncol=2, loc="upper left")
    ax.grid(alpha=0.3, axis="y")
    fig.tight_layout()
    fig.savefig(fname, dpi=150, facecolor="white")
    plt.close(fig)


c1 = {"actual_2024": "#2ca02c", "standard": "#1f77b4", "extreme": "#d62728"}
dd_plot(dd1, ["actual_2024", "standard", "extreme"], c1, P1 / "1_degree_days_standard_extreme.png", "Actual 2024 vs Eduardo's years")
# Path 1 demand: extreme by month; each event over its own window
fig, ax = plt.subplots(2, 1, figsize=(13, 9), gridspec_kw={"height_ratios": [1, 1.1]})
mon = D1.assign(month=D1.datetime.dt.month).groupby("month")[["standard", "extreme"]].sum() / 1e3
ax[0].bar(mon.index, mon.extreme - mon.standard, color="#d62728",
          label=f"extreme vs standard: {(D1.extreme.sum() - D1.standard.sum()) / 1e6:+.2f} TWh/yr; "
                f"annual peak {D1.extreme.max() / 1e3:.1f} GW vs {D1.standard.max() / 1e3:.1f} GW")
ax[0].axhline(0, color="black", lw=0.8)
ax[0].set_xticks(range(1, 13), ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"])
ax[0].set_ylabel("GWh vs standard")
ax[0].set_title("Extreme vs standard year, monthly demand (M4, 2024 calendar and level)")
ax[0].legend(fontsize=9, loc="upper right")
ax[0].grid(alpha=0.3, axis="y")
labs, pct, pk = [], [], []
for k, (name, a, b) in event_info.items():
    sel = (D1.datetime.dt.date >= a) & (D1.datetime.dt.date <= b)
    labs.append(f"{name}  ({a:%d %b}-{b:%d %b})")
    pct.append(100 * (D1.loc[sel, k].sum() / D1.loc[sel, "standard"].sum() - 1))
    pk.append((D1.loc[sel, k].max(), D1.loc[sel, "standard"].max()))
y = np.arange(len(labs))[::-1]
ax[1].barh(y, pct, color="#fb6a4a")
for yi, v, (pe, ps) in zip(y, pct, pk):
    ax[1].text(v + 0.1, yi, f"{v:+.1f}%   peak in window {pe / 1e3:.1f} GW (standard {ps / 1e3:.1f})", va="center", fontsize=8.5)
ax[1].set_yticks(y, labs, fontsize=9)
ax[1].set_xlim(0, max(pct) * 2.2)
ax[1].set_xlabel("Demand over the event window, % vs standard year")
ax[1].set_title("Each heat event vs the standard year, over the event's own dates")
ax[1].grid(alpha=0.3, axis="x")
fig.tight_layout()
fig.savefig(P1 / "2_demand_extreme_and_events_vs_standard.png", dpi=150, facecolor="white")
plt.close(fig)
c2 = {"actual_2024": "#2ca02c", "base": "black", "10_pp": "#fd8d3c", "20_pp": "#bd0026", "lit": "#2171b5"}
dd_plot(dd2, ["base", "10_pp", "20_pp", "lit"], c2, P2 / "1_degree_days_artificial.png", "Artificial changes to 2024")
dem_plot(D2, ["base", "10_pp", "20_pp", "lit"], c2, P2 / "2_monthly_demand_vs_base.png", "Artificial changes to 2024", "base")
