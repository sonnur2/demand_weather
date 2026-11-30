"""National HDD/CDD series behind the comparison figures, as Excel files + plots.

Files (output/national_degree_days/):
  national_degree_days_2025_vs_2030.xlsx   actual 2025 vs Eduardo's standard and extreme 2030 years
  national_degree_days_2024_vs_2030.xlsx   same with actual 2024
  national_hdd_cdd_2024_2025_vs_2030.png   2024, 2025, standard and extreme in one figure
  national_hdd_cdd_2024_vs_2030.png        2024 version of the original figure
National value = small-consumer-weighted mean of the 47 provincial values (as in M4).
Run from the repository root.
"""
import unicodedata
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import pandas as pd

OUT = Path("output/national_degree_days")
OUT.mkdir(parents=True, exist_ok=True)
W = pd.read_csv("output/baseline/province_weights.csv")
w = W.set_index("province").w


def norm(s):
    return unicodedata.normalize("NFKD", s).encode("ascii", "ignore").decode().upper().strip()


def national(path, year=None):
    parts = []
    for s, d in pd.read_excel(path, sheet_name=None).items():
        if not s[:2].isdigit():
            continue
        d = d.iloc[:, :6].copy()
        d.columns = ["date", "tmin", "tmax", "tavg", "hdd", "cdd"]
        d["date"] = pd.to_datetime(d.date)
        if year:
            d = d[d.date.dt.year == year]
        k = w[norm(s[3:])]
        parts.append(d.assign(hdd=d.hdd * k, cdd=d.cdd * k, tavg=d.tavg * k)[["date", "hdd", "cdd", "tavg"]])
    g = pd.concat(parts).groupby("date").sum()
    g.index = g.index.strftime("%m-%d")
    return g


SER = {
    "actual_2024": ("Actual 2024", national("raw_data/HDD14_CDD21.xlsx", 2024)),
    "actual_2025": ("Actual 2025", national("raw_data/HDD14_CDD21.xlsx", 2025)),
    "standard_2030": ("Standard (2030 from 2024)", national("raw_data/province_daily_degree_days_HDD14_CDD21_2030_from_2024.xlsx")),
    "extreme_2030": ("Extreme (2030 from 1991)", national("raw_data/province_daily_degree_days_HDD14_CDD21_2030_from_1991.xlsx")),
}
COL = {"actual_2024": "#2ca02c", "actual_2025": "black", "standard_2030": "#1f77b4", "extreme_2030": "#d62728"}
leap_note = "2024 is a leap year: 29 February is kept in the 2024 totals but has no match in the other series (it is left blank in the daily table)."

README_COMMON = [
    ("What this file contains", "Daily national heating and cooling degree days (HDD, CDD) for peninsular Spain, as plotted in the comparison figure, plus monthly and annual totals."),
    ("Provincial degree days", "Each of the 47 peninsular provinces has a daily HDD (base 14 °C) and CDD (base 21 °C). HDD = how far the day's temperature is below 14 °C (heating need); CDD = how far it is above 21 °C (cooling need). A day at 9 °C has HDD = 5; a day at 25 °C has CDD = 4. Zero otherwise."),
    ("Sources", "Actual years (2024, 2025): observed provincial file used to estimate the demand model (HDD14_CDD21.xlsx, 2018-2025). Standard and extreme 2030 years: Eduardo's provincial files (2030 built from 2024 and from 1991)."),
    ("National value", "Weighted average of the 47 provincial values: national HDD on day d = sum over provinces p of w_p x HDD_p,d (same for CDD). The weights sum to 1."),
    ("Weights ('small-consumer weighted')", "w_p = province p's share of electricity demand by small consumers (households and small businesses; hourly provincial small-consumer demand file used in the regressions), averaged over June 2021 to December 2025. Madrid 13.2%, Barcelona 11.6%, Valencia 6.2%, Alicante 5.6%, Málaga 4.8%. The national value therefore measures the heating/cooling need where electricity is consumed (where people live), not the average over the territory. The same weights are used in the demand regressions (M1-M4). See the Weights sheet."),
    ("Matching across years", "Series are aligned by calendar date (month-day). The 2030 dates are shown on the same month-day."),
    ("7-day average", "The thick lines in the figure are centred 7-day moving averages of the daily values (columns *_7d). Thin lines are the daily values."),
    ("Mean temperature", "tavg columns: national daily mean temperature (°C), same weights."),
]


def build(keys, fname, title):
    daily = pd.DataFrame(index=sorted(set().union(*[SER[k][1].index for k in keys])))
    daily.index.name = "month_day"
    for var in ["hdd", "cdd"]:
        for k in keys:
            daily[f"{var}_{k}"] = SER[k][1][var]
        for k in keys:
            daily[f"{var}_{k}_7d"] = SER[k][1][var].rolling(7, center=True, min_periods=1).mean()
    for k in keys:
        daily[f"tavg_{k}"] = SER[k][1]["tavg"]
    daily = daily.reset_index()
    monthly = pd.DataFrame({f"{v}_{k}": SER[k][1][v].groupby(SER[k][1].index.str[:2].astype(int)).sum()
                            for v in ["hdd", "cdd"] for k in keys})
    monthly.index.name = "month"
    annual = pd.DataFrame([{"series": SER[k][0], "days": len(SER[k][1]), "HDD": SER[k][1].hdd.sum(), "CDD": SER[k][1].cdd.sum(),
                            "HDD_Dec_Feb": SER[k][1].hdd[SER[k][1].index.str[:2].isin(["12", "01", "02"])].sum(),
                            "CDD_Jun_Aug": SER[k][1].cdd[SER[k][1].index.str[:2].isin(["06", "07", "08"])].sum(),
                            "mean_temp_C": SER[k][1].tavg.mean(),
                            "hottest_day_CDD": SER[k][1].cdd.max(), "coldest_day_HDD": SER[k][1].hdd.max()} for k in keys])
    readme = pd.DataFrame(README_COMMON + [("Series in this file", "; ".join(f"{k} = {SER[k][0]}" for k in keys)),
                                           ("Leap year", leap_note if "actual_2024" in keys else "n/a")],
                          columns=["item", "explanation"])
    weights = W.sort_values("w", ascending=False).rename(columns={"w": "weight_small_consumer_share"})
    weights["weight_pct"] = 100 * weights.weight_small_consumer_share
    with pd.ExcelWriter(OUT / fname) as xw:
        readme.to_excel(xw, sheet_name="README", index=False)
        annual.round(1).to_excel(xw, sheet_name="Annual", index=False)
        monthly.round(1).reset_index().to_excel(xw, sheet_name="Monthly", index=False)
        daily.round(3).to_excel(xw, sheet_name="Daily", index=False)
        weights.round(5).to_excel(xw, sheet_name="Weights", index=False)
    for ws in openpyxl_book(OUT / fname):
        pass
    print(fname); print(annual.round(0).to_string())


def openpyxl_book(path):
    import openpyxl
    wb = openpyxl.load_workbook(path)
    for ws in wb:
        for col in ws.columns:
            ws.column_dimensions[col[0].column_letter].width = min(90, max(12, max(len(str(c.value or "")) for c in col[:50]) + 2))
        if ws.title == "README":
            for row in ws.iter_rows(min_row=2):
                row[1].alignment = openpyxl.styles.Alignment(wrap_text=True, vertical="top")
            ws.column_dimensions["B"].width = 110
            ws.column_dimensions["A"].width = 32
    wb.save(path)
    return []


def plot(keys, fname):
    x = lambda idx: pd.to_datetime("2025-" + pd.Index(idx))
    fig, ax = plt.subplots(2, 1, figsize=(13, 8), sharex=True)
    for var, a, t in [("cdd", ax[0], "Cooling degree days (CDD, base 21 °C)"), ("hdd", ax[1], "Heating degree days (HDD, base 14 °C)")]:
        for k in keys:
            s = SER[k][1][var].drop("02-29", errors="ignore")
            lw = 2.2 if k.startswith("actual") else 1.8
            if len(keys) <= 3:
                a.plot(x(s.index), s.values, color=COL[k], lw=0.6, alpha=0.3)
            a.plot(x(s.index), s.rolling(7, center=True, min_periods=1).mean().values, color=COL[k], lw=lw,
                   label=f"{SER[k][0]}: {SER[k][1][var].sum():.0f} per year")
        a.set_title(t + ", national, small-consumer weighted")
        a.set_ylabel("Degree days per day")
        a.grid(alpha=0.3)
        a.set_ylim(0, 10.5)
        a.legend(loc="upper left" if var == "cdd" else "upper center", fontsize=9,
                 title="Lines = 7-day average" + (", thin = daily" if len(keys) <= 3 else ""), title_fontsize=8.5)
    ax[1].xaxis.set_major_locator(mdates.MonthLocator())
    ax[1].xaxis.set_major_formatter(mdates.DateFormatter("%b"))
    fig.tight_layout()
    fig.savefig(OUT / fname, dpi=150, facecolor="white")
    plt.close(fig)


build(["actual_2025", "standard_2030", "extreme_2030"], "national_degree_days_2025_vs_2030.xlsx", "")
build(["actual_2024", "standard_2030", "extreme_2030"], "national_degree_days_2024_vs_2030.xlsx", "")
plot(["actual_2025", "standard_2030", "extreme_2030"], "national_hdd_cdd_2025_vs_2030.png")
plot(["actual_2024", "standard_2030", "extreme_2030"], "national_hdd_cdd_2024_vs_2030.png")
plot(["actual_2024", "actual_2025", "standard_2030", "extreme_2030"], "national_hdd_cdd_2024_2025_vs_2030.png")
# Monthly comparison for the message
m = pd.DataFrame({f"{v}_{k}": SER[k][1][v].groupby(SER[k][1].index.str[:2].astype(int)).sum() for v in ["cdd", "hdd"] for k in SER})
print(m.round(0).to_string())

# --- Realized 2024 only ------------------------------------------------------
def realized(year):
    parts = []
    for s, d in pd.read_excel("raw_data/HDD14_CDD21.xlsx", sheet_name=None).items():
        if not s[:2].isdigit():
            continue
        d = d.iloc[:, :6].copy()
        d.columns = ["date", "tmin", "tmax", "tavg", "hdd", "cdd"]
        d["date"] = pd.to_datetime(d.date)
        d = d[d.date.dt.year == year]
        d.insert(1, "province", s[3:])
        d["weight"] = w[norm(s[3:])]
        parts.append(d)
    p = pd.concat(parts)
    nat = p.assign(**{c: p[c] * p.weight for c in ["tmin", "tmax", "tavg", "hdd", "cdd"]}).groupby("date")[
        ["tmin", "tmax", "tavg", "hdd", "cdd"]].sum()
    for c in ["hdd", "cdd"]:
        nat[f"{c}_7d"] = nat[c].rolling(7, center=True, min_periods=1).mean()
    mon = nat.groupby(nat.index.month).agg(hdd=("hdd", "sum"), cdd=("cdd", "sum"), tavg_mean=("tavg", "mean"))
    mon.index.name = "month"
    ann = pd.DataFrame([{"year": year, "days": len(nat), "HDD": nat.hdd.sum(), "CDD": nat.cdd.sum(),
                         "HDD_Dec_Feb": nat.hdd[nat.index.month.isin([12, 1, 2])].sum(),
                         "CDD_Jun_Aug": nat.cdd[nat.index.month.isin([6, 7, 8])].sum(),
                         "mean_temp_C": nat.tavg.mean(), "hottest_day_CDD": nat.cdd.max(),
                         "hottest_day": nat.cdd.idxmax().date(), "coldest_day_HDD": nat.hdd.max(),
                         "coldest_day": nat.hdd.idxmax().date()}])
    pann = p.groupby("province").agg(weight=("weight", "first"), HDD=("hdd", "sum"), CDD=("cdd", "sum"),
                                     mean_temp_C=("tavg", "mean")).sort_values("weight", ascending=False).reset_index()
    readme = pd.DataFrame([
        ("What this file contains", f"Realized (observed) daily heating and cooling degree days for {year}, peninsular Spain: national series and the 47 provinces."),
        ("Source", "Observed provincial file used to estimate the demand model (HDD14_CDD21.xlsx, 2018-2025). Not one of Eduardo's 2030 files."),
        ("HDD / CDD", "HDD base 14 °C (heating need), CDD base 21 °C (cooling need), daily, in degree days. A day at 9 °C has HDD = 5; a day at 25 °C has CDD = 4."),
        ("National value", "Weighted average of the 47 provincial values: sum over provinces of w_p x value_p (weights sum to 1). Same for tmin, tmax, tavg."),
        ("Weights (small-consumer weighted)", "w_p = province's share of small-consumer (household and small-business) electricity demand, mean over June 2021-December 2025. Madrid 13.2%, Barcelona 11.6%. Same weights as in the demand regressions (M1-M4)."),
        ("Columns, National_daily", "date; tmin/tmax/tavg = national daily minimum/maximum/mean temperature (°C); hdd, cdd = national daily degree days; hdd_7d, cdd_7d = centred 7-day moving averages (for plotting)."),
        ("Monthly and Annual", "Degree days are SUMS of the daily values (not averages); tavg_mean / mean_temp_C are averages; hottest/coldest day = largest single daily value."),
        ("Province_daily", "Raw provincial values as in the source file, with each province's weight. Province_annual: provincial totals."),
        ("Leap year", "2024 has 366 days (29 February included)." if year % 4 == 0 else "-"),
    ], columns=["item", "explanation"])
    f = OUT / f"realized_degree_days_{year}.xlsx"
    with pd.ExcelWriter(f) as xw:
        readme.to_excel(xw, sheet_name="README", index=False)
        ann.round(2).to_excel(xw, sheet_name="Annual", index=False)
        mon.round(2).reset_index().to_excel(xw, sheet_name="Monthly", index=False)
        nat.round(3).reset_index().assign(date=lambda x: x.date.dt.date).to_excel(xw, sheet_name="National_daily", index=False)
        pann.round(2).to_excel(xw, sheet_name="Province_annual", index=False)
        p.assign(date=p.date.dt.date).round(3).to_excel(xw, sheet_name="Province_daily", index=False)
    openpyxl_book(f)
    print(ann.T)


realized(2024)
