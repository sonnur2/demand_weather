"""M4 re-estimated in Python (no R needed), same data and definitions as prepare_data.R.

log D_{d,h} = b^H_h HDD_d + b^C_h CDD_d + a_{h,month} + g_{h,daytype} + delta_year + e
Peninsular hourly demand, 2021-06-01 to 2025-12-31, blackout days 2025-04-28/29 dropped.
National HDD/CDD = small-consumer-weighted mean of provinces (output/baseline/province_weights.csv).
Exposes: fit() -> dict with coefficients, smearing factor; predict(calendar_df, hdd_daily, cdd_daily, year).
"""
import datetime as dt
import unicodedata

import numpy as np
import pandas as pd

W = pd.read_csv("output/baseline/province_weights.csv").set_index("province").w
FIXED = ["01-01", "01-06", "05-01", "08-15", "10-12", "11-01", "12-06", "12-08", "12-25"]


def norm(s):
    return unicodedata.normalize("NFKD", s).encode("ascii", "ignore").decode().upper().strip()


def easter(y):
    a, b, c = y % 19, y // 100, y % 100
    d, e, f = b // 4, b % 4, (b + 8) // 25
    g = (b - f + 1) // 3
    h = (19 * a + b - d - g + 15) % 30
    i, k = c // 4, c % 4
    l = (32 + 2 * e + 2 * i - h - k) % 7
    m = (a + 11 * h + 22 * l) // 451
    return dt.date(y, (h + l - 7 * m + 114) // 31, (h + l - 7 * m + 114) % 31 + 1)


def holidays(years):
    out = set()
    for y in years:
        out |= {dt.date.fromisoformat(f"{y}-{f}") for f in FIXED}
        es = easter(y)
        out |= {es - dt.timedelta(2), es - dt.timedelta(3)}
    return out


def daytype(dates):
    dates = pd.to_datetime(pd.Series(dates))
    hol = holidays(sorted(set(dates.dt.year)))
    dow = (dates.dt.dayofweek + 1) % 7 + 1          # R wday: 1 = Sunday
    return np.where(dates.dt.date.isin(hol), "holiday", dow.astype(str))


def provincial(path, year=None):
    parts = []
    for s, d in pd.read_excel(path, sheet_name=None).items():
        if not s[:2].isdigit():
            continue
        d = d.iloc[:, :6].copy()
        d.columns = ["date", "tmin", "tmax", "tavg", "hdd", "cdd"]
        d["date"] = pd.to_datetime(d.date)
        if year:
            d = d[d.date.dt.year == year]
        d["province"] = norm(s[3:])
        parts.append(d[["date", "province", "hdd", "cdd", "tavg"]])
    return pd.concat(parts)


def national(p):
    x = p.assign(w=p.province.map(W))
    return x.assign(hdd=x.hdd * x.w, cdd=x.cdd * x.w, tavg=x.tavg * x.w).groupby("date")[["hdd", "cdd", "tavg"]].sum()


TYPES = ["1", "2", "3", "4", "5", "6", "7", "holiday"]
YEARS = [2021, 2022, 2023, 2024, 2025]


def design(month, dtype, year, hdd, cdd, hour):
    """Design matrix for ONE hour h: [HDD, CDD, month(12), daytype(7, ref='1'), year(4, ref=2021)]."""
    n = len(month)
    X = np.zeros((n, 2 + 12 + 7 + 4))
    X[:, 0], X[:, 1] = hdd, cdd
    X[np.arange(n), 2 + month - 1] = 1
    for j, t in enumerate(TYPES[1:]):
        X[:, 14 + j] = dtype == t
    for j, y in enumerate(YEARS[1:]):
        X[:, 21 + j] = year == y
    return X


def load_data():
    pen = pd.read_csv("raw_data/hourly_demand_community_2015_2025.csv", usecols=["datetime", "peninsula"])
    loc = pd.to_datetime(pen.datetime.str[:19])
    pen = pd.DataFrame({"date": loc.dt.normalize(), "hour": loc.dt.hour, "demand": pen.peninsula})
    pen = pen.groupby(["date", "hour"], as_index=False).demand.mean()
    nat = national(provincial("raw_data/HDD14_CDD21.xlsx"))
    d = pen.merge(nat[["hdd", "cdd"]], left_on="date", right_index=True)
    d = d[(d.date >= "2021-06-01") & (d.date <= "2025-12-31") & ~d.date.isin(pd.to_datetime(["2025-04-28", "2025-04-29"]))]
    d = d.reset_index(drop=True)
    d["month"], d["year"] = d.date.dt.month, d.date.dt.year
    d["daytype"] = daytype(d.date)
    d["ldemand"] = np.log(d.demand)
    return d


def fit():
    """All terms interact with hour except year, so estimate jointly: stack per-hour blocks
    sharing the 4 year dummies. Done by OLS on a block design (24 x 21 hour-specific + 4 shared)."""
    d = load_data()
    n = len(d)
    k_h = 2 + 12 + 7          # hour-specific columns
    X = np.zeros((n, 24 * k_h + 4))
    full = design(d.month.values, d.daytype.values, d.year.values, d.hdd.values, d.cdd.values, None)
    for h in range(24):
        r = d.hour.values == h
        X[np.ix_(r, np.arange(h * k_h, (h + 1) * k_h))] = full[r][:, :k_h]
    X[:, 24 * k_h:] = full[:, 21:]
    beta, *_ = np.linalg.lstsq(X, d.ldemand.values, rcond=None)
    res = d.ldemand.values - X @ beta
    hourly = beta[:24 * k_h].reshape(24, k_h)
    return {"bH": hourly[:, 0], "bC": hourly[:, 1], "a_month": hourly[:, 2:14], "g_type": hourly[:, 14:21],
            "delta": dict(zip(YEARS, [0.0, *beta[24 * k_h:]])), "smear": np.mean(np.exp(res)),
            "r2": 1 - res.var() / d.ldemand.var(), "n": n, "data": d, "resid": res}


def predict(m, dates, hdd, cdd, level_year):
    """dates: daily DatetimeIndex; hdd/cdd: arrays per day. Returns DataFrame date, hour, mw."""
    dates = pd.DatetimeIndex(dates)
    dtp = daytype(dates)
    rows = []
    for h in range(24):
        lp = (m["bH"][h] * np.asarray(hdd) + m["bC"][h] * np.asarray(cdd) + m["a_month"][h][dates.month - 1]
              + np.array([0.0 if t == "1" else m["g_type"][h][TYPES.index(t) - 1] for t in dtp])
              + m["delta"][level_year])
        rows.append(pd.DataFrame({"date": dates, "hour": h, "mw": np.exp(lp) * m["smear"]}))
    return pd.concat(rows).sort_values(["date", "hour"]).reset_index(drop=True)
