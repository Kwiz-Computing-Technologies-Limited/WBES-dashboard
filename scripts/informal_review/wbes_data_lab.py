"""Private Modal app for the informal-sector review (docs/informal-sector-review.md).

The raw survey files never leave the private Modal Volume "wbes-data"; each function
returns only small summaries (variable lists, coverage, weight checks, aggregate
estimates) as JSON. Run from a scratch folder, never from inside the data:

    modal run wbes_data_lab.py --fn download --file-id <Drive file id> --out out/inventory.json
    modal run wbes_data_lab.py --fn extract   --out out/extract.json
    modal run wbes_data_lab.py --fn convert   --out out/convert.json
    modal run wbes_data_lab.py --fn analyse   --out out/analysis.json

The JSON outputs are aggregates but stay out of the repository; charts.R and
make_tables.py turn them into the figures and tables of the review.
"""
import json
import modal

VOL = modal.Volume.from_name("wbes-data", create_if_missing=True)
image = (
    modal.Image.debian_slim(python_version="3.12")
    .apt_install("unzip", "poppler-utils")
    .pip_install("pandas==2.2.3", "pyreadstat==1.2.8", "pyarrow==18.1.0",
                 "requests==2.32.3", "openpyxl==3.1.5", "numpy==2.1.3")
)
app = modal.App("wbes-data-lab", image=image)
ROOT = "/data"


@app.function(volumes={ROOT: VOL}, timeout=3600, cpu=2, memory=4096)
def download(file_id: str):
    import os, requests, zipfile, hashlib
    os.makedirs(f"{ROOT}/raw", exist_ok=True)
    dest = f"{ROOT}/raw/assets-download.zip"
    url = f"https://drive.usercontent.google.com/download?id={file_id}&export=download&confirm=t"
    if not os.path.exists(dest):
        with requests.get(url, stream=True, timeout=600) as r:
            r.raise_for_status()
            ctype = r.headers.get("content-type", "")
            if "text/html" in ctype:
                return {"error": "Drive returned a web page, not the file (sign-in or sharing)",
                        "final_url": r.url.split("?")[0], "content_type": ctype}
            tmp = dest + ".part"
            with open(tmp, "wb") as f:
                for chunk in r.iter_content(chunk_size=1 << 22):
                    f.write(chunk)
        if not zipfile.is_zipfile(tmp):
            head = open(tmp, "rb").read(600)
            os.remove(tmp)
            return {"error": "not a zip", "content_type": ctype, "head": head.decode("latin1")}
        os.rename(tmp, dest)
        VOL.commit()
    h = hashlib.sha256()
    with open(dest, "rb") as f:
        for b in iter(lambda: f.read(1 << 22), b""):
            h.update(b)
    with zipfile.ZipFile(dest) as z:
        items = [{"name": i.filename, "size": i.file_size, "csize": i.compress_size,
                  "date": "%04d-%02d-%02d" % i.date_time[:3]} for i in z.infolist()]
    return {"zip_size": os.path.getsize(dest), "sha256": h.hexdigest(), "items": items}


@app.function(volumes={ROOT: VOL}, timeout=3600, cpu=2, memory=8192)
def extract():
    """CRC-test the outer zip, unpack it and the inner zips into /data/raw/x, list everything."""
    import os, zipfile
    src = f"{ROOT}/raw/assets-download.zip"
    out = {"outer_crc_bad": None, "inner": {}}
    with zipfile.ZipFile(src) as z:
        out["outer_crc_bad"] = z.testzip()
        z.extractall(f"{ROOT}/raw/x")
    for dp, _, fs in os.walk(f"{ROOT}/raw/x"):
        for f in fs:
            if f.lower().endswith(".zip"):
                p = os.path.join(dp, f)
                with zipfile.ZipFile(p) as z:
                    bad = z.testzip()
                    dest = p[:-4]
                    z.extractall(dest)
                    out["inner"][p.replace(ROOT, "")] = {"crc_bad": bad, "items": [
                        {"name": i.filename, "size": i.file_size,
                         "date": "%04d-%02d-%02d" % i.date_time[:3]} for i in z.infolist()]}
    VOL.commit()
    return out


DTA = {
    "informal": "/raw/x/Informal Sector Enterprise Surveys-Combined-Raw-Database/Informal Sector Enterprise Surveys-Combined-Raw-Database/Informal-Sector-Enterprise-Surveys-Combined-Raw-Database_November_20_2026.dta",
    "indicators": "/raw/x/Indicators Database - Global Methodology/ES-Indicators-Database-Global-Methodology/WBES-Indicators-Database-Global-Methodology_November_11_2026.dta",
}


@app.function(volumes={ROOT: VOL}, timeout=3600, cpu=4, memory=32768)
def convert():
    """Each .dta -> zstd parquet + metadata JSON in /data/parquet; PDFs -> text in /data/docs."""
    import os, subprocess, pyreadstat
    os.makedirs(f"{ROOT}/parquet", exist_ok=True)
    os.makedirs(f"{ROOT}/docs", exist_ok=True)
    res = {}
    for key, rel in DTA.items():
        path = ROOT + rel
        try:
            df, meta = pyreadstat.read_dta(path)
            enc = "default"
        except Exception:
            df, meta = pyreadstat.read_dta(path, encoding="latin1")
            enc = "latin1"
        df.to_parquet(f"{ROOT}/parquet/{key}.parquet", compression="zstd", index=False)
        md = {"encoding": enc, "file_label": meta.file_label, "n_rows": len(df), "n_cols": df.shape[1],
              "labels": dict(zip(meta.column_names, meta.column_labels)),
              "value_labels": meta.value_labels, "var_to_label": meta.variable_to_label,
              "types": {c: str(t) for c, t in df.dtypes.items()}}
        with open(f"{ROOT}/parquet/{key}.meta.json", "w") as f:
            json.dump(md, f, default=str)
        res[key] = {"rows": len(df), "cols": df.shape[1], "encoding": enc,
                    "parquet_bytes": os.path.getsize(f"{ROOT}/parquet/{key}.parquet")}
    for dp, _, fs in os.walk(f"{ROOT}/raw/x"):
        for f in fs:
            if f.lower().endswith(".pdf"):
                out = f"{ROOT}/docs/{f[:-4]}.txt"
                subprocess.run(["pdftotext", "-layout", os.path.join(dp, f), out], check=True)
                res[f] = {"text_bytes": os.path.getsize(out)}
    VOL.commit()
    return res


@app.function(volumes={ROOT: VOL}, timeout=600)
def docs():
    import os
    return {f: open(f"{ROOT}/docs/{f}", encoding="utf-8", errors="replace").read()
            for f in sorted(os.listdir(f"{ROOT}/docs"))}


@app.function(volumes={ROOT: VOL}, timeout=600)
def meta():
    out = {}
    for key in DTA:
        m = json.load(open(f"{ROOT}/parquet/{key}.meta.json"))
        out[key] = m
    return out


@app.function(volumes={ROOT: VOL}, timeout=1800, cpu=2, memory=16384)
def profile_informal():
    import pandas as pd
    d = pd.read_parquet(f"{ROOT}/parquet/informal.parquet")
    out = {}
    d["lf"] = d["wweak"].notna()
    g = d.groupby(["country", "cityx", "a14y"], dropna=False)
    cov = g.agg(n=("idstd", "size"), long_form=("lf", "sum"),
                sum_wweak=("wweak", "sum"), sum_wmedian=("wmedian", "sum"),
                sum_wstrict=("wstrict", "sum"), sum_wsf=("weight_SF", "sum"),
                n_sf_w=("weight_SF", lambda x: x.notna().sum()),
                strata=("strata", "nunique"), squares=("id_square", "nunique"),
                clusters=("id_cluster", "nunique")).reset_index()
    out["coverage"] = cov.astype(str).to_dict(orient="records")
    out["country_abr"] = d.groupby("country")["country_abr"].first().to_dict()
    # top values of each column (overall)
    tops = {}
    for c in d.columns:
        vc = d[c].astype(str).value_counts(dropna=False).head(10)
        tops[c] = {"n_unique": int(d[c].nunique()), "top": {str(k): int(v) for k, v in vc.items()}}
    out["tops"] = tops
    # share non-missing per survey (long form only), treating blanks as missing
    lfd = d[d.lf].copy()
    def nonmiss(s):
        s2 = s.astype(str).str.strip()
        return float(((s.notna()) & (s2 != "") & (s2 != "nan")).mean())
    lfd["survey"] = lfd["country"].astype(str) + "|" + lfd["cityx"].astype(str) + "|" + lfd["a14y"].astype(str)
    cm = {}
    for sv, sub in lfd.groupby("survey"):
        cm[sv] = {c: round(nonmiss(sub[c]), 3) for c in d.columns if c not in ("lf",)}
    out["nonmissing_by_survey"] = cm
    return out


@app.function(volumes={ROOT: VOL}, timeout=1800, cpu=4, memory=32768)
def profile_indicators():
    import pandas as pd, numpy as np
    d = pd.read_parquet(f"{ROOT}/parquet/indicators.parquet")
    m = json.load(open(f"{ROOT}/parquet/indicators.meta.json"))
    out = {}
    g = d.groupby(["country2", "wbcode", "year"], dropna=False)
    cov = g.agg(n=("idstd", "size"), sum_wt=("wt", "sum"), latest=("sample", "max"),
                region=("region", "first")).reset_index()
    out["coverage"] = cov.astype(str).to_dict(orient="records")
    out["region_labels"] = m["value_labels"].get(m["var_to_label"].get("region", ""), {})
    out["size_labels"] = m["value_labels"].get(m["var_to_label"].get("size", ""), {})
    # survey-level availability of each indicator: share of surveys with any non-missing
    num = [c for c in d.columns if d[c].dtype.kind in "fi"]
    surv = d.groupby(["wbcode", "year"])
    avail = surv[num].apply(lambda x: x.notna().any())
    out["surveys_with_var"] = {c: int(avail[c].sum()) for c in num}
    lat = d[d["sample"] == 1]
    avail_l = lat.groupby(["wbcode", "year"])[num].apply(lambda x: x.notna().any())
    out["latest_surveys_with_var"] = {c: int(avail_l[c].sum()) for c in num}
    out["n_surveys"] = int(len(avail)); out["n_latest"] = int(len(avail_l))
    out["firm_nonmissing"] = {c: int(d[c].notna().sum()) for c in d.columns}
    return out




def _num(s):
    import pandas as pd
    return pd.to_numeric(s, errors="coerce")


def _est(y, w, strata, psu):
    """Weighted mean with Taylor-linearised SE (stratified, clustered). y may contain NaN."""
    import numpy as np, pandas as pd
    m = y.notna() & w.notna() & (w > 0)
    y, w, strata, psu = y[m], w[m], strata[m], psu[m]
    n = int(m.sum())
    if n == 0:
        return {"est": None, "se": None, "n": 0}
    W = w.sum()
    p = float((w * y).sum() / W)
    z = w * (y - p) / W
    df = pd.DataFrame({"z": z.values, "h": strata.values, "c": psu.values})
    t = df.groupby(["h", "c"])["z"].sum().reset_index()
    var = 0.0
    for h, g in t.groupby("h"):
        k = len(g)
        if k > 1:
            var += k / (k - 1) * ((g["z"] - g["z"].mean()) ** 2).sum()
    return {"est": p, "se": float(np.sqrt(var)), "n": n}


def _wmedian(x, w):
    import numpy as np
    m = (~np.isnan(x)) & (~np.isnan(w)) & (w > 0)
    x, w = x[m], w[m]
    if len(x) == 0:
        return None
    o = np.argsort(x)
    x, w = x[o], w[o]
    c = np.cumsum(w) / w.sum()
    return float(x[np.searchsorted(c, 0.5)])


def informal_frame(d):
    """Analysis variables for the informal raw data (1=yes, 2=no; negatives missing)."""
    import numpy as np, pandas as pd
    out = pd.DataFrame(index=d.index)
    def yn(c, cond=None):
        v = _num(d[c])
        r = pd.Series(np.where(v == 1, 1.0, np.where(v == 2, 0.0, np.nan)), index=d.index)
        if cond is not None:
            r[~cond] = np.nan
        return r * 100
    def eq(c, vals, valid=None):
        v = _num(d[c])
        ok = v.notna() & (v >= 0) if valid is None else v.isin(valid)
        r = pd.Series(np.where(v.isin(vals), 100.0, 0.0), index=d.index)
        r[~ok] = np.nan
        return r
    out["female_owner"] = yn("b2a")
    out["home_based"] = eq("c1a", [1])
    out["fixed_nonhome"] = eq("c1a", [2])
    out["temporary_stall"] = eq("c1a", [3])
    out["mobile_hawker"] = eq("c1a", [4])
    out["sector_manuf"] = eq("a41a", [1]); out["sector_resell"] = eq("a41a", [2]); out["sector_services"] = eq("a41a", [3])
    sc2 = _num(d["sc2"]); sc2[sc2 < 0] = np.nan
    out["workers"] = sc2
    out["one_person"] = np.where(sc2.isna(), np.nan, (sc2 == 1) * 100.0)
    out["five_plus"] = np.where(sc2.isna(), np.nan, (sc2 >= 5) * 100.0)
    out["registered_agency1"] = yn("sc3a")
    out["bank_account"] = yn("k10")
    out["has_loan"] = yn("k12")
    out["applied_loan"] = yn("k17")
    k17 = _num(d["k17"])
    for code, nm in [(1, "no_need"), (2, "complex_proc"), (3, "rates_high"), (4, "no_guarantee"), (5, "not_registered"), (6, "other")]:
        out["why_" + nm] = eq("k18", [code], valid=[1, 2, 3, 4, 5, 6])
    # fin20/fin26 style, denominator = all businesses answering k17 (applicants count as 0)
    k18 = _num(d["k18"])
    ans = k17.isin([1, 2]) & (k17.eq(1) | k18.isin([1, 2, 3, 4, 5, 6]))
    out["fin20_like"] = np.where(ans, np.where(k17.eq(2) & k18.eq(1), 100.0, 0.0), np.nan)
    out["fin26_like"] = np.where(ans, np.where(k17.eq(2) & k18.isin([2, 3, 4]), 100.0, 0.0), np.nan)
    out["mobile_money"] = yn("k11a")
    out["banks_daytoday"] = yn("k4d"); out["mfi_daytoday"] = yn("k4c")
    out["moneylender_daytoday"] = yn("k4b"); out["friends_daytoday"] = yn("k4e")
    out["sold_on_credit"] = yn("k5"); out["inputs_on_credit"] = yn("k3b")
    out["bought_equipment"] = yn("k6")
    out["needs_electricity"] = yn("c31")
    need = _num(d["c31"]).eq(1)
    out["grid_connected"] = yn("c31a", need)
    conn = _num(d["c31a"]).eq(1)
    out["outage_last_month"] = yn("c32", conn)
    out["uses_water"] = yn("c38")
    out["water_short_last_month"] = yn("c39", _num(d["c38"]).eq(1))
    out["cellphone"] = yn("c42c"); out["computer"] = yn("c42a")
    out["written_records"] = yn("ir4"); out["written_budget"] = yn("ir6")
    out["bribes_to_operate"] = yn("r5")
    out["profit_last_month"] = eq("n7", [1])
    out["necessity_start"] = yn("b6d")
    out["had_contract_job"] = yn("b18")
    out["no_schooling"] = eq("b11", [1])
    age = _num(d["b9"]); age[(age < 10) | (age > 100)] = np.nan
    out["owner_age"] = age
    return out


INF_IND = ["female_owner", "home_based", "fixed_nonhome", "temporary_stall", "mobile_hawker",
           "sector_manuf", "sector_resell", "sector_services", "workers", "one_person", "five_plus",
           "registered_agency1", "bank_account", "has_loan", "applied_loan",
           "why_no_need", "why_complex_proc", "why_rates_high", "why_no_guarantee", "why_not_registered", "why_other",
           "fin20_like", "fin26_like", "mobile_money", "banks_daytoday", "mfi_daytoday",
           "moneylender_daytoday", "friends_daytoday", "sold_on_credit", "inputs_on_credit",
           "bought_equipment", "needs_electricity", "grid_connected", "outage_last_month", "uses_water",
           "water_short_last_month", "cellphone", "computer", "written_records", "written_budget",
           "bribes_to_operate", "profit_last_month", "necessity_start", "had_contract_job",
           "no_schooling", "owner_age"]

FORMAL_IND = ["fin15", "fin14", "gend1", "gend6", "in16", "in17", "in18", "graft3", "corr4", "t5",
              "fin20", "fin26", "fin21", "fin22", "fin18", "in9", "infor1", "infor2", "infor4", "obst12",
              "wk14", "perf4"]


@app.function(volumes={ROOT: VOL}, timeout=3600, cpu=4, memory=32768)
def analyse():
    import numpy as np, pandas as pd
    res = {}
    d = pd.read_parquet(f"{ROOT}/parquet/informal.parquet")
    d["wave"] = d["country"].astype(str)
    d["w"] = d["wweak"].where(d["wweak"].notna(), d["wmedian"])
    d["wtype"] = np.where(d["wweak"].notna(), "wweak", np.where(d["wmedian"].notna(), "wmedian", "none"))
    d["h"] = d["wave"] + "|" + d["cityx"].astype(str) + "|" + d["strata"].astype(str)
    clus = d["id_cluster"].astype(str)
    sq = d["id_square"].astype(str)
    d["psu"] = d["wave"] + "|" + d["cityx"].astype(str) + "|" + np.where(clus.isin(["", "nan", "None"]), "sq" + sq, "cl" + clus)
    # weight checks
    wc = []
    for (wave, city), g in d.groupby(["wave", "cityx"]):
        r = {"wave": wave, "city": city, "n": len(g), "wtype": ",".join(sorted(g["wtype"].unique()))}
        for wn in ["wweak", "wmedian", "wstrict"]:
            x = g[wn]
            r["n_" + wn] = int(x.notna().sum())
            r["sum_" + wn] = float(x.sum())
        x = g["w"].dropna()
        r["w_min"] = float(x.min()) if len(x) else None
        r["w_max"] = float(x.max()) if len(x) else None
        r["kish_neff"] = float(x.sum() ** 2 / (x ** 2).sum()) if len(x) else None
        r["viol_weak_lt_median"] = int((g["wweak"] < g["wmedian"] * (1 - 1e-6)).sum())
        r["viol_median_lt_strict"] = int((g["wmedian"] < g["wstrict"] * (1 - 1e-6)).sum())
        r["psu"] = int(g["psu"].nunique()); r["strata"] = int(g["h"].nunique())
        wc.append(r)
    res["weight_checks"] = wc
    f = informal_frame(d)
    f["wave"] = d["wave"]; f["city"] = d["cityx"].astype(str); f["w"] = d["w"]; f["h"] = d["h"]; f["psu"] = d["psu"]
    f["country_abr"] = d["country_abr"]
    ests = []
    for (wave,), g in f.groupby(["wave"]):
        for v in INF_IND:
            e = _est(g[v], g["w"], g["h"], g["psu"]); e.update({"wave": wave, "city": "ALL", "var": v})
            ests.append(e)
    for (wave, city), g in f.groupby(["wave", "city"]):
        for v in INF_IND:
            e = _est(g[v], g["w"], g["h"], g["psu"]); e.update({"wave": wave, "city": city, "var": v})
            ests.append(e)
    res["informal_est"] = ests
    # unweighted and alternative-weight sensitivity at wave level
    sens = []
    for (wave,), g in f.groupby(["wave"]):
        dd = d.loc[g.index]
        for v in ["female_owner", "bank_account", "has_loan", "mobile_money", "home_based", "one_person", "cellphone", "written_records"]:
            row = {"wave": wave, "var": v}
            y = g[v]
            m = y.notna()
            row["unweighted"] = float(y[m].mean()) if m.any() else None
            for wn in ["wweak", "wmedian", "wstrict"]:
                w = dd[wn]; mm = m & w.notna()
                row[wn] = float((y[mm] * w[mm]).sum() / w[mm].sum()) if mm.any() else None
            sens.append(row)
    res["weight_sensitivity"] = sens
    # median workers and age
    med = []
    for (wave,), g in f.groupby(["wave"]):
        med.append({"wave": wave, "median_workers": _wmedian(g["workers"].to_numpy(float), g["w"].to_numpy(float)),
                    "median_owner_age": _wmedian(g["owner_age"].to_numpy(float), g["w"].to_numpy(float))})
    res["informal_medians"] = med
    # ---------------- formal ----------------
    fd = pd.read_parquet(f"{ROOT}/parquet/indicators.parquet")
    fd["iso"] = fd["wbcode"].astype(str).str[:3]
    fd["h"] = fd["wbcode"].astype(str) + "|" + fd["year"].astype(str) + "|" + fd["strata"].astype(str)
    fd["psu"] = fd["idstd"].astype(str)
    rng = {}
    for v in FORMAL_IND + ["in3", "in4", "in2", "fin27", "graft2", "corr1", "corr6", "corr10"]:
        x = fd[v].dropna()
        rng[v] = {"min": float(x.min()), "max": float(x.max()), "n_unique": int(x.nunique())}
    res["formal_ranges"] = rng
    # fin20 denominator check
    app_ = fd["fin21"].notna()
    res["fin20_check"] = {"fin20_nonmissing_among_applicants": int(fd.loc[app_, "fin20"].notna().sum()),
                          "fin20_mean_among_applicants": float(fd.loc[app_, "fin20"].mean()) if fd.loc[app_, "fin20"].notna().any() else None,
                          "fin26_mean_among_applicants": float(fd.loc[app_, "fin26"].mean()) if fd.loc[app_, "fin26"].notna().any() else None}
    isos = sorted(d["country_abr"].dropna().astype(str).unique())
    fe = []
    for (wb, yr), g in fd[fd["iso"].isin(isos)].groupby(["wbcode", "year"]):
        for sub, gg in [("all", g), ("small", g[g["size"] == 1])]:
            for v in FORMAL_IND:
                e = _est(gg[v], gg["wt"], gg["h"], gg["psu"]); e.update({"wbcode": wb, "year": float(yr), "sub": sub, "var": v})
                fe.append(e)
    res["formal_est_matched"] = fe
    # latest surveys: informality bridge and gap indicators, with method comparison
    lat = fd[fd["sample"] == 1]
    rows = []
    for (wb, yr), g in lat.groupby(["wbcode", "year"]):
        r = {"wbcode": wb, "year": float(yr), "region": int(g["region"].iloc[0]), "n": len(g),
             "country": str(g["country2"].iloc[0])}
        w = g["wt"].to_numpy(float)
        for v in ["infor1", "infor2", "obst12", "in2", "in3", "in4", "in4_c", "fin20", "fin26", "fin27", "fin21",
                  "graft2", "graft3", "corr1", "corr4", "corr6", "corr10", "corr11", "fin16", "fin14", "fin15", "in16", "t5"]:
            x = g[v].to_numpy(float)
            m = ~np.isnan(x)
            r[v + "_n"] = int(m.sum())
            r[v + "_mean"] = float(np.average(x[m], weights=w[m])) if m.sum() > 5 and w[m].sum() > 0 else None
            if v in ("in3", "in4", "fin27", "in2"):
                r[v + "_median"] = _wmedian(x, w) if m.sum() > 5 else None
        rows.append(r)
    res["latest"] = rows
    return res


@app.function(volumes={ROOT: VOL}, timeout=1800, cpu=2, memory=16384)
def regions():
    import pandas as pd
    fd = pd.read_parquet(f"{ROOT}/parquet/indicators.parquet",
                         columns=["wbcode", "year", "a2x", "a3ax", "wt", "fin15", "gend1", "fin14", "strata", "idstd"])
    fd["iso"] = fd["wbcode"].astype(str).str[:3]
    keep = {"AFG": 2025, "BGD": 2022, "KHM": 2023, "CAF": 2023, "COD": 2024, "GHA": 2023, "IND": 2022, "IDN": 2023,
            "IRQ": 2022, "LAO": 2024, "MOZ": 2018, "NPL": 2023, "PER": 2023, "STP": 2025, "LKA": 2025,
            "TZA": 2023, "ZMB": 2019, "ZWE": 2016}
    out = []
    for iso, yr in keep.items():
        g = fd[(fd["iso"] == iso) & (fd["year"] == yr)]
        for reg, gg in g.groupby(g["a2x"].astype(str)):
            r = {"iso": iso, "year": yr, "a2x": reg, "n": len(gg)}
            for v in ["fin15", "gend1", "fin14"]:
                m = gg[v].notna()
                r[v] = float((gg.loc[m, v] * gg.loc[m, "wt"]).sum() / gg.loc[m, "wt"].sum()) if m.sum() > 5 else None
                r[v + "_n"] = int(m.sum())
            out.append(r)
    return out


@app.function(volumes={ROOT: VOL}, timeout=1800, cpu=2, memory=16384)
def mixcheck():
    import pandas as pd
    cols = ["wbcode", "year", "sample", "in17", "in18", "in6", "in19", "in7", "in20", "t3", "sector_MS"]
    fd = pd.read_parquet(f"{ROOT}/parquet/indicators.parquet", columns=cols)
    out = {}
    for a_, b_ in [("in17", "in18"), ("in6", "in19"), ("in7", "in20")]:
        both = fd[a_].notna() & fd[b_].notna()
        out[a_ + "_vs_" + b_] = {
            "firms_a": int(fd[a_].notna().sum()), "firms_b": int(fd[b_].notna().sum()), "firms_both": int(both.sum()),
            "both_equal": int((fd.loc[both, a_] == fd.loc[both, b_]).sum()),
            "surveys_a_only": int(fd[fd[a_].notna()].groupby(["wbcode", "year"]).ngroups),
            "surveys_b": int(fd[fd[b_].notna()].groupby(["wbcode", "year"]).ngroups),
            "a_sectors": fd.loc[fd[a_].notna(), "sector_MS"].astype(str).value_counts().to_dict(),
            "b_sectors": fd.loc[fd[b_].notna(), "sector_MS"].astype(str).value_counts().to_dict()}
    out["t3_sectors"] = fd.loc[fd["t3"].notna(), "sector_MS"].astype(str).value_counts().to_dict()
    return out


@app.local_entrypoint()
def main(fn: str = "download", out: str = "out/result.json", file_id: str = ""):
    if fn == "download":
        if not file_id:
            raise SystemExit("pass --file-id <Google Drive file id of the zip>")
        res = download.remote(file_id)
        with open(out, "w") as f:
            json.dump(res, f, indent=1)
        print(json.dumps(res, indent=1)[:3000])
        return
    res = {"download": download, "extract": extract, "convert": convert, "docs": docs, "meta": meta, "profile_informal": profile_informal, "profile_indicators": profile_indicators, "analyse": analyse, "regions": regions, "mixcheck": mixcheck}[fn].remote()
    with open(out, "w") as f:
        json.dump(res, f, indent=1)
    print(json.dumps(res, indent=1)[:3000])
