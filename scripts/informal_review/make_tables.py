# Aggregate tables for the informal-sector review, from the JSON summaries in out/
# (written by wbes_data_lab.py). Run from the folder that holds out/; writes report/t_*.csv.
import json, csv, collections, math
O = "out/"; R = "report/"
a = json.load(open(O + "analysis.json"))
pi = json.load(open(O + "profile_informal.json"))
pd_ = json.load(open(O + "profile_indicators.json"))
reg = pd_["region_labels"]
fregion = {}
for r in pd_["coverage"]:
    fregion[r["wbcode"][:3]] = reg[str(int(float(r["region"])))]
abr = pi["country_abr"]
NAMES = {"Afghanistan2025": "Afghanistan", "Bangladesh2022": "Bangladesh", "Cambodia2024": "Cambodia",
         "Central African Republic2023": "Central African Republic", "Congo Dem Rep2024": "Congo, Dem. Rep.",
         "Ghana2022": "Ghana", "India2022": "India", "Indonesia2023": "Indonesia", "Iraq2021": "Iraq",
         "Lao PDR2019": "Lao PDR", "Lao PDR2026": "Lao PDR", "Mozambique2018": "Mozambique", "Nepal2024": "Nepal",
         "Peru2022": "Peru", "Sao Tome and Principe2026": "Sao Tome and Principe", "Somalia2019": "Somalia",
         "Sri Lanka2026": "Sri Lanka", "Sudan2022": "Sudan", "Tanzania2023": "Tanzania", "Yemen2026": "Yemen, Rep.",
         "Zambia2020": "Zambia", "Zimbabwe2017": "Zimbabwe"}
def wy(w): return int(w[-4:])
def lab(w): return f"{NAMES[w]} {wy(w)}"
# coverage
cov = collections.defaultdict(lambda: {"cities": set(), "n": 0, "years": set(), "sumw": 0.0, "wtype": set()})
for r in pi["coverage"]:
    c = cov[r["country"]]; c["cities"].add(r["cityx"]); c["n"] += int(r["n"])
    if r["a14y"] != "nan": c["years"].add(int(float(r["a14y"])))
for r in a["weight_checks"]:
    c = cov[r["wave"]]; c["sumw"] += (r["sum_wweak"] if r["sum_wweak"] else r["sum_wmedian"]); c["wtype"].add(r["wtype"].replace("none,", ""))
with open(R + "t_coverage.csv", "w", newline="") as f:
    w = csv.writer(f); w.writerow(["wave", "label", "iso", "region", "cities", "n_cities", "interviews", "fieldwork", "weight", "est_businesses"])
    for k in sorted(cov, key=lambda k: (wy(k), k)):
        c = cov[k]; ys = sorted(c["years"])
        w.writerow([k, lab(k), abr[k], fregion.get(abr[k], ""), "; ".join(sorted(c["cities"])), len(c["cities"]), c["n"],
                    f"{ys[0]}" if len(ys) == 1 else f"{ys[0]}-{ys[-1]}", "/".join(sorted(c["wtype"])), round(c["sumw"])])
# informal estimates (wave level and city level)
with open(R + "t_informal_est.csv", "w", newline="") as f:
    w = csv.writer(f); w.writerow(["wave", "label", "iso", "city", "var", "est", "se", "n"])
    for e in a["informal_est"]:
        w.writerow([e["wave"], lab(e["wave"]), abr[e["wave"]], e["city"], e["var"], e["est"], e["se"], e["n"]])
with open(R + "t_weight_checks.csv", "w", newline="") as f:
    keys = list(a["weight_checks"][0].keys())
    w = csv.writer(f); w.writerow(["label"] + keys)
    for r in a["weight_checks"]: w.writerow([lab(r["wave"])] + [r[k] for k in keys])
with open(R + "t_weight_sens.csv", "w", newline="") as f:
    w = csv.writer(f); w.writerow(["wave", "label", "var", "unweighted", "wweak", "wmedian", "wstrict"])
    for r in a["weight_sensitivity"]: w.writerow([r["wave"], lab(r["wave"]), r["var"], r["unweighted"], r["wweak"], r["wmedian"], r["wstrict"]])
with open(R + "t_formal_matched.csv", "w", newline="") as f:
    w = csv.writer(f); w.writerow(["iso", "year", "sub", "var", "est", "se", "n"])
    for e in a["formal_est_matched"]: w.writerow([e["wbcode"][:3], int(e["year"]), e["sub"], e["var"], e["est"], e["se"], e["n"]])
with open(R + "t_latest.csv", "w", newline="") as f:
    keys = sorted({k for r in a["latest"] for k in r})
    w = csv.writer(f); w.writerow(keys)
    for r in a["latest"]: w.writerow([r.get(k) for k in keys])
with open(R + "t_medians.csv", "w", newline="") as f:
    w = csv.writer(f); w.writerow(["wave", "label", "median_workers", "median_owner_age"])
    for r in a["informal_medians"]: w.writerow([r["wave"], lab(r["wave"]), r["median_workers"], r["median_owner_age"]])
json.dump({"labels": {k: lab(k) for k in NAMES}, "abr": abr}, open(R + "waves.json", "w"))
print("ok")
