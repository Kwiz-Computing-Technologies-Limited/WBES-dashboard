# Markdown tables for docs/informal-sector-review.md, from report/t_*.csv (make_tables.py).
import csv, json, collections
R = "report/"
cov = list(csv.DictReader(open(R + "t_coverage.csv")))
est = list(csv.DictReader(open(R + "t_informal_est.csv")))
med = {r["wave"]: r for r in csv.DictReader(open(R + "t_medians.csv"))}
fm = list(csv.DictReader(open(R + "t_formal_matched.csv")))
out = []
# Table: coverage
out.append("TABLE_COVERAGE")
out.append("| Survey | Cities | Interviews | Fieldwork | Weight used | Estimated informal businesses in these cities |")
out.append("|---|---|---:|---|---|---:|")
for r in cov:
    out.append(f"| {r['label']} | {r['cities']} | {int(r['interviews']):,} | {r['fieldwork'].replace('-', ' to ')} | {r['weight']} | {int(r['est_businesses']):,} |")
E = collections.defaultdict(dict)
for e in est:
    if e["city"] == "ALL":
        E[e["wave"]][e["var"]] = e
def g(w, v, d=0):
    e = E[w].get(v)
    if not e or e["est"] in ("", "None") or int(e["n"]) < 30:
        return "n.a."
    return f"{float(e['est']):.{d}f}"
out.append("")
out.append("TABLE_PROFILE")
vs = [("one_person", "One person"), ("home_based", "Run from home"), ("female_owner", "Woman owner"),
      ("bank_account", "Bank account"), ("mobile_money", "Mobile money"), ("has_loan", "Has a loan"),
      ("grid_connected", "On the grid*"), ("written_records", "Written records"), ("bribes_to_operate", "Pays bribes to operate")]
out.append("| Survey | Median people working | " + " | ".join(l + " (%)" for _, l in vs) + " |")
out.append("|---|---:|" + "---:|" * len(vs))
for r in cov:
    w = r["wave"]
    mw = med[w]["median_workers"]
    out.append(f"| {r['label']} | {float(mw):.0f} | " + " | ".join(g(w, v) for v, _ in vs) + " |")
# Appendix: national matched table
F = collections.defaultdict(dict); years = collections.defaultdict(set)
for e in fm:
    F[(e["iso"], int(e["year"]), e["sub"])][e["var"]] = e; years[e["iso"]].add(int(e["year"]))
def fg(d, v):
    e = d.get(v)
    if not e or e["est"] in ("", "None") or int(e["n"]) < 30:
        return "n.a."
    return f"{float(e['est']):.0f}"
out.append("")
out.append("TABLE_MATCHED")
pairs = [("bank_account", "fin15", "Bank account"), ("female_owner", "gend1", "Woman owner"),
         ("fin20_like", "fin20", "No need for a loan"), ("fin26_like", "fin26", "Did not apply: terms")]
out.append("| Informal survey | Formal survey (years apart) | " + " | ".join(f"{l}: informal / formal / formal small" for _, _, l in pairs) + " |")
out.append("|---|---|" + "---|" * len(pairs))
for r in cov:
    w = r["wave"]; iso = r["iso"]; wy = int(w[-4:])
    ys = sorted(years.get(iso, []))
    if not ys:
        continue
    fy = min(ys, key=lambda y: abs(y - wy))
    fa = F[(iso, fy, "all")]; fs = F[(iso, fy, "small")]
    flag = "" if abs(fy - wy) <= 2 else " (too far apart)"
    cells = []
    for iv, fv, _ in pairs:
        iv_ = g(w, iv)
        if iv in ("fin20_like", "fin26_like") and w == "Sri Lanka2026":
            iv_ = "n.a."
        cells.append(f"{iv_} / {fg(fa, fv)} / {fg(fs, fv)}")
    out.append(f"| {r['label']} | {fy} ({fy - wy:+d}){flag} | " + " | ".join(cells) + " |")
open(R + "tables.md", "w").write("\n".join(out) + "\n")
print("\n".join(out))
