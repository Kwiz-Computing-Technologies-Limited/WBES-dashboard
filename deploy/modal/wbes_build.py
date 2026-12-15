"""WBES data build on Modal, next to the private raw data.

The raw World Bank files live only in the private Modal Volume "wbes-data"
(raw/x/...), never on a laptop or in git. This app runs the repository's own
ETL there, in the same image as the dashboard (the repository Dockerfile):

    modal run deploy/modal/wbes_build.py --step formal
    modal run deploy/modal/wbes_build.py --step aggregates (the committed tables, from the firm table)
    modal run deploy/modal/wbes_build.py --step informal
    modal run deploy/modal/wbes_build.py --step tests      (the test suite, next to the data)
    modal run deploy/modal/wbes_build.py --step figures    (both views' figures, firm and aggregated data)
    modal run deploy/modal/wbes_build.py --step memory     (the public copy's peak memory)

- formal: scripts/build_data.R on the Indicators Database .dta. The firm-level
  table (processed.parquet, private) stays in the Volume at
  build/formal/processed.parquet, where the deployed dashboard reads it
  (deploy/modal/wbes_modal.py mounts the Volume). The small aggregate tables
  are written beside it for committing to the repository:
      modal volume get wbes-data build/formal/public/ data/processed/ --force
- aggregates: scripts/build_aggregates.R on the Volume's firm table, without
  re-reading the raw file: the committed country tables (latest, panel, sector,
  size, region, regional) after a change in how they are computed. They come
  back to the local data/processed/ for committing.
- informal: scripts/build_informal.R on the Informal Sector raw database. It
  writes only aggregate estimates (build/informal/), all of them publishable;
  they come back to the local data/processed/ for committing too.

Nothing here has a web endpoint.
"""

import os
import pathlib
import subprocess

import modal

VOLUME = modal.Volume.from_name("wbes-data")
MNT = "/wbes-data"
FORMAL_DTA = (
    "raw/x/Indicators Database - Global Methodology/ES-Indicators-Database-Global-Methodology/"
    "WBES-Indicators-Database-Global-Methodology_November_11_2026.dta"
)
INFORMAL_DTA = (
    "raw/x/Informal Sector Enterprise Surveys-Combined-Raw-Database/"
    "Informal Sector Enterprise Surveys-Combined-Raw-Database/"
    "Informal-Sector-Enterprise-Surveys-Combined-Raw-Database_November_20_2026.dta"
)
# Aggregates committed to the repository (data/processed/); processed.parquet is not one.
PUBLIC_FILES = [
    "latest.parquet", "country_panel.parquet", "country_sector.parquet", "country_size.parquet",
    "country_region.parquet", "regional.parquet", "country_coordinates.parquet",
    "meta.rds", "wb_macro.rds", "build_info.rds",
]


def _ignore_patterns(root: pathlib.Path) -> list[str]:
    lines = (root / ".gcloudignore").read_text().splitlines()
    pats = [ln.strip() for ln in lines if ln.strip() and not ln.strip().startswith("#")]
    return [p for p in pats if p != ".gitignore"] + ["data/processed/processed.parquet", "data/public/"]


if modal.is_local():
    ROOT = pathlib.Path(__file__).resolve().parents[2]
    image = modal.Image.from_dockerfile(
        ROOT / "Dockerfile", context_dir=ROOT, ignore=_ignore_patterns(ROOT), add_python="3.12",
    )
else:
    image = modal.Image.debian_slim()

app = modal.App("wbes-data-build", image=image)

# The test suite's own needs on top of the dashboard image: testthat, withr,
# shinytest2 and a headless Chromium for the shinytest2 run of the whole app.
test_image = image.run_commands(
    # Google Chrome from Google's signed apt repository (Ubuntu's chromium is a snap)
    "apt-get update && apt-get install -y --no-install-recommends wget gnupg ca-certificates",
    "wget -q -O /usr/share/keyrings/google-linux.asc https://dl.google.com/linux/linux_signing_key.pub",
    "echo 'deb [arch=amd64 signed-by=/usr/share/keyrings/google-linux.asc] "
    "http://dl.google.com/linux/chrome/deb/ stable main' > /etc/apt/sources.list.d/google-chrome.list",
    "apt-get update && apt-get install -y --no-install-recommends google-chrome-stable && rm -rf /var/lib/apt/lists/*",
    # Modal runs as root, where Chrome needs --no-sandbox
    "printf '#!/bin/sh\\nexec /usr/bin/google-chrome --no-sandbox \"$@\"\\n' > /usr/local/bin/chrome-root "
    "&& chmod +x /usr/local/bin/chrome-root",
    "R -q -e \"install.packages(c('testthat','withr','shinytest2','chromote'), Ncpus = 4); "
    "if (!all(c('testthat','shinytest2') %in% rownames(installed.packages()))) quit(status = 1)\"",
).env({"CHROMOTE_CHROME": "/usr/local/bin/chrome-root", "LANG": "C.UTF-8"}) if modal.is_local() else image


def _run(cmd: list[str], log: str) -> int:
    with open(log, "w") as f:
        proc = subprocess.run(cmd, cwd="/srv/app", stdout=f, stderr=subprocess.STDOUT)
    return proc.returncode


def _tail(path: str, n: int = 60) -> str:
    with open(path, errors="replace") as f:
        return "".join(f.readlines()[-n:])


# the public copy's memory profile, written by tests/testthat/test-public_memory_live.R
MEMORY_REPORT = "/tmp/public-memory.txt"


def _memory_report() -> str:
    p = pathlib.Path(MEMORY_REPORT)
    return p.read_text(errors="replace") if p.exists() else ""


@app.function(volumes={MNT: VOLUME}, cpu=4, memory=32768, timeout=3 * 60 * 60)
def formal() -> dict:
    data = pathlib.Path("/srv/app/data")
    src = pathlib.Path(MNT) / FORMAL_DTA
    link = data / src.name
    if link.exists() or link.is_symlink():
        link.unlink()
    link.symlink_to(src)
    out = pathlib.Path(MNT) / "build/formal"
    (out / "public").mkdir(parents=True, exist_ok=True)
    log = str(out / "build_data.log")
    rc = _run(["Rscript", "scripts/build_data.R"], log)
    res = {"rc": rc, "log_tail": _tail(log)}
    if rc == 0:
        proc = data / "processed"
        subprocess.run(["cp", str(proc / "processed.parquet"), str(out / "processed.parquet")], check=True)
        for name in PUBLIC_FILES:
            if (proc / name).exists():
                subprocess.run(["cp", str(proc / name), str(out / "public" / name)], check=True)
        res["files"] = {p.name: p.stat().st_size for p in sorted((out / "public").iterdir())}
        res["processed_bytes"] = (out / "processed.parquet").stat().st_size
    VOLUME.commit()
    return res


@app.function(volumes={MNT: VOLUME}, cpu=2, memory=16384, timeout=60 * 60)
def informal() -> dict:
    out = pathlib.Path(MNT) / "build/informal"
    out.mkdir(parents=True, exist_ok=True)
    log = str(out / "build_informal.log")
    env_src = str(pathlib.Path(MNT) / INFORMAL_DTA)
    os.environ["WBES_INFORMAL_DTA"] = env_src
    os.environ["WBES_INFORMAL_OUT"] = str(out)
    os.environ["WBES_FORMAL_DTA"] = str(pathlib.Path(MNT) / FORMAL_DTA)   # for the side-by-side table
    os.environ["WBES_CHECK_SURVEY"] = "1"   # check the standard errors against the survey package
    rc = _run(["Rscript", "scripts/build_informal.R"], log)
    res = {"rc": rc, "log_tail": _tail(log)}
    if rc == 0:
        tables = [p for p in sorted(out.iterdir()) if p.suffix == ".parquet"]
        res["files"] = {p.name: p.stat().st_size for p in tables}
        res["blobs"] = {p.name: p.read_bytes() for p in tables}   # aggregate estimates only
    VOLUME.commit()
    return res


# The country tables the repository commits (aggregates only)
AGGREGATE_FILES = [
    "latest.parquet", "country_panel.parquet", "country_sector.parquet", "country_size.parquet",
    "country_region.parquet", "regional.parquet", "build_info.rds",
]


@app.function(volumes={MNT: VOLUME}, cpu=4, memory=16384, timeout=60 * 60)
def aggregates() -> dict:
    """The committed country tables, rebuilt from the Volume's firm table
    (scripts/build_aggregates.R), for the repository's data/processed/. Reads
    the firm table only; returns the aggregate tables, never a firm."""
    proc = pathlib.Path("/srv/app/data/processed")
    src = pathlib.Path(MNT) / "build/formal/processed.parquet"
    if not src.exists():
        return {"rc": 1, "log_tail": "build/formal/processed.parquet is not on the Volume"}
    subprocess.run(["cp", str(src), str(proc / "processed.parquet")], check=True)
    log = "/tmp/aggregates.log"
    rc = _run(["Rscript", "scripts/build_aggregates.R"], log)
    res = {"rc": rc, "log_tail": _tail(log)}
    if rc == 0:
        res["blobs"] = {name: (proc / name).read_bytes() for name in AGGREGATE_FILES}
        res["files"] = {name: len(b) for name, b in res["blobs"].items()}
    return res


@app.function(image=test_image, volumes={MNT: VOLUME}, cpu=4, memory=16384, timeout=60 * 60)
def tests() -> dict:
    """The repository's test suite, with the private firm table from the Volume
    and the public set built from it, so the live tests run in both data modes.

    Runs where the data is, so a laptop low on memory need not. The image holds
    the working tree it was built from (the commit being tested).
    """
    proc = pathlib.Path("/srv/app/data/processed")
    src = pathlib.Path(MNT) / "build/formal/processed.parquet"
    if src.exists():
        subprocess.run(["cp", str(src), str(proc / "processed.parquet")], check=True)
        # the public set the aggregated mode reads, built from it and kept in this
        # container, so the live tests check both data modes
        rc = _run(["Rscript", "scripts/build_public_cells.R"], "/tmp/cells.log")
        if rc != 0:
            return {"rc": rc, "log_tail": _tail("/tmp/cells.log")}
    log = "/tmp/tests.log"
    os.environ["WBES_MEMORY_REPORT"] = MEMORY_REPORT
    rc = _run(["Rscript", "tests/testthat.R"], log)
    # every failure block (testthat starts each with a "──" or "Failure"/"Error" line), then the tail
    with open(log, errors="replace") as f:
        lines = [ln for ln in f.readlines() if not ln.startswith(("INFO [", "WARN ["))]
    blocks = []
    for i, ln in enumerate(lines):
        if ln.startswith(("── Failure", "── Error", "FAILURE:", "ERROR:", "Failure (", "Error (")):
            blocks.append("".join(lines[i:i + 12]))
    return {"rc": rc, "log_tail": "\n".join(blocks) + _memory_report() + "".join(lines[-15:])}


@app.function(image=test_image, volumes={MNT: VOLUME}, cpu=4, memory=16384, timeout=60 * 60)
def figures() -> dict:
    """The figures each view shows on the full data, in both data modes, and the
    desktop/phone parity check on it (scripts/view_figures_report.R).

    Firm mode reads the private firm table from the Volume; aggregated mode reads
    the public cells, built here from it (scripts/build_public_cells.R) and kept
    only in this container. The report holds counts and averages, never a firm.
    """
    proc = pathlib.Path("/srv/app/data/processed")
    src = pathlib.Path(MNT) / "build/formal/processed.parquet"
    if not src.exists():
        return {"rc": 1, "log_tail": "build/formal/processed.parquet is not on the Volume"}
    subprocess.run(["cp", str(src), str(proc / "processed.parquet")], check=True)
    rc = _run(["Rscript", "scripts/build_public_cells.R"], "/tmp/cells.log")
    if rc != 0:
        return {"rc": rc, "log_tail": _tail("/tmp/cells.log")}
    log = "/tmp/figures.log"
    rc = _run(["Rscript", "scripts/view_figures_report.R"], log)
    # the whole report (counts and averages only), without log and chart-library chatter
    noise = ("INFO [", "WARN [", "No trace type", "No scatter mode", "  Setting the mode", "  Read more",
             "  Based on info", "A marker object", "Adding markers", "Loading required package",
             "Warning message", "  unable to translate", "In parse(")
    with open(log, errors="replace") as f:
        lines = [ln for ln in f.readlines()
                 if not ln.startswith(noise) and not (ln.strip() and set(ln.strip()) <= set(".0123456789"))]
    return {"rc": rc, "log_tail": _tail("/tmp/cells.log", 6) + "".join(lines)}


@app.function(image=test_image, volumes={MNT: VOLUME}, cpu=4, memory=16384, timeout=60 * 60)
def memory() -> dict:
    """The public copy's peak memory (tests/testthat/test-public_memory_live.R):
    the public set built here from the firm table, which is then removed, so the
    app runs as shinyapps.io runs it. The test suite (the tests step) runs the
    same check; this runs it alone."""
    proc = pathlib.Path("/srv/app/data/processed")
    src = pathlib.Path(MNT) / "build/formal/processed.parquet"
    if not src.exists():
        return {"rc": 1, "log_tail": "build/formal/processed.parquet is not on the Volume"}
    subprocess.run(["cp", str(src), str(proc / "processed.parquet")], check=True)
    rc = _run(["Rscript", "scripts/build_public_cells.R"], "/tmp/cells.log")
    (proc / "processed.parquet").unlink()
    if rc != 0:
        return {"rc": rc, "log_tail": _tail("/tmp/cells.log")}
    log = "/tmp/memory.log"
    os.environ["WBES_MEMORY_REPORT"] = MEMORY_REPORT
    rc = _run(["Rscript", "-e", "options(box.path = getwd()); testthat::test_file("
               "'tests/testthat/test-public_memory_live.R', reporter = 'summary', stop_on_failure = TRUE)"], log)
    return {"rc": rc, "log_tail": _tail("/tmp/cells.log", 2) + _memory_report() + _tail(log, 25)}


@app.local_entrypoint()
def main(step: str = "formal"):
    fn = {"formal": formal, "aggregates": aggregates, "informal": informal, "tests": tests,
          "figures": figures, "memory": memory}[step]
    res = fn.remote()
    print(f"exit code: {res['rc']}")
    # aggregate tables for committing, written to the local data/processed/
    for name, data in res.get("blobs", {}).items():
        (pathlib.Path("data/processed") / name).write_bytes(data)
        print(f"  wrote data/processed/{name}")
    for k, v in res.get("files", {}).items():
        print(f"  {k:28s} {v:>12,d} bytes")
    if "processed_bytes" in res:
        print(f"  processed.parquet (stays on the Volume) {res['processed_bytes']:,d} bytes")
    print(res["log_tail"])
    if res["rc"] != 0:
        raise SystemExit(res["rc"])   # a failed build or test run fails the command too
