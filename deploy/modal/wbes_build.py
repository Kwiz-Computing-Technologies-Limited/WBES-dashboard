"""WBES data build on Modal, next to the private raw data.

The raw World Bank files live only in the private Modal Volume "wbes-data"
(raw/x/...), never on a laptop or in git. This app runs the repository's own
ETL there, in the same image as the dashboard (the repository Dockerfile):

    modal run deploy/modal/wbes_build.py --step formal
    modal run deploy/modal/wbes_build.py --step informal

- formal: scripts/build_data.R on the Indicators Database .dta. The firm-level
  table (processed.parquet, private) stays in the Volume at
  build/formal/processed.parquet, where the deployed dashboard reads it
  (deploy/modal/wbes_modal.py mounts the Volume). The small aggregate tables
  are written beside it for committing to the repository:
      modal volume get wbes-data build/formal/public/ data/processed/ --force
- informal: scripts/build_informal.R on the Informal Sector raw database. It
  writes only aggregate estimates (build/informal/), all of them publishable.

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


def _run(cmd: list[str], log: str) -> int:
    with open(log, "w") as f:
        proc = subprocess.run(cmd, cwd="/srv/app", stdout=f, stderr=subprocess.STDOUT)
    return proc.returncode


def _tail(path: str, n: int = 60) -> str:
    with open(path, errors="replace") as f:
        return "".join(f.readlines()[-n:])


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
    os.environ["WBES_CHECK_SURVEY"] = "1"   # check the standard errors against the survey package
    rc = _run(["Rscript", "scripts/build_informal.R"], log)
    res = {"rc": rc, "log_tail": _tail(log)}
    if rc == 0:
        res["files"] = {p.name: p.stat().st_size for p in sorted(out.iterdir()) if p.suffix == ".parquet"}
    VOLUME.commit()
    return res


@app.local_entrypoint()
def main(step: str = "formal"):
    fn = {"formal": formal, "informal": informal}[step]
    res = fn.remote()
    print(f"exit code: {res['rc']}")
    for k, v in res.get("files", {}).items():
        print(f"  {k:28s} {v:>12,d} bytes")
    if "processed_bytes" in res:
        print(f"  processed.parquet (stays on the Volume) {res['processed_bytes']:,d} bytes")
    print(res["log_tail"])
