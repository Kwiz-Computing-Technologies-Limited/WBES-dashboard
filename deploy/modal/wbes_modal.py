"""WBES dashboard on Modal (optional host; the app itself stays host-agnostic).

Deploy from the repository root:

    modal deploy deploy/modal/wbes_modal.py

The image is built from the same Dockerfile as Cloud Run, with the same upload
rules as .gcloudignore. The firm-level table (processed.parquet, private World
Bank data) is no longer baked in from the deploying machine: the data build
(deploy/modal/wbes_build.py) writes it to the private Modal Volume "wbes-data",
and the app reads it from there (WBES_PROCESSED_FILE), so nothing private has
to be downloaded to deploy. A processed.parquet left on the deploying machine
is ignored. Without the Volume file the app falls back to the committed
aggregates. Set WBES_DATA_MODE=aggregated in the environment of the deploying
shell to force the public aggregated mode instead.

Cost guard rails: the container scales to zero after SCALEDOWN seconds without
traffic, and at most one container runs, which also keeps every Shiny session
on the same R process (Shiny sessions are sticky to one process).
"""

import os
import pathlib
import subprocess

import modal

PORT = 8080
SCALEDOWN = int(os.environ.get("WBES_MODAL_SCALEDOWN", "300"))


def _ignore_patterns(root: pathlib.Path) -> list[str]:
    """The Cloud Build upload rules, reused so both hosts ship the same files."""
    lines = (root / ".gcloudignore").read_text().splitlines()
    pats = [ln.strip() for ln in lines if ln.strip() and not ln.strip().startswith("#")]
    return [p for p in pats if p != ".gitignore"] + ["data/processed/processed.parquet"]


env = {"WBES_DATA_MODE": os.environ["WBES_DATA_MODE"]} if os.environ.get("WBES_DATA_MODE") else {}
DATA_MOUNT = "/wbes-data"
env["WBES_PROCESSED_FILE"] = f"{DATA_MOUNT}/build/formal/processed.parquet"

if modal.is_local():
    # The image is defined on the deploying machine only; inside the container
    # this module is imported from /root, where the repository is not present.
    ROOT = pathlib.Path(__file__).resolve().parents[2]
    image = modal.Image.from_dockerfile(
        ROOT / "Dockerfile",
        context_dir=ROOT,
        ignore=_ignore_patterns(ROOT),
        add_python="3.12",
    ).env({"PORT": str(PORT), **env})
else:
    image = modal.Image.debian_slim()  # placeholder; the deployed image is used

app = modal.App("wbes-dashboard", image=image)


@app.function(
    volumes={DATA_MOUNT: modal.Volume.from_name("wbes-data")},
    cpu=1.0,
    memory=2048,
    min_containers=0,
    max_containers=1,
    scaledown_window=SCALEDOWN,
    timeout=6 * 60 * 60,
)
@modal.concurrent(max_inputs=100)
@modal.web_server(PORT, startup_timeout=240)
def serve():
    subprocess.Popen(
        [
            "R",
            "-q",
            "-e",
            f"options(shiny.port = {PORT}L, shiny.host = '0.0.0.0'); shiny::runApp('/srv/app')",
        ]
    )
