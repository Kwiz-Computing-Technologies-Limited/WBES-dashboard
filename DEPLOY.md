# Deploying the WBES dashboard

Live service: **https://wbes.kwizresearch.com** (Modal, see below). The Cloud Run service below stopped when Google Cloud billing was switched off; its notes are kept for a return to Cloud Run.

| | |
|---|---|
| Project | `fit-asset-476910-t5` |
| Region | `us-central1` |
| Service | `wbes-dashboard` (Cloud Run, public / unauthenticated) |
| Image repo | `us-central1-docker.pkg.dev/fit-asset-476910-t5/kct-services/wbes-dashboard` |
| Resources | 2 GiB memory, 2 vCPU, CPU boost, scale 0–4 |
| Microdata bucket | `gs://fit-asset-476910-t5-wbes-data/processed.parquet` (private) |

## Modal (current host, wbes.kwizresearch.com)

Since 2 Dec 2026 the dashboard runs on Modal in KCT's workspace (app
`wbes-dashboard`, environment `main`), because Cloud Run stopped when billing
was switched off on the Google Cloud project. The public address
**https://wbes.kwizresearch.com** is a Cloudflare Worker (`wbes-proxy`) in front
of the Modal URL `https://jean4hit--wbes-dashboard-serve.us-east.modal.run`.

```bash
# from the repository root; no data files are needed on the deploying machine
modal deploy deploy/modal/wbes_modal.py
```

- The image is built from this repository's `Dockerfile` with the
  `.gcloudignore` upload rules, so Modal and Cloud Run ship the same files.
- **Firm-level data (from the November 2026 release):** the private
  `processed.parquet` lives only in the private Modal Volume `wbes-data`, at
  `build/formal/processed.parquet`. The deployed app mounts the Volume and reads
  it there (`WBES_PROCESSED_FILE`); a copy on the deploying machine is ignored,
  so an older file can never be baked in by mistake. Set
  `WBES_DATA_MODE=aggregated` in the shell to deploy the public aggregated mode.

### Rebuilding the data (on Modal, next to the raw files)

The raw World Bank files are only in the Volume (`raw/x/...`). The build runs
the repository's own ETL there, in the dashboard's image:

```bash
modal run deploy/modal/wbes_build.py --step formal     # scripts/build_data.R, about 5 minutes
# copy the small aggregate tables back for committing (processed.parquet stays on the Volume)
modal volume get wbes-data build/formal/public/ data/processed/ --force
```

The PR gate's tests also need the firm table; fetch it to a scratch folder
(about 12 MB), never into the repository:
`modal volume get wbes-data build/formal/processed.parquet <scratch>/processed.parquet`.
- **Cost:** one container (1 CPU, 2 GiB) at most, scaling to zero five minutes
  after the last visitor (`WBES_MODAL_SCALEDOWN`, seconds). About USD 0.06 per
  hour while someone is using it, nothing while idle. The spend counts against
  the workspace's monthly Modal credit shared with Kwiz Quants and ClubYetu, so
  the Worker refuses crawlers (`robots.txt` disallows all; known bot user
  agents get a 403) to stop them waking the container.
- **Cold start:** about 20 seconds for the first visitor after an idle spell.
- One container keeps every Shiny session on the same R process; do not raise
  `max_containers` without adding session affinity.

## How data is delivered (Cloud Run, kept for reference)

On Cloud Run the container had the aggregate artifacts **and** `processed.parquet` baked in
(`data/processed/`), so the app read them locally, with no startup download.
`WBES_PROCESSED_URL=gs://fit-asset-476910-t5-wbes-data/processed.parquet` is set
as a **fallback**: if the local file is ever missing, the app downloads it from
that private bucket using the Cloud Run service account
(`156769318979-compute@developer.gserviceaccount.com`, granted
`roles/storage.objectViewer`). Resolution order is local → `gs://` → `https://`
→ run on aggregates only. See `app/logic/data_artifacts.R::resolve_processed_path()`.

## Redeploy (after code or data changes)

```bash
# 1. (only if the WBES data changed) rebuild artifacts from the raw .dta
Rscript scripts/build_data.R

# 2. (only if the microdata changed) refresh the bucket copy
gcloud storage cp data/processed/processed.parquet \
  gs://fit-asset-476910-t5-wbes-data/processed.parquet

# 3. build + deploy (no local Docker needed; uses Cloud Build)
PROJECT=fit-asset-476910-t5 REGION=us-central1 REPO=kct-services \
  ./scripts/deploy_cloudrun.sh
```

`scripts/deploy_cloudrun.sh` enables APIs, ensures the Artifact Registry repo,
builds with Cloud Build, and deploys. To also (re)set the data fallback env var,
add to the `gcloud run deploy` step:
`--set-env-vars WBES_PROCESSED_URL=gs://fit-asset-476910-t5-wbes-data/processed.parquet`.

## Notes

- **Cold starts:** with `min-instances=0` the service scales to zero; the first
  request after idle takes ~15 s (R loads packages + data). Set
  `--min-instances=1` to keep one warm instance (small always-on cost).
- **Cost:** Cloud Run bills per request/CPU-time and is ~free when idle; the
  image sits in Artifact Registry; the bucket holds ~6 MB. All minimal.
- **Never** put `data/assets.zip` (674 MB raw `.dta`) in the image — `.gcloudignore`
  excludes it. It is only needed locally to re-run `scripts/build_data.R`.

## shinyapps.io (public demo)

Live: **https://kwizresearchservices.shinyapps.io/wbes-dashboard/**
(account `kwizresearchservices`, aggregated data mode)

```bash
Rscript scripts/build_public_cells.R                               # once per data refresh
Rscript scripts/deploy_shinyapps.R kwizresearchservices wbes-dashboard
```

The script builds the bundle with `scripts/public_bundle.R` in a clean staging
directory from explicit lists: the app, the public set and the aggregate tables
both data modes share (map coordinates, World Bank API data and the informal
sector tables). Every table goes in as `.rds`, R's own format, written from its
`.parquet` file, so the app reads it without loading arrow (whose library alone
takes about 120 MB of the instance's 1 GB). It writes `.Renviron` with
`WBES_DATA_MODE=aggregated` (shinyapps.io takes environment variables only that
way) and two settings that make R collect garbage sooner (`R_GC_GROWFRAC`,
`R_GC_GROWINCRFRAC`; about 130 MB lower peak), and refuses to deploy if
`processed.parquet`, `assets.zip` or any `.dta` is present. Packages come from `dependencies.R`, because deployment tools do
not read `box::use()`.

`tests/testthat/test-public_memory_live.R` stages the same bundle, starts it as
shinyapps.io does (in its own directory, with its `.Renviron`), opens it in a
browser, sets the filters that make it work from the cells on the pages that
use them, and fails if the R process's peak memory passes 850 MB. It runs in the
Modal tests step (so in the PR gate) and alone with
`modal run deploy/modal/wbes_build.py --step memory`, which prints the
profile.

## Public (aggregated) mode

For a public host that must not carry firm-level microdata (e.g. shinyapps.io):

```bash
Rscript scripts/build_public_cells.R     # writes the data/public/ set
WBES_DATA_MODE=aggregated Rscript -e "shiny::runApp('.', port = 3849)"
```

`scripts/build_public_cells.R` writes the public set to `data/public/`
(git-ignored), and `WBES_DATA_MODE=aggregated` reads it:

- `processed_cells.parquet` collapses the firm table into cells, one per
  economy, survey year, region, income group, sector, size and ownership. Each
  cell holds the survey-weighted mean of every indicator over the firms that
  answered, how many answered and the sum of their survey weights. Every firm
  is in a cell and every answer is kept, however few firms a cell holds:
  nothing is pooled, dropped or blanked (Jean, 15 Dec 2026).
- every other table (`latest`, `country_panel`, `country_sector`, ...) is
  rebuilt from those cells (`app/logic/public_data.R`). Like the firm-level
  tables, each country is at its latest survey and every figure is
  survey-weighted. With `WBES_DATA_MODE=aggregated` the app never reads
  `processed.parquet`; it keeps the cells as rows (one per cell, not one per
  firm, so it starts and runs within the 1 GB of the shinyapps.io instance)
  and weights each cell's mean by its respondents' weights, so every mean and
  count (country, region, sector, size and ownership) equals the firm-level
  one. It switches off the firm-level significance tests, which need spread
  the cells do not carry. Medians cannot be worked out from the cells: they come from the
  rebuilt tables (each economy's latest survey, each survey year, sector, size
  and region), and other views show them as N/A with a note saying why. The
  public set is git-ignored: bundle it from local disk, and leave
  `processed.parquet` out.

## Deep links

`?tab=<module id>` opens a page (e.g. `?tab=country_profile`, `?tab=benchmark`,
`?tab=infrastructure`, `?tab=custom_analysis`); `&country=Kenya` picks the
profile's country and `&countries=Kenya,Uganda` the benchmark set. `?ui=mobile`
forces the phone layout.
