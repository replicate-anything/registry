# Registry management

This guide lists the routine steps maintainers use to keep the [registry](https://github.com/replicate-anything/registry) consistent, audited, and visible in the Shiny app.

## Layout

| Path | Role |
|------|------|
| `studies/<folder>.yml` | Lightweight stub per study (DOI, title, repo link) |
| `index.qmd` | Source for the HTML catalog; also refreshes `index.csv` (full stub fields) |
| `index.csv` | Machine-readable index (`replicateEverything`, Shiny) — includes `collections`, `maintainer_*`, `languages` |
| `audit_everything.qmd` | Quarto source for the user-facing audit report |
| `docs/` | The only GitHub Pages folder. Published at `https://replicate-anything.github.io/registry/` |
| `docs/index.html` | Cover bibliography served as `https://replicate-anything.github.io/registry/` |
| `docs/audit_everything.html` | Generated user-facing HTML report, served as `https://replicate-anything.github.io/registry/audit_everything.html` (do not hand-edit) |
| `audit_jobs.csv` | Upsert store of per-job rows (doi × object × engine) |
| `audit_summary.json` | Derived portfolio counts + `progress` (Shiny health bar) |
| `audit_latest.rds` | Derived full `audit_everything` snapshot from the CSV |
| `guides/` | Contributor checklists |
| `scripts/` | Maintainer automation |

Study repos keep code, data, and display outputs. Root `replication.yml` maps the DAG. The registry only holds stubs and generated indexes.

## Prerequisites

- R ≥ 4.1, [Quarto](https://quarto.org/) (for `index.qmd` and `audit_everything.qmd`)
- Latest [`replicateEverything`](https://github.com/replicate-anything/replicateEverything) from GitHub
- Local monorepo checkout with `registry/`, study repos, and (for Stata studies) Stata installed
- For day-to-day maintainer audits of working trees: `configure_local_monorepo()` so runs use sibling study folders
- For a GitHub-clone-faithful audit (gitignored `original/` absent until fetched): do **not** prefer sibling folders; the package materializes yaml `dataverse.files` into the resolved study/cache root. Sibling checkouts can hide missing remote inputs.

```r
library(replicateEverything)
configure_local_monorepo("/path/to/replicate_everything")
options(replicateEverything.registry_root = "/path/to/replicate_everything/registry")
```

## Add or update a study

### Folder-backed

1. Create or update the study repo (`replication.yml`, `code/`, `data/`, `outputs/`).
2. Contributor: `check_and_bake_study(".")` (validates and optionally bakes `outputs/` via `build_study_outputs()`).
3. Add **substantive checks** (`tests/substantive/<step_id>.R`) where published benchmarks are available; see Fearon & Laitin `tab_1`.
4. Maintainer: `register_study(study_path)` writes `studies/<folder>.yml` in this repo from the study's `replication.yml`. Studies never commit a local `registry/` handoff.
5. Re-render the catalog (below).

Contributor checklist: `vignette("folder-replication-checklist", package = "replicateEverything")`. Short pointer: [folder-replication.md](folder-replication.md).

### Remapped layouts

If code or outputs are not at the canonical defaults, `replication.yml` must name those paths. Then use the same contributor/maintainer steps as any other study.

## Refresh the catalog (`index.csv`)

After any stub change, rebuild derived registry files (preferred):

```r
# Light: index.csv + shiny_studies.json + seed audit gaps + summary
refresh_registry(".")
```

Or rebuild the index only via the script:

```bash
cd registry
Rscript scripts/build_index.R .
# or: Rscript -e 'replicateEverything:::build_registry_index(".")'
```

Optionally re-render the HTML catalog (also writes a full `index.csv` with
`collections`, `maintainer_*`, and `languages` — do not hand-edit a thin CSV):

```bash
quarto render index.qmd
# GitHub Pages publishes only docs/ at the site root.
# Copy the rendered cover into docs/, then delete the root leftover.
cp index.html docs/index.html
rm index.html
```

Do not use `quarto render index.qmd --output-dir docs`; that recreates `docs/` and can wipe `docs/audit_everything.html`.

The cover table lists public `studies/*.yml` stubs (drafts in `drafts/` stay out). Re-render it when the study list changes. Audit jobs update `docs/audit_everything.html`; they do not refresh the cover bibliography.

Commit `index.csv`, `docs/index.html`, and changed `studies/*.yml`. Do not commit a root `index.html`.

## Check artifact consistency

Precomputed files referenced in `replication.yml` (for Shiny **Display**):

```bash
Rscript scripts/validate_outputs.R
```

Optional single-study check from R:

```r
validate_outputs("10.1017/S0003055403000534", what = "everything")
```

This does **not** run live replications; it only checks that declared artifact paths exist.

## Registry-wide audit (live replications)

The audit runs **every table and figure** in **each listed engine** (R and Stata where both exist). Each object gets a time limit (`patience`, default 20 seconds). Failures are recorded; the run continues.

As of replicateEverything **0.7.40**, each audit **upserts** into `audit_jobs.csv` and rebuilds derived `audit_summary.json` / `audit_latest.rds` from the **full** CSV. A one-DOI or one-collection run does **not** wipe other studies from the Shiny health bar.

### What gets saved

Rendering `audit_everything.qmd` (or `scripts/run_audit.R`) writes:

| File | Used by |
|------|---------|
| `audit_jobs.csv` | Canonical job store (upsert); source of truth for portfolio state |
| `audit_summary.json` | Shiny health bar (`load_registry_audit_summary()`; baked `progress`) |
| `audit_latest.rds` | Detailed results, Quarto `refresh:false` inputs (full CSV) |
| `docs/audit_everything.html` | User-facing report. Generated after every successful audit store write, including partial DOI audits. Do not hand-edit. |

`audit_everything()` upserts jobs and rebuilds JSON/RDS; the package then recompiles `docs/audit_everything.html` with `refresh: false` (no second live audit). If Quarto is missing, the audit still succeeds and a warning is printed.

A stale HTML date versus `last_checked_at` in `audit_jobs.csv` means the recompile hook failed.

### Which helper to call

| Goal | Call |
|------|------|
| Light refresh (index + Shiny cache + seed + bake ticks + summary + audit HTML) | `refresh_registry(...)` |
| Live replications (full or subset) | `refresh_registry(audit = TRUE)` / `audit = <dois>`, or `audit_everything(...)` / Quarto |
| Read-only portfolio health | `audit_report(...)` |

`audit_everything()` already upserts and refreshes the derived files; you do not need a separate summary rebuild after a normal audit.

### Recommended command (monorepo)

From the registry repo root:

```bash
# Live audit from R (preferred). Store write recompiles docs/audit_everything.html.
Rscript scripts/run_audit.R

# HTML only, from saved jobs / RDS (no live run).
# Do not use --output-dir docs: Quarto recreates that folder and deletes docs/index.html.
quarto render audit_everything.qmd -P refresh:false
# then copy audit_everything.html to docs/audit_everything.html
# and delete the root leftover audit_everything.html
```

Default Quarto param is now `refresh: false`. Pass `-P refresh:true` only when you intend a live audit from Quarto.

Set the monorepo root if not using a sibling layout:

```bash
export REPLICATE_MONOREPO=/path/to/replicate_everything   # Linux/macOS
# PowerShell: $env:REPLICATE_MONOREPO = "C:/path/to/replicate_everything"
Rscript scripts/run_audit.R
```

### After a full audit

1. Commit `audit_jobs.csv`, `audit_summary.json`, `audit_latest.rds`, and `docs/audit_everything.html` (generated; do not hand-edit).
2. Push **registry** (Shiny health bar reads `audit_summary.json` from GitHub when no local copy exists).
3. Optional — refresh the package vignette snapshot (avoids re-running audit on pkgdown); prefer the registry RDS (full portfolio), not a filtered in-memory return value:

```r
file.copy(
  "registry/audit_latest.rds",
  "replicateEverything/inst/vignette-data/audit_latest.rds",
  overwrite = TRUE
)
```

4. Optional — redeploy Shiny: `save_local_shiny()` in your server app directory. Health bar still reads baked `audit_summary.json` (local checkout or GitHub raw); no app code change required for the CSV store.

### Subset audit (one study)

Safe for the health bar: upserts that DOI’s jobs and rebuilds the **portfolio** summary from the full CSV.

```r
audit_everything(
  patience = 30,
  dois = "10.1596/1813-9450-10626",
  registry_root = normalizePath(".")
)
```

Or Quarto params: `dois: ["10.1596/1813-9450-10626"]`.

The store write recompiles the user-facing HTML from the **full** jobs CSV / RDS (`refresh: false`). You do not need a separate Quarto step after a normal `audit_everything()` call.

## Deploy Shiny

```r
library(replicateEverything)
setwd("/path/to/shiny_apps/replicate")  # server app directory
save_local_shiny()                       # writes app.R + www/ here
```

Create `local.R` once from `local.R.example` (registry path, Stata executable, etc.). `local.R` is never overwritten on update.

## Typical release checklist

1. Study repos updated and pushed.
2. `studies/<folder>.yml` stubs current.
3. Rebuild index: `Rscript scripts/build_index.R .` (and `quarto render index.qmd`, then copy `index.html` to `docs/index.html` and delete the root leftover) → commit `index.csv` / `docs/index.html`.
4. `Rscript scripts/validate_outputs.R`.
5. Live audit (`audit_everything()` / `Rscript scripts/run_audit.R`) → commit `audit_jobs.csv` + audit JSON/RDS/`docs/audit_everything.html` (includes substantive checks when studies define `tests/substantive/`). Confirm the HTML finished date is not older than CSV `last_checked_at`.
6. Copy `audit_latest.rds` to `replicateEverything/inst/vignette-data/` if publishing the package.
7. Push registry + study repos; update server Shiny copy if needed.

## CI

`.github/workflows/replications.yml` runs `scripts/build_outputs.R` (`build_outputs(doi = "everywhere", what = "everything")`), which builds studies checked out locally in the runner and skips studies without a local checkout. Artifact builds otherwise happen in study repos. The full live audit is a maintainer job (Stata, data, patience).
