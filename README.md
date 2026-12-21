# registry

Study metadata lives in `studies/<folder>.yml` stub files. Bibliography authors are stored once, in BibTeX form (`author`: `Family, Given and Family, Given`). The registry stub is the source of truth for author names after onboarding; study-repo `author` is onboarding metadata only. Display strings and the derived `index.csv` / `shiny_studies.json` catalog column are built from registry `author` at read time. Rebuild derived registry files with `refresh_registry(".")` (or `Rscript scripts/build_index.R .`). Rendering `index.qmd` also writes a full `index.csv` (including `collections`, `maintainer_*`, `languages`) for `replicateEverything` and Shiny.

**GitHub Pages** publishes only `docs/` at the site root `https://replicate-anything.github.io/registry/`. The public cover is `docs/index.html`. The public audit report is `docs/audit_everything.html`, served as `https://replicate-anything.github.io/registry/audit_everything.html`. Keep `index.qmd` and `audit_everything.qmd` as sources. After a safe render beside those sources, copy the HTML into `docs/` and delete any root leftover `index.html` or `audit_everything.html`. Do not use `quarto render ... --output-dir docs`; that recreates `docs/` and can wipe the other Pages file. The catalog is a study bibliography: re-render it when stubs change. Audit runs update `docs/audit_everything.html`, not the cover table.

**Maintainer guide:** [guides/registry-management.md](guides/registry-management.md) — catalog updates, artifact checks, audit workflow, Shiny deploy.

**Registry audit:** [`audit_everything()`](https://github.com/replicate-anything/replicateEverything) walks every table and figure in the index. From this repo root:

```bash
Rscript scripts/run_audit.R
# HTML only (no live run). Render beside the qmd, then copy into docs/ so
# docs/index.html is not wiped by --output-dir docs.
quarto render audit_everything.qmd -P refresh:false
# then copy audit_everything.html to docs/audit_everything.html
# and delete the root leftover audit_everything.html
```

This upserts `audit_jobs.csv` (doi × object × engine) and rebuilds derived `audit_summary.json` (Shiny health bar), `audit_latest.rds` (full portfolio snapshot), generated `docs/audit_everything.html` (user-facing report), and per-study **`exhibit_toc/<folder>.json`** (Shiny Tables & figures ticks: build / verified / timing). The folder stem matches `studies/<folder>.yml`. Subset audits (`dois` / `collections`) no longer wipe other studies. The HTML is generated after each store write; do not hand-edit it.

Studies keep only a lightweight stub in `studies/`. Materials live in the linked study repository. Root `replication.yml` is the contract: canonical folders `code/`, `data/`, `outputs/`; yaml names any remapped path. See [guides/folder-replication.md](guides/folder-replication.md). Contributors run `replicateEverything::check_and_bake_study()` against the study; maintainers write the stub with `register_study()` and refresh with `refresh_registry()`.
