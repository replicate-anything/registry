# registry

Study metadata lives in `studies/<folder>.yml` stub files. Rebuild derived registry files with `refresh_registry(".")` (or `Rscript scripts/build_index.R .`). Rendering `index.qmd` updates `index.html` and also writes a full `index.csv` (including `collections`, `maintainer_*`, `languages`) for `replicateEverything` and Shiny. Copy the rendered catalog to `docs/index.html` when GitHub Pages publishes `docs/` at the site root. The catalog is a study bibliography: re-render it when stubs change. Audit runs update `docs/audit_everything.html`, not the cover table.

**Maintainer guide:** [guides/registry-management.md](guides/registry-management.md) — catalog updates, artifact checks, audit workflow, Shiny deploy.

**Registry audit:** [`audit_everything()`](https://github.com/replicate-anything/replicateEverything) walks every table and figure in the index. From this repo root:

```bash
Rscript scripts/run_audit.R
# HTML only (no live run): quarto render audit_everything.qmd --output-dir docs -P refresh:false
```

This upserts `audit_jobs.csv` (doi × object × engine) and rebuilds derived `audit_summary.json` (Shiny health bar), `audit_latest.rds` (full portfolio snapshot), generated `docs/audit_everything.html` (user-facing report), and per-study **`exhibit_toc/<folder>.json`** (Shiny Tables & figures ticks: build / verified / timing). The folder stem matches `studies/<folder>.yml`. Subset audits (`dois` / `collections`) no longer wipe other studies. The HTML is generated after each store write; do not hand-edit it.

Studies keep only a lightweight stub in `studies/`. Materials live in the linked study repository. Root `replication.yml` is the contract: canonical folders `code/`, `data/`, `outputs/`; yaml names any remapped path. See [guides/folder-replication.md](guides/folder-replication.md). Contributors run `replicateEverything::check_and_bake_study()` against the study; maintainers write the stub with `register_study()` and refresh with `refresh_registry()`.
