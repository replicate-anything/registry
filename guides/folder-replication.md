# Folder-backed studies in the registry

Contributor checklist: `vignette("folder-replication-checklist", package = "replicateEverything")`.

Order of work: `vignette("contributing-principles", package = "replicateEverything")`.

A remapped layout names any path that is not the default in `replication.yml` and uses that same checklist.

The registry holds only a stub in `studies/<folder>.yml`. Study repos keep root `replication.yml`, code, data, and baked `outputs/`. From a study folder:

```r
replicateEverything::run_replication("local", "tab_1")
```

Maintainer registration and catalog refresh: [registry-management.md](registry-management.md).
