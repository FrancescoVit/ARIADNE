# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

ARIADNE (shARed mInotAur Database exploratioN Environment) is a single-page R Shiny dashboard for exploring
European soil biodiversity data collected in the MINOTAUR project. It's plain base R + Shiny — no package
manager, build step, lockfile, or test suite.

## Running the app

Open the project in R/RStudio and run:

```r
shiny::runApp()
```

`app.R` just sources `global.R`, `ui.R`, `server.R` in that order and calls `shinyApp(ui, server)`.
`global.R` auto-installs any of its required packages (`shiny`, `shinydashboard`, `tidyverse`, `plotly`,
`rstatix`, `maps`, `shinythemes`) that aren't already present, so the first run may take a while.

**The app will not start without local data.** `global.R` reads CSVs from `data_source/` at the repo root
(a hardcoded relative path, `MINOTAUR_rawdata_source`). That folder is git-ignored (`/data_source/` in
`.gitignore`) — it is not part of this repo and must be obtained/placed locally before the app can run. There
is no synthetic/sample dataset checked in.

There is no linter, formatter, or automated test suite configured for this project.

## Deployment

Deployed to Posit Connect Cloud via `rsconnect`, from RStudio (the data in `data_source/` are local only, so
deploying from GitHub is not possible), at https://francescovit-ariadne.share.connect.posit.cloud/. The local
deployment record is `rsconnect/connect.posit.cloud/francescovit/ariadne.dcf` (content ID
`01a27e35-511a-6b07-6b9f-7552d6214004`). The `rsconnect/` folder is git-ignored; never commit account
tokens or credentials.

Until December 2026 the app was on shinyapps.io (https://rg7u3g-francesco0vitali.shinyapps.io/ariadne/). It was
migrated and finalized on 2026-12-16: the old URL permanently redirects to the new one. Never delete the
archived app on shinyapps.io, or the redirect stops working.

`.rscignore` (repo root) keeps non-app files out of the deploy bundle (`drafts/`, `.claude/`, `.RData`,
`next_release/`, this file); a local, git-ignored `data_source/.rscignore` excludes `data_source/backup/`.
rsconnect reads only plain names per folder, not paths. Check the bundle with
`rsconnect::listDeploymentFiles(".")` before deploying.

## Architecture

The app is three top-level files at the repo root, each sourced once by `app.R`:

- **`global.R`** — data layer. Loads raw CSVs (metadata + per-taxon observation tables) from
  `data_source/`, selects/curates a subset of columns from each, joins the four metadata tables
  (`study`, `soil`, `scope`, `agri`) into one `metadata_MINOTAUR_selected` data frame keyed by
  `id_sampling_point`, and builds lookup structures used throughout the UI/server: `sample_list` (sampling
  point IDs per biota group: `bact`/`fung`/`micro`/`meso`/`macro`), `common_vars` (named vector mapping
  human-readable labels to the metadata column they plot against), and factor-level vectors
  (`farming_systems`, `land_uses`, `country_codes`, `macro_taxon_codes`).
- **`ui.R`** — a `shinydashboard` with three tabs: **Home** (static landing page), **Overview** (sample
  selection filters + map/country summary plots), **Analysis** (per-taxon biodiversity index plots, tables,
  and correlation/tile plots).
- **`server.R`** — one large `server` function built around a single reactive filter,
  `sites_selected_reactive()`, which applies the Overview tab's filters (`input$type` land use,
  `input$manag` management, `input$state_select` countries, `input$biolevel_select` biota groups) to
  `metadata_MINOTAUR_selected` and returns the filtered sample set. Every downstream output (map, country
  bar chart, and every per-taxon biodiversity block) re-derives from this one reactive, so a change to the
  filtering logic in `sites_selected_reactive()` affects the entire app.

### The per-taxon repeated block

The Analysis tab's "Biodiversity and Ecological indices" panel repeats the same structure for five biota
groups — **Bacteria, Fungi, Microfauna, Mesofauna, Macrofauna** — each as its own collapsible box in `ui.R`
and its own matching block of `output$...` handlers in `server.R` (e.g. `plot_biodiv_index_bacteria`,
`table_bacteria_correl_or_kruskal`, `tile_plot_bacteria`, and the equivalent `_fungi`/`_meso`/`_micro`/`_macro`
outputs). These blocks are structurally parallel but not factored into a shared function/module — when fixing
a bug or changing behavior in one taxon's block, check whether the same fix is needed in the other four
(this is exactly the pattern the "fix biota level filtering" commit addressed).

### Releases

- **Past releases** are git tags (`v4.0`, `v4.1`, `v4.1.1`, `4.2`, `4.3`, `4.4`), each created on `main` when
  `development` was merged for a release. To look at an old version, check out its tag; there is no snapshot
  folder in the tree. Since 2026-11-18 small fixes go directly on `main`, without new releases.
- **`next_release/`** is an old local working area (still git-ignored); the raw data moved out of it to
  `data_source/` on 2026-12-14.

Current live version is tracked in the header comments of `app.R`/`global.R`/`server.R`/`ui.R` (update all
four together when bumping the version).
