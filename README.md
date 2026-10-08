# Wake

A directed influence-network read on a group of friends' Last.fm listening histories — did one person's listening pattern precede, and plausibly influence, another's?

Visual language matches [Soundings](https://github.com/vjrupp49/lastfm-soundings), the companion taste-space project: same dark palette and type system, kept as a separate app since this is a different analysis with its own data and story.

**[Open the live app →](https://vincentrupp1.shinyapps.io/wake/)**

## What it does

For each pair of listeners, "discovery" is defined as the first week someone's plays of an artist cross a burst threshold, after filtering out anything that looks like re-engagement rather than a fresh find. Artists a meaningful share of the group ends up sharing get classified as:

- **Cascade** — discoveries staggered over time in a consistent order (evidence of one person leading, others following)
- **Convergent** — everyone found it independently, within about a week of each other
- **Isolated** — no clear order or clustering

Every candidate cascade is checked against a permutation null (10,000 shuffles of who-discovered-what-when) with Benjamini-Hochberg FDR correction across all tests, so only artists whose ordering beats chance get called a cascade in the app. Validated cascades are turned into directed, recency-weighted edges between people, aggregated into a per-person influence graph — who tends to lead, who tends to follow, and who's usually the first to find something that spreads.

The app itself has four tabs:

| tab | shows |
|---|---|
| **Network** | the directed influence graph — centerpiece, click a node or edge to drill in |
| **Cascades** | every validated cascade and convergent artist, browsable, with a chain visual of who found it when |
| **Leaderboard** | Patient Zero / Most Influenced rankings and group-wide summary stats |
| **Explorer** | searchable table of every shared artist/album/song that cleared the shared-listening bar |

Copy throughout is deliberately hedged ("looks like," "possible influence," confidence shown, "not proof anyone influenced anyone") — this is pattern-matching on a small group's listening habits, not a causal claim. The live demo currently reflects 3 of the 5 accounts the pipeline supports (data-availability dependent); it recomputes fine for any subset via the `USERNAMES` vector.

## Pipeline

Three scripts, run in order:

1. **`get_raw_data.R`** — fetches/refreshes Last.fm scrobble history for all 5 accounts via the API, caches each as `data/<username>_scrobbles.rds`. Incremental: only pulls plays newer than what's cached.
2. **`influence_analysis.R`** — reads the cache only. Normalizes artist names, extracts discovery dates, classifies Cascade/Convergent/Isolated, runs the permutation test + FDR correction, computes edge weights and node stats, and writes everything the app needs to `results/`.
3. **`influence_shiny_app.R`** — reads the scored `results/` objects and renders the 4-tab app. Run with `shiny::runApp("influence_shiny_app.R")`.

All tunable thresholds (discovery burst size, spread window, permutation iterations, FDR alpha, recency-decay half-life, etc.) are named constants at the top of `influence_analysis.R`.

`phase0_diagnostics.R` is a throwaway diagnostic pass — checks the overlap window across accounts and flags any listening gaps that could fake a discovery signal — not part of the shipped pipeline.

`influence_network_build_plan.md` is the original phased build plan this was implemented against, kept here as a record of the methodology decisions (why these thresholds, what got revisited after the Phase 0 diagnostic, etc.).

## Running it yourself

```r
install.packages(c("httr","jsonlite","dplyr","tidyr","purrr","lubridate","tibble",
                   "shiny","plotly","htmltools"))

# Set LASTFM_API_KEY in your environment first
Rscript get_raw_data.R          # fetches/caches scrobbles for the accounts you set
Rscript influence_analysis.R    # scoring, classification, statistical validation
Rscript -e "shiny::runApp('influence_shiny_app.R')"
```

Set the `LASTFM_USERNAMES` environment variable (comma-separated Last.fm accounts) and `LASTFM_API_KEY` before running. The scripts default to placeholder names so nothing personal ships with the repo.

## Data and privacy

The live demo is anonymized: people appear as **Listener A–C**. Real usernames, raw scrobble histories and the scored `results/` files are not in this repo (`data/` and `results/` are git-ignored). Everything is computed from friends' own Last.fm histories, shared with their knowledge, pulled through the public Last.fm API.

## Stack

R · Last.fm API · dplyr/tidyr · permutation testing + Benjamini-Hochberg FDR · Shiny · plotly

Built by Vincent Rupp.
