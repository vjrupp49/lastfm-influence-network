# =============================================================================
# phase0_diagnostics.R  --  Influence Network
# One-off diagnostic pass (per build plan Phase 0). Validates the dataset can
# support the cascade-detection analysis before any scoring logic is built.
# Reads cache only (data/<username>_scrobbles.rds). Not part of the shipped
# 3-script pipeline (get_raw_data.R / influence_analysis.R / influence_shiny_app.R)
# -- this is throwaway exploratory output, printed to console.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tibble); library(purrr); library(lubridate)
})

USERNAMES <- strsplit(Sys.getenv("LASTFM_USERNAMES", "listener_a,listener_b,listener_c,listener_d,listener_e"), ",")[[1]]  # set LASTFM_USERNAMES to your own accounts
DATA_DIR  <- "data"

SHARED_ARTIST_MIN_PEOPLE <- 3   # "at least 3 of 5" bar from the build plan

norm_artist <- function(x) {
  x <- tolower(trimws(x))
  x <- gsub("[[:punct:]]", "", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

# ---- 1. Load + tag with normalized artist -------------------------------
raw <- purrr::map(USERNAMES, function(u) {
  d <- readRDS(file.path(DATA_DIR, paste0(u, "_scrobbles.rds")))
  d$person <- u
  d$artist_norm <- norm_artist(d$artist)
  d$datetime <- as.POSIXct(d$uts, origin = "1970-01-01", tz = "UTC")
  d
})
names(raw) <- USERNAMES

cat("=== 1. Cache status ===\n")
for (u in USERNAMES) {
  d <- raw[[u]]
  cat(sprintf("  %-16s %6d rows | %s -> %s | %d distinct artists\n",
              u, nrow(d), format(min(d$datetime), "%Y-%m-%d"),
              format(max(d$datetime), "%Y-%m-%d"), length(unique(d$artist_norm))))
}

# ---- 2. Overlap window ---------------------------------------------------
mins <- purrr::map_dbl(raw, ~ as.numeric(min(.x$uts)))
maxs <- purrr::map_dbl(raw, ~ as.numeric(max(.x$uts)))
overlap_start <- as.POSIXct(max(mins), origin = "1970-01-01", tz = "UTC")
overlap_end   <- as.POSIXct(min(maxs), origin = "1970-01-01", tz = "UTC")
overlap_days  <- as.numeric(difftime(overlap_end, overlap_start, units = "days"))
overlap_weeks <- overlap_days / 7

cat("\n=== 2. Overlap window (bounded by shortest history) ===\n")
cat(sprintf("  Start: %s (set by %s)\n", format(overlap_start, "%Y-%m-%d"),
            USERNAMES[which.max(mins)]))
cat(sprintf("  End:   %s (set by %s)\n", format(overlap_end, "%Y-%m-%d"),
            USERNAMES[which.min(maxs)]))
cat(sprintf("  Length: %.0f days (~%.1f weeks, ~%.1f months)\n",
            overlap_days, overlap_weeks, overlap_days / 30.44))

# ---- 3. Weekly scrobble density + gap flags ------------------------------
cat("\n=== 3. Weekly scrobble density within overlap window ===\n")
weekly <- purrr::map_dfr(USERNAMES, function(u) {
  d <- raw[[u]] %>% dplyr::filter(datetime >= overlap_start, datetime <= overlap_end)
  d %>%
    dplyr::mutate(week = lubridate::floor_date(datetime, "week")) %>%
    dplyr::count(week, name = "plays") %>%
    dplyr::mutate(person = u)
})

# build full week grid so silent (zero-scrobble) weeks show up, not just absent rows
all_weeks <- seq(lubridate::floor_date(overlap_start, "week"),
                  lubridate::floor_date(overlap_end, "week"), by = "week")
grid <- tidyr::expand_grid(week = all_weeks, person = USERNAMES) %>%
  dplyr::left_join(weekly, by = c("week", "person")) %>%
  dplyr::mutate(plays = tidyr::replace_na(plays, 0L))

density_summary <- grid %>%
  dplyr::group_by(person) %>%
  dplyr::summarise(
    total_weeks = dplyr::n(),
    zero_weeks = sum(plays == 0),
    low_weeks_under10 = sum(plays > 0 & plays < 10),
    median_weekly_plays = median(plays),
    .groups = "drop"
  )
print(as.data.frame(density_summary))

# flag runs of >=3 consecutive zero-scrobble weeks (real gaps, not just quiet days)
cat("\n  Consecutive zero-scrobble-week runs (>=3 weeks), by person:\n")
for (u in USERNAMES) {
  v <- grid %>% dplyr::filter(person == u) %>% dplyr::arrange(week) %>% dplyr::pull(plays)
  wk <- grid %>% dplyr::filter(person == u) %>% dplyr::arrange(week) %>% dplyr::pull(week)
  is_zero <- v == 0
  run_id <- cumsum(c(1, diff(is_zero) != 0))
  runs <- tibble::tibble(is_zero = is_zero, run_id = run_id, week = wk) %>%
    dplyr::filter(is_zero) %>%
    dplyr::group_by(run_id) %>%
    dplyr::summarise(start = min(week), length = dplyr::n(), .groups = "drop") %>%
    dplyr::filter(length >= 3)
  if (nrow(runs) == 0) {
    cat(sprintf("    %-16s none\n", u))
  } else {
    for (i in seq_len(nrow(runs))) {
      cat(sprintf("    %-16s %d-week gap starting %s\n", u, runs$length[i], format(runs$start[i], "%Y-%m-%d")))
    }
  }
}

# ---- 4. Shared-artist count within overlap window ------------------------
cat("\n=== 4. Shared-artist count (>= ", SHARED_ARTIST_MIN_PEOPLE, " of 5 people) ===\n", sep = "")
in_window <- purrr::map_dfr(USERNAMES, function(u) {
  raw[[u]] %>% dplyr::filter(datetime >= overlap_start, datetime <= overlap_end)
})

artist_people <- in_window %>%
  dplyr::distinct(artist_norm, person) %>%
  dplyr::count(artist_norm, name = "n_people")

for (k in 2:5) {
  cat(sprintf("  Artists heard by >= %d of 5 people: %d\n", k, sum(artist_people$n_people >= k)))
}

shared_bar_artists <- artist_people %>% dplyr::filter(n_people >= SHARED_ARTIST_MIN_PEOPLE)
cat(sprintf("\n  --> %d artists meet the current bar (>= %d of 5), within the %.0f-day overlap window.\n",
            nrow(shared_bar_artists), SHARED_ARTIST_MIN_PEOPLE, overlap_days))

# also show it WITHOUT windowing (full history each person has) for comparison,
# since the tight overlap window (driven by listener_e) may be crushing this count
full_artist_people <- purrr::map_dfr(USERNAMES, ~ raw[[.x]]) %>%
  dplyr::distinct(artist_norm, person) %>%
  dplyr::count(artist_norm, name = "n_people")
cat(sprintf("  (for comparison, using each person's FULL history, unwindowed: %d artists meet >= %d of 5)\n",
            sum(full_artist_people$n_people >= SHARED_ARTIST_MIN_PEOPLE), SHARED_ARTIST_MIN_PEOPLE))

cat("\n=== Done ===\n")
