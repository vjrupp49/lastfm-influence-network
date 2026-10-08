# =============================================================================
# influence_analysis.R  --  Influence Network
# Reads cache only (data/<username>_scrobbles.rds). Does all scoring,
# classification, and statistical validation. Outputs scored .rds objects
# to results/ for influence_shiny_app.R to consume.
#
# Phases covered: 1 (prep/normalization), 2 (discovery extraction),
#                 3 (classification), 4 (statistical validation),
#                 5 (scoring/edge weights), 6 (supporting data for tabs 2-3).
#
# All tunable thresholds are named constants at the top -- change here, not
# buried in logic below. Phase 0 findings (see phase0_diagnostics.R) showed
# these defaults are workable as-is; revisit only if Phase 11 QA says so.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(lubridate); library(tibble)
})

set.seed(20260816)  # reproducible permutation tests

# ---- Named constants (tune here) -----------------------------------------
USERNAMES <- strsplit(Sys.getenv("LASTFM_USERNAMES", "listener_a,listener_b,listener_c,listener_d,listener_e"), ",")[[1]]  # set LASTFM_USERNAMES to your own accounts
DATA_DIR    <- "data"
RESULTS_DIR <- "results"
if (!dir.exists(RESULTS_DIR)) dir.create(RESULTS_DIR, recursive = TRUE)

SHARED_ARTIST_MIN_PEOPLE   <- 3     # Phase 0/2: artist must be heard by >= this many people
DISCOVERY_MIN_PLAYS_7D     <- 3     # Phase 2 rule 9: >= N plays within a single week counts
DISCOVERY_MIN_PLAYS_14D    <- 5     # Phase 2 rule 9: >= N plays across that week + prior week
QUIET_PERIOD_WEEKS         <- 8     # Phase 2 rule 10: lookback window for the re-engagement filter
MAX_SPREAD_WEEKS_CASCADE   <- 12    # Phase 3 rule 13: max first-to-last discovery gap to be eligible
CONVERGENT_WINDOW_DAYS     <- 7     # Phase 3 rule 14: within this = Convergent, not Cascade
PERMUTATION_ITERATIONS     <- 10000 # Phase 4 rule 17
FDR_ALPHA                  <- 0.05  # Phase 4 rule 18-19 (Benjamini-Hochberg)
RECENCY_DECAY_HALFLIFE_DAYS <- 14   # Phase 5 rule 22: pairwise weight halves every N days of gap
PATIENT_ZERO_MIN_REACH     <- 3     # Phase 5 rule 24: cascade must reach >= N people to count

# ---- Helpers ---------------------------------------------------------------
norm_artist <- function(x) {
  x <- tolower(trimws(x))
  x <- gsub("[[:punct:]]", "", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

message("== Phase 1: load, normalize, build unified substrate ==")

# ---- 1a. Load full (untruncated) per-person history ------------------------
raw_list <- purrr::map(USERNAMES, function(u) {
  readRDS(file.path(DATA_DIR, paste0(u, "_scrobbles.rds"))) %>%
    dplyr::mutate(person = u)
})
names(raw_list) <- USERNAMES

raw_all <- dplyr::bind_rows(raw_list) %>%
  dplyr::mutate(
    artist_norm = norm_artist(artist),
    datetime    = as.POSIXct(uts, origin = "1970-01-01", tz = "UTC")
  ) %>%
  dplyr::filter(!is.na(artist_norm), artist_norm != "")

# most-common raw casing per normalized artist, for display in the UI
artist_display <- raw_all %>%
  dplyr::count(artist_norm, artist, sort = TRUE) %>%
  dplyr::group_by(artist_norm) %>%
  dplyr::slice_max(n, n = 1, with_ties = FALSE) %>%
  dplyr::ungroup() %>%
  dplyr::select(artist_norm, artist_display = artist)

# ---- 1b. Overlap window (shortest history sets it) -------------------------
mins <- purrr::map_dbl(raw_list, ~ as.numeric(min(.x$uts)))
maxs <- purrr::map_dbl(raw_list, ~ as.numeric(max(.x$uts)))
overlap_start <- as.POSIXct(max(mins), origin = "1970-01-01", tz = "UTC")
overlap_end   <- as.POSIXct(min(maxs), origin = "1970-01-01", tz = "UTC")
window_start_week <- lubridate::floor_date(overlap_start, "week")
window_end_week   <- lubridate::floor_date(overlap_end, "week")

message(sprintf("  Overlap window: %s to %s (%.0f days)",
                 format(overlap_start, "%Y-%m-%d"), format(overlap_end, "%Y-%m-%d"),
                 as.numeric(difftime(overlap_end, overlap_start, units = "days"))))

# ---- 1c. Unified long-format substrate: person | artist | week | play_count
# Truncated to the overlap window -- this is the shared substrate for
# everything downstream that concerns "what happened during the comparable
# period." (Full, untruncated per-person history is kept separately in
# raw_all/full_weekly for the Phase 2 quiet-period lookback, since that check
# needs to see *before* the window to catch pre-existing fandom.)
substrate <- raw_all %>%
  dplyr::filter(datetime >= overlap_start, datetime <= overlap_end) %>%
  dplyr::mutate(week = lubridate::floor_date(datetime, "week")) %>%
  dplyr::count(person, artist_norm, week, name = "play_count")

# full-history weekly series (untruncated), used only for the quiet-period check
full_weekly <- raw_all %>%
  dplyr::mutate(week = lubridate::floor_date(datetime, "week")) %>%
  dplyr::count(person, artist_norm, week, name = "play_count")

# ---- 1d. Shared-artist bar: heard by >= SHARED_ARTIST_MIN_PEOPLE within window
artist_people_counts <- substrate %>%
  dplyr::distinct(artist_norm, person) %>%
  dplyr::count(artist_norm, name = "n_people")

shared_artists <- artist_people_counts %>%
  dplyr::filter(n_people >= SHARED_ARTIST_MIN_PEOPLE) %>%
  dplyr::pull(artist_norm)

message(sprintf("  %d artists meet the shared-artist bar (>= %d of %d people)",
                 length(shared_artists), SHARED_ARTIST_MIN_PEOPLE, length(USERNAMES)))

saveRDS(substrate, file.path(RESULTS_DIR, "substrate.rds"))

message("== Phase 2: discovery date extraction ==")

# Discovery rule (rule 9): a week "qualifies" for a person-artist if that week
# alone has >= DISCOVERY_MIN_PLAYS_7D plays, OR that week + the prior week
# combined have >= DISCOVERY_MIN_PLAYS_14D plays. This uses the calendar-week
# buckets from the substrate directly (a calendar week stands in for "any
# 7-day window" -- a defensible simplification given the shared substrate is
# already week-bucketed for everything downstream).
#
# Quiet-period rule (rule 10): the earliest qualifying week only counts as a
# genuine "discovery" if there's no discovery-threshold-level listening for
# that same person-artist in the QUIET_PERIOD_WEEKS prior. Critically, this
# lookback uses each person's FULL untruncated history, not just the window --
# because 4 of the 5 accounts have years of history before the overlap window
# even starts. Without this, a person who's been a fan since 2022 would look
# like a "fresh discoverer" the first week their listening happens to spike
# after the window opens in Dec 2025 -- a truncation artifact, not a real
# discovery. If the earliest in-window candidate fails this check, that
# person-artist has NO discovery event for the purposes of this analysis
# (their real discovery predates our observable window).

candidate_pairs <- tidyr::expand_grid(person = USERNAMES, artist_norm = shared_artists)

# weekly grid spanning (window_start - quiet period) through window_end, per
# person-artist candidate, zero-filled where no plays occurred
lookback_start_week <- window_start_week - lubridate::weeks(QUIET_PERIOD_WEEKS)
week_seq <- seq(lookback_start_week, window_end_week, by = "week")

grid <- tidyr::expand_grid(person = USERNAMES, artist_norm = shared_artists, week = week_seq) %>%
  dplyr::left_join(full_weekly, by = c("person", "artist_norm", "week")) %>%
  dplyr::mutate(play_count = tidyr::replace_na(play_count, 0L)) %>%
  dplyr::arrange(person, artist_norm, week) %>%
  dplyr::group_by(person, artist_norm) %>%
  dplyr::mutate(
    prior_week = dplyr::lag(play_count, default = 0L),
    two_week_total = play_count + prior_week,
    qualifies = (play_count >= DISCOVERY_MIN_PLAYS_7D) | (two_week_total >= DISCOVERY_MIN_PLAYS_14D)
  ) %>%
  dplyr::ungroup()

# earliest qualifying week WITHIN the window, per person-artist
candidates <- grid %>%
  dplyr::filter(week >= window_start_week, qualifies) %>%
  dplyr::group_by(person, artist_norm) %>%
  dplyr::slice_min(week, n = 1, with_ties = FALSE) %>%
  dplyr::ungroup() %>%
  dplyr::rename(candidate_week = week)

# quiet-period check: was there a qualifying week in the QUIET_PERIOD_WEEKS
# strictly before each candidate's week?
quiet_check <- purrr::pmap_lgl(
  list(candidates$person, candidates$artist_norm, candidates$candidate_week),
  function(p, a, w) {
    lookback_weeks <- seq(w - lubridate::weeks(QUIET_PERIOD_WEEKS), w - lubridate::weeks(1), by = "week")
    prior_rows <- grid %>%
      dplyr::filter(person == p, artist_norm == a, week %in% lookback_weeks)
    !any(prior_rows$qualifies)  # TRUE = passes (no prior threshold-level listening)
  }
)

discovery_events <- candidates %>%
  dplyr::mutate(passes_quiet_period = quiet_check) %>%
  dplyr::filter(passes_quiet_period) %>%
  dplyr::transmute(person, artist_norm, discovery_date = candidate_week)

n_candidates <- nrow(candidates)
n_discoveries <- nrow(discovery_events)
message(sprintf("  %d candidate discovery weeks found; %d passed the quiet-period/left-censoring check (%d dropped as likely pre-existing fandom)",
                 n_candidates, n_discoveries, n_candidates - n_discoveries))

saveRDS(discovery_events, file.path(RESULTS_DIR, "discovery_events.rds"))

message("== Phase 3: classification (Cascade / Convergent / Isolated) ==")

# Per shared artist, gather every person who has a genuine discovery event.
# (Not every one of the 298 shared artists will have discovery events for
# everyone -- most people only listened casually to most of them, no burst.)
artist_discoveries <- discovery_events %>%
  dplyr::group_by(artist_norm) %>%
  dplyr::summarise(
    n_discoverers = dplyr::n(),
    discoverers = list(person),
    dates = list(discovery_date),
    first_date = min(discovery_date),
    last_date = max(discovery_date),
    spread_days = as.numeric(difftime(max(discovery_date), min(discovery_date), units = "days")),
    .groups = "drop"
  )

# any shared artist with zero discovery events at all still belongs in the
# Isolated pool for reporting purposes (heard by several people, but no one
# had a clean burst-adoption moment for it)
no_discovery_artists <- tibble::tibble(
  artist_norm = setdiff(shared_artists, artist_discoveries$artist_norm)
)

artist_classification <- artist_discoveries %>%
  dplyr::mutate(
    spread_weeks = spread_days / 7,
    classification = dplyr::case_when(
      n_discoverers < 2                                    ~ "Isolated",
      spread_weeks > MAX_SPREAD_WEEKS_CASCADE               ~ "Isolated",
      spread_days <= CONVERGENT_WINDOW_DAYS                 ~ "Convergent",
      TRUE                                                  ~ "Cascade"
    )
  )

class_counts <- table(artist_classification$classification)
message("  Pre-validation classification counts: ",
        paste(sprintf("%s=%d", names(class_counts), class_counts), collapse = ", "),
        sprintf(", Isolated (no discovery event at all)=%d", nrow(no_discovery_artists)))

saveRDS(artist_classification, file.path(RESULTS_DIR, "artist_classification_prevalidation.rds"))

message("== Phase 4: statistical validation (permutation test + BH correction) ==")

# Reference: each person's overall "earliness" tendency across every shared
# artist with >= 2 discoverers (both Cascade- and Convergent-candidate
# artists feed this -- it's a general taste-leader signal, not specific to
# any one artist). rank_pct in [0,1], 0 = always first, 1 = always last.
multi_discoverer_events <- discovery_events %>%
  dplyr::semi_join(artist_discoveries %>% dplyr::filter(n_discoverers >= 2), by = "artist_norm")

global_rank <- multi_discoverer_events %>%
  dplyr::group_by(artist_norm) %>%
  dplyr::mutate(
    k = dplyr::n(),
    rank_pct = (rank(discovery_date, ties.method = "average") - 1) / pmax(k - 1, 1)
  ) %>%
  dplyr::ungroup() %>%
  dplyr::group_by(person) %>%
  dplyr::summarise(global_earliness = mean(rank_pct), n_artists = dplyr::n(), .groups = "drop")

# Permutation test, per candidate Cascade artist (Convergent artists aren't
# tested -- their whole classification IS "no meaningful order", so an
# ordering significance test doesn't apply to them):
#   observed statistic = # of pairs among this artist's discoverers where the
#     order they discovered THIS artist in agrees with their overall global
#     earliness ranking (i.e. does this cascade's order match each person's
#     demonstrated general tendency to lead or lag?)
#   null = shuffle which person got which discovery-offset for this artist
#     (holding each person's global earliness score fixed), recompute the
#     same statistic, PERMUTATION_ITERATIONS times.
#   p_value = fraction of null draws that match or beat the observed
#     agreement -- i.e. how often would a pattern this consistent with known
#     taste-leader tendencies arise from a random assignment of this
#     artist's specific offsets to these specific people?
concordant_pairs <- function(order_rank, ref_score) {
  n <- length(order_rank)
  if (n < 2) return(0L)
  cnt <- 0L
  for (i in 1:(n - 1)) for (j in (i + 1):n) {
    if (sign(order_rank[i] - order_rank[j]) == sign(ref_score[i] - ref_score[j])) cnt <- cnt + 1L
  }
  cnt
}

test_one_cascade <- function(people, dates, iterations = PERMUTATION_ITERATIONS) {
  ref <- global_rank$global_earliness[match(people, global_rank$person)]
  order_rank <- rank(dates, ties.method = "average")
  observed <- concordant_pairs(order_rank, ref)
  null_stats <- vapply(seq_len(iterations), function(i) {
    concordant_pairs(sample(order_rank), ref)
  }, numeric(1))
  p_value <- (sum(null_stats >= observed) + 1) / (iterations + 1)
  list(observed_concordance = observed, p_value = p_value)
}

cascade_candidates <- artist_classification %>% dplyr::filter(classification == "Cascade")
message(sprintf("  Running permutation tests on %d candidate Cascade artists (%d iterations each)...",
                 nrow(cascade_candidates), PERMUTATION_ITERATIONS))

perm_results <- purrr::pmap_dfr(
  list(cascade_candidates$artist_norm, cascade_candidates$discoverers, cascade_candidates$dates),
  function(a, people, dates) {
    r <- test_one_cascade(people, dates)
    tibble::tibble(artist_norm = a, observed_concordance = r$observed_concordance, p_value = r$p_value)
  }
)

perm_results <- perm_results %>%
  dplyr::mutate(p_adj = p.adjust(p_value, method = "BH"))

n_nominal <- sum(perm_results$p_value <= FDR_ALPHA)
n_bh <- sum(perm_results$p_adj <= FDR_ALPHA)
message(sprintf("  %d of %d survive at raw p<=%.2f; %d survive after BH correction",
                 n_nominal, nrow(perm_results), FDR_ALPHA, n_bh))
if (n_bh == 0) {
  message("  NOTE: with only 5 people, a single artist's permutation p-value is floored at 1/k!",
          " (k = discoverer count) -- BH-corrected significance is structurally near-unreachable",
          " at this N. p_value/p_adj are kept as transparency metrics, not a hard pass/fail gate;",
          " see `confidence` below for the score actually used to rank/display cascades.")
}

# Fold validation results back in. We do NOT use BH-corrected significance as
# a hard gate (see note above -- it's mathematically close to unreachable
# with only 5 people, and would empty the Cascade tab regardless of whether
# real signal exists). Instead every Cascade/Convergent artist gets a
# continuous 0-1 confidence score blending three things, so weak evidence
# reads as low confidence in the UI rather than being silently dropped:
#   - how the observed order compares to pure chance (from the permutation
#     test, still informative even though its floor prevents "significance")
#   - how many people it actually reached (more = more confidence)
#   - how tight the discovery spread is relative to the max allowed window
#     (tighter clustering = more plausible as direct influence, vs. two
#     people just happening to land within 12 weeks of each other)
artist_classification <- artist_classification %>%
  dplyr::left_join(perm_results, by = "artist_norm") %>%
  dplyr::mutate(
    confidence = dplyr::case_when(
      classification == "Cascade" ~ pmax(0, pmin(1,
        0.5 * (1 - p_value) +
        0.3 * (n_discoverers / length(USERNAMES)) +
        0.2 * (1 - pmin(spread_weeks / MAX_SPREAD_WEEKS_CASCADE, 1))
      )),
      classification == "Convergent" ~ pmax(0, pmin(1,
        0.6 * (n_discoverers / length(USERNAMES)) +
        0.4 * (1 - pmin(spread_days / CONVERGENT_WINDOW_DAYS, 1))
      )),
      TRUE ~ NA_real_
    )
  )

validated_cascades <- artist_classification %>%
  dplyr::filter(classification %in% c("Cascade", "Convergent")) %>%
  dplyr::left_join(artist_display, by = "artist_norm") %>%
  dplyr::select(artist_norm, artist_display, classification, n_discoverers, discoverers, dates,
                first_date, last_date, spread_days, spread_weeks, p_value, p_adj, confidence)

final_counts <- table(artist_classification$classification)
message("  Final classification counts: ",
        paste(sprintf("%s=%d", names(final_counts), final_counts), collapse = ", "))

saveRDS(artist_classification, file.path(RESULTS_DIR, "artist_classification.rds"))
saveRDS(validated_cascades, file.path(RESULTS_DIR, "validated_cascades.rds"))

message("== Phase 5: scoring & edge weight computation ==")

# Only Cascade-classified artists carry directed information (Convergent =
# no meaningful order by definition, so they don't contribute edges -- they
# still show up in the Leaderboard counts).
cascades_only <- artist_classification %>%
  dplyr::filter(classification == "Cascade") %>%
  dplyr::left_join(artist_display, by = "artist_norm")

# Rule 21: every pairwise directed relationship within a cascade, not just
# adjacent-in-chain (e.g. a 3-person chain A->B->C also yields A->C).
pairwise_edges <- purrr::pmap_dfr(
  list(cascades_only$artist_norm, cascades_only$discoverers, cascades_only$dates, cascades_only$confidence),
  function(a, people, dates, conf) {
    k <- length(people)
    if (k < 2) return(NULL)
    combos <- utils::combn(k, 2)
    purrr::map_dfr(seq_len(ncol(combos)), function(ci) {
      i <- combos[1, ci]; j <- combos[2, ci]
      if (dates[i] == dates[j]) return(NULL)  # exact tie, no direction to assign
      earlier <- if (dates[i] < dates[j]) i else j
      later   <- if (dates[i] < dates[j]) j else i
      gap_days <- as.numeric(difftime(dates[later], dates[earlier], units = "days"))
      tibble::tibble(
        artist_norm = a, from = people[earlier], to = people[later],
        gap_days = gap_days, cascade_confidence = conf
      )
    })
  }
)

# Rule 22: recency-decay weight -- closer discovery dates = stronger weight.
# Exponential half-life decay, scaled by that cascade's own confidence score.
pairwise_edges <- pairwise_edges %>%
  dplyr::mutate(
    pair_weight = cascade_confidence * 0.5 ^ (gap_days / RECENCY_DECAY_HALFLIFE_DAYS)
  )

message(sprintf("  %d pairwise directed relationships generated from %d validated cascades",
                 nrow(pairwise_edges), nrow(cascades_only)))

# Rule 23: aggregate into a 5x5 directed matrix, normalized 0-1.
edge_agg <- pairwise_edges %>%
  dplyr::group_by(from, to) %>%
  dplyr::summarise(
    raw_weight = sum(pair_weight),
    avg_confidence = mean(cascade_confidence),
    n_contributing_artists = dplyr::n(),
    contributing_artists = list(artist_norm),
    .groups = "drop"
  )

max_weight <- max(edge_agg$raw_weight, 1e-9)
graph_edges <- tidyr::expand_grid(from = USERNAMES, to = USERNAMES) %>%
  dplyr::filter(from != to) %>%
  dplyr::left_join(edge_agg, by = c("from", "to")) %>%
  dplyr::mutate(
    raw_weight = tidyr::replace_na(raw_weight, 0),
    n_contributing_artists = tidyr::replace_na(n_contributing_artists, 0L),
    avg_confidence = tidyr::replace_na(avg_confidence, 0),
    weight = raw_weight / max_weight
  )

# Rule 24: node-level stats.
outbound <- graph_edges %>% dplyr::group_by(person = from) %>%
  dplyr::summarise(outbound_sum = sum(weight), .groups = "drop")
inbound <- graph_edges %>% dplyr::group_by(person = to) %>%
  dplyr::summarise(inbound_sum = sum(weight), .groups = "drop")

# Patient Zero: earliest discoverer in a cascade that reached >= PATIENT_ZERO_MIN_REACH people.
wide_cascades <- cascades_only %>% dplyr::filter(n_discoverers >= PATIENT_ZERO_MIN_REACH)
patient_zero_counts <- purrr::map2_chr(wide_cascades$discoverers, wide_cascades$dates, function(people, dates) {
  people[which.min(dates)]
}) %>%
  table() %>%
  as.data.frame(stringsAsFactors = FALSE) %>%
  dplyr::rename(person = 1, patient_zero_count = Freq)

graph_nodes <- tibble::tibble(person = USERNAMES) %>%
  dplyr::left_join(outbound, by = "person") %>%
  dplyr::left_join(inbound, by = "person") %>%
  dplyr::left_join(patient_zero_counts, by = "person") %>%
  dplyr::mutate(
    outbound_sum = tidyr::replace_na(outbound_sum, 0),
    inbound_sum = tidyr::replace_na(inbound_sum, 0),
    patient_zero_count = tidyr::replace_na(patient_zero_count, 0L)
  )

message("  Node scores (outbound=taste-leader, inbound=most-influenced, patient_zero=originated wide cascades):")
print(as.data.frame(graph_nodes))

saveRDS(graph_edges, file.path(RESULTS_DIR, "graph_edges.rds"))
saveRDS(graph_nodes, file.path(RESULTS_DIR, "graph_nodes.rds"))
saveRDS(pairwise_edges, file.path(RESULTS_DIR, "pairwise_edges.rds"))  # kept for Tab-1 edge-click drilldown

message("== Phase 6: supporting data for Tabs 2 & 3 ==")

# Rule 26: chain-visual data per cascade -- ordered person + discovery date + lag from previous.
chain_visuals <- purrr::pmap(
  list(cascades_only$artist_norm, cascades_only$artist_display, cascades_only$discoverers,
       cascades_only$dates, cascades_only$confidence, cascades_only$n_discoverers, cascades_only$spread_days),
  function(a, disp, people, dates, conf, n, spread) {
    o <- order(dates)
    ordered_people <- people[o]
    ordered_dates <- dates[o]
    # NOTE: diff() on POSIXct returns a difftime with auto-selected units
    # (secs/mins/hours/days depending on magnitude) -- must force "days"
    # explicitly, or small gaps silently come back in seconds.
    lag_days <- c(0, as.numeric(diff(ordered_dates), units = "days"))
    tibble::tibble(
      artist_norm = a, artist_display = disp, confidence = conf,
      n_discoverers = n, spread_days = spread,
      step = seq_along(ordered_people), person = ordered_people,
      discovery_date = ordered_dates, lag_from_previous_days = lag_days
    )
  }
) %>% dplyr::bind_rows()

# Rule 27: full-group relay flag. No 5/5 cascades exist in this run's data
# (max reach observed is below the full group) -- per project decision, the
# "hero" cascades are whichever reach the MOST people, honestly labeled with
# their actual reach count rather than implying a full relay that didn't happen.
widest_reach_n <- if (nrow(cascades_only) > 0) max(cascades_only$n_discoverers) else 0L
full_relay_artists <- cascades_only %>% dplyr::filter(n_discoverers == widest_reach_n) %>%
  dplyr::pull(artist_norm)
chain_visuals <- chain_visuals %>%
  dplyr::mutate(is_full_relay = artist_norm %in% full_relay_artists)

message(sprintf("  %d widest-reach cascades (%d of %d people -- true 5/5 relay not present in this data)",
                 length(full_relay_artists), widest_reach_n, length(USERNAMES)))

# Rule 28: leaderboard summary stats. NOTE: "per-pair taste-convergence
# overlap" from the plan is deliberately left out here pending a scope
# decision -- flagging for confirmation before Phase 9 builds the Leaderboard UI.
leaderboard_summary <- list(
  total_shared_artists = length(shared_artists),
  n_cascade = sum(artist_classification$classification == "Cascade"),
  n_convergent = sum(artist_classification$classification == "Convergent"),
  n_isolated = sum(artist_classification$classification == "Isolated"),
  avg_spread_days_cascade = mean(cascades_only$spread_days),
  fastest_full_relay_days = if (length(full_relay_artists) > 0)
    min(cascades_only$spread_days[cascades_only$artist_norm %in% full_relay_artists]) else NA_real_,
  overlap_window_days = as.numeric(difftime(overlap_end, overlap_start, units = "days"))
)

message("  Leaderboard summary:")
str(leaderboard_summary)

saveRDS(chain_visuals, file.path(RESULTS_DIR, "chain_visuals.rds"))
saveRDS(full_relay_artists, file.path(RESULTS_DIR, "full_relay_artists.rds"))
saveRDS(leaderboard_summary, file.path(RESULTS_DIR, "leaderboard_summary.rds"))

message("== influence_analysis.R complete. Scored objects saved to results/ ==")
