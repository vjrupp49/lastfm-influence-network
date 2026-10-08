# =============================================================================
# get_raw_data.R  --  Influence Network
# Fetches/refreshes Last.fm scrobble history for all 5 accounts and caches
# each as data/<username>_scrobbles.rds. Incremental: on re-run, only pulls
# plays newer than what's already cached. First run seeds from the existing
# "7 Day Burst" cache (same 5 accounts, same schema) instead of re-downloading
# each person's entire history from scratch.
#
# Schema per row: artist | track | album | uts (Unix seconds, UTC)
#
# Does NOT touch sibling project folders except to read (never write) their
# cached .rds files as a one-time seed.
# =============================================================================

suppressPackageStartupMessages({
  library(httr); library(jsonlite); library(dplyr); library(tibble); library(purrr)
})

# ---- Config ------------------------------------------------------------
USERNAMES <- strsplit(Sys.getenv("LASTFM_USERNAMES", "listener_a,listener_b,listener_c,listener_d,listener_e"), ",")[[1]]  # set LASTFM_USERNAMES to your own accounts
API_KEY   <- Sys.getenv("LASTFM_API_KEY")
USER_AGENT_STRING <- "R-influence-network/1.0 (personal analysis)"

DATA_DIR <- "data"
if (!dir.exists(DATA_DIR)) dir.create(DATA_DIR, recursive = TRUE)

SEED_DIR <- file.path("FORMER PROJECTS TO PULL FROM", "7 Day Burst", "raw_scrobbles")

FORCE_REFRESH <- FALSE   # set TRUE to ignore cache and re-pull everything for all users
PAGE_LIMIT    <- 200

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# ---- HTTP fetch with retry-with-backoff --------------------------------
fetch_page <- function(username, api_key, page, tries = 4) {
  url <- paste0(
    "http://ws.audioscrobbler.com/2.0/",
    "?method=user.getrecenttracks",
    "&user=",    utils::URLencode(username, reserved = TRUE),
    "&api_key=", api_key,
    "&format=json",
    "&limit=",   PAGE_LIMIT,
    "&page=",    page
  )
  for (attempt in seq_len(tries)) {
    resp <- try(httr::GET(url, httr::user_agent(USER_AGENT_STRING), httr::timeout(30)), silent = TRUE)
    if (!inherits(resp, "try-error") && httr::status_code(resp) == 200) {
      txt <- httr::content(resp, as = "text", encoding = "UTF-8")
      dat <- jsonlite::fromJSON(txt, flatten = TRUE)
      if (!is.null(dat$error)) stop("Last.fm error ", dat$error, ": ", dat$message)
      return(dat)
    }
    message("  [", username, "] page ", page, " attempt ", attempt, " failed; retrying...")
    Sys.sleep(2 * attempt)
  }
  stop("[", username, "] gave up on page ", page, " after ", tries, " attempts")
}

parse_tracks <- function(tracks) {
  if (is.null(tracks) || length(tracks) == 0 || nrow(tracks) == 0) return(NULL)
  if ("date.uts" %in% names(tracks)) {
    tracks <- tracks[!is.na(tracks$date.uts), , drop = FALSE]  # drop "now playing" row
  } else {
    return(NULL)
  }
  if (nrow(tracks) == 0) return(NULL)
  tibble::tibble(
    artist = tracks[["artist.#text"]] %||% NA_character_,
    track  = tracks[["name"]] %||% NA_character_,
    album  = if ("album.#text" %in% names(tracks)) tracks[["album.#text"]] else NA_character_,
    uts    = as.numeric(tracks[["date.uts"]])
  )
}

# ---- Incremental fetch for one user ------------------------------------
fetch_user_scrobbles <- function(username) {
  cache_file <- file.path(DATA_DIR, paste0(username, "_scrobbles.rds"))
  seed_file  <- file.path(SEED_DIR, paste0(username, "_scrobbles.rds"))

  existing <- NULL
  if (file.exists(cache_file) && !FORCE_REFRESH) {
    existing <- readRDS(cache_file)
    message("[", username, "] local cache found: ", nrow(existing), " rows")
  } else if (file.exists(seed_file) && !FORCE_REFRESH) {
    existing <- readRDS(seed_file)
    message("[", username, "] seeded from FORMER PROJECTS TO PULL FROM: ", nrow(existing), " rows")
  } else {
    message("[", username, "] no cache or seed found; full pull required")
  }

  max_known_uts <- if (!is.null(existing) && nrow(existing) > 0) max(existing$uts, na.rm = TRUE) else 0

  message("[", username, "] fetching new scrobbles (cached max uts: ", max_known_uts, ") ...")
  page <- 1L
  total_pages <- NA_integer_
  new_rows <- list()

  repeat {
    dat <- fetch_page(username, API_KEY, page)
    if (is.na(total_pages)) {
      total_pages <- suppressWarnings(as.integer(dat$recenttracks[["@attr"]][["totalPages"]]))
      if (is.na(total_pages)) total_pages <- page
    }
    df_page <- parse_tracks(dat$recenttracks$track)
    if (is.null(df_page) || nrow(df_page) == 0) break

    if (max_known_uts > 0 && any(df_page$uts <= max_known_uts, na.rm = TRUE)) {
      df_page <- df_page[df_page$uts > max_known_uts, , drop = FALSE]
      if (nrow(df_page) > 0) new_rows[[length(new_rows) + 1]] <- df_page
      break  # caught up to cache; older pages are already stored
    }
    new_rows[[length(new_rows) + 1]] <- df_page

    if (page >= total_pages) break
    page <- page + 1L
    Sys.sleep(0.25)  # be polite to the API
  }

  new_df <- if (length(new_rows) > 0) dplyr::bind_rows(new_rows) else
    tibble::tibble(artist = character(), track = character(), album = character(), uts = numeric())

  combined <- dplyr::bind_rows(existing, new_df) %>%
    dplyr::distinct(artist, track, uts, .keep_all = TRUE) %>%
    dplyr::filter(!is.na(uts), !is.na(artist)) %>%
    dplyr::arrange(uts)

  saveRDS(combined, cache_file)
  message("[", username, "] ", nrow(combined), " total scrobbles cached (", nrow(new_df), " new). Range: ",
          format(as.POSIXct(min(combined$uts), origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d"), " to ",
          format(as.POSIXct(max(combined$uts), origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d"))

  combined
}

# ---- Run for all 5 accounts --------------------------------------------
if (identical(API_KEY, "")) stop("Set LASTFM_API_KEY as an environment variable before running.")

message("== Fetching/refreshing scrobble caches for all 5 accounts ==")
all_scrobbles <- purrr::set_names(USERNAMES) %>% purrr::map(fetch_user_scrobbles)
message("== Done. Caches live in ", normalizePath(DATA_DIR), " ==")
