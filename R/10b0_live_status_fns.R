# R/10b0_live_status_fns.R
# Shared reader for ESPN's public NFL injury feed (no key, no login). Used by
#   R/10b0_live_status.R  -- writes the live status file a rescore reads
#   R/10j_site_page.R     -- last-minute check when the public page is built
#
# Why a second source: nflverse's injury report carries the Friday
# designations and is not refreshed in time for game day. Teams name their
# inactive players 90 minutes before kickoff; ESPN's feed shows them as Out
# within minutes (seen on the 2026 W14 Thursday game, about 85 minutes
# before kickoff). The feed has no player id, so matching is by name and
# position, with team as the tie-break.

ESPN_INJURIES <- "https://site.api.espn.com/apis/site/v2/sports/football/nfl/injuries"
ESPN_TEAM     <- c(LAR = "LA", WSH = "WAS")   # ESPN code -> schedule code
ESPN_PLAYING  <- c("Active", "Questionable", "Probable", "Day-To-Day")
ESPN_MIN_ROWS <- 50L                          # fewer rows = a broken feed, ignore it

name_key <- function(x) {
  x <- tolower(iconv(x, to = "ASCII//TRANSLIT", sub = ""))
  x <- gsub("[^a-z ]", "", x)
  x <- gsub(" (jr|sr|ii|iii|iv|v)$", "", x)
  gsub(" +", " ", trimws(x))
}

# One row per listed player: name, p (position), espn_team, espn_status,
# espn_date. Errors on a failed fetch; callers decide what a failure means.
fetch_espn_status <- function() {
  or_na <- function(x) if (is.null(x)) NA_character_ else as.character(x)
  resp <- httr2::request(ESPN_INJURIES) |>
    httr2::req_user_agent("Mozilla/5.0") |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()
  teams <- httr2::resp_body_json(resp)$injuries
  rows <- lapply(teams, function(tm) {
    lapply(tm$injuries, function(x) {
      data.frame(name = or_na(x$athlete$displayName),
                 p = or_na(x$athlete$position$abbreviation),
                 espn_team = or_na(x$athlete$team$abbreviation),
                 espn_status = or_na(x$status),
                 espn_date = or_na(x$date),
                 stringsAsFactors = FALSE)
    })
  })
  out <- do.call(rbind, unlist(rows, recursive = FALSE))
  if (is.null(out) || nrow(out) < ESPN_MIN_ROWS) {
    stop("ESPN injury feed returned ", if (is.null(out)) 0L else nrow(out), " rows")
  }
  mapped <- unname(ESPN_TEAM[out$espn_team])
  out$espn_team <- ifelse(is.na(mapped), out$espn_team, mapped)
  out$key <- name_key(out$name)
  out <- out[!is.na(out$name) & !is.na(out$espn_status), ]
  out <- out[order(out$espn_date, decreasing = TRUE), ]
  out[!duplicated(out[c("key", "p", "espn_team")]), ]
}
