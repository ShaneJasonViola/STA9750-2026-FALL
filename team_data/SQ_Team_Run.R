# =============================================================================
# STA 9750 | Group 5 "Beat the Odds" | Team price acquisition for SQ1, SQ3, SQ4
# Author: Shane Jason Viola
#
# Run through START_HERE.R from the project folder (SQ_Team_Project.Rproj).
# To run only the offline sample:  options(sq3.pilot.only = TRUE)
#
# What this script does, in order:
#   Stage A  SQ4  one-minute price for the OTHER contract of every verified
#                 event, chosen with the same 60-120 minute rule as SQ1.
#   Stage B  SQ3  hourly price history for BOTH contracts of every event.
#   Stage C       merge everything into team_analysis.csv (one row per
#                 contract) and check that the SQ1 rows are unchanged.
#   Stage D       optional audit: request the original SQ1 one-minute windows
#                 again and compare them with the saved December 10 prices.
#
# What it never does: it does not edit the six frozen SQ1 files in data/sq1,
# the Quarto report or anything in Git. Every Kalshi response is saved before
# it is used, so an interrupted run continues from the saved requests.
#
# Kalshi API reference: https://docs.kalshi.com/
#   Candlesticks: period_interval is 1, 60 or 1440 minutes; at most 5,000
#   periods per request. Settled markets move from the live tier to the
#   historical tier over time, so each request tries both routes.
# =============================================================================

local({

# ---- 0. Settings -------------------------------------------------------------

kalshi_api    <- "https://external-api.kalshi.com/trade-api/v2"
user_agent    <- "STA9750-SQ1-research/1.0"
request_pause <- 0.10   # seconds between requests

snapshot_dir  <- file.path("data", "sq1", "full_analysis", "2026-12-10")
inventory_csv <- file.path("data", "sq1", "inventory", "complete_market_inventory.csv")
inputs_dir    <- "inputs"
sq3_dir       <- file.path("data", "sq3")
team_dir      <- file.path(sq3_dir, "team")

# Sizes of the frozen December 10 snapshot. A different count means the wrong
# files are in data/sq1, so the script stops instead of mixing samples.
verified_events <- 11235L
scored_events   <- 10424L

# SQ3 "during" proxy: hours after the ESPN reference start that still count.
during_caps <- c(NBA = 4, NFL = 5, UFC = 1, Tennis = 6)

# A status line counts as finished only if it starts with a time stamp
# followed by COMPLETE. A line that says a run stopped can never match.
complete_pattern <- "^[0-9-]+ [0-9:]+ COMPLETE:"

pilot_only      <- isTRUE(getOption("sq3.pilot.only", FALSE))
run_replication <- isTRUE(getOption("team.replicate", TRUE))

# ---- 1. Small helpers --------------------------------------------------------

# Read every column as text so identifiers and prices are compared exactly.
read_chars <- function(f) {
  read.csv(f, colClasses = "character", na.strings = c("", "NA"),
           fileEncoding = "UTF-8", check.names = FALSE)
}

# ISO-8601 UTC text -> seconds since 1970, and back again.
utc <- function(x) {
  as.numeric(as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"))
}
stamp <- function(x) {
  format(as.POSIXct(x, origin = "1970-01-01", tz = "UTC"),
         "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}
num <- function(x) sprintf("%.0f", x)

# Write a CSV through a temporary file so a crash never leaves half a file.
write_out <- function(d, folder, name) {
  path <- file.path(folder, name)
  tmp <- tempfile(tmpdir = folder)
  on.exit(unlink(tmp))
  write.csv(d, tmp, na = "", row.names = FALSE, fileEncoding = "UTF-8")
  if (file.exists(path) && !file.remove(path)) stop("Close the CSV first: ", path)
  if (!file.rename(tmp, path)) stop("Could not save ", path)
}

# Print progress, keep the latest line in a status file and append to run.log.
status_file <- if (pilot_only) "PILOT_STATUS.txt" else "STATUS.txt"
status <- function(msg) {
  line <- paste(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), msg)
  cat(line, "\n")
  writeLines(line, file.path(team_dir, status_file))
  cat(line, "\n", file = file.path(team_dir, "run.log"), append = TRUE)
  flush.console()
}

# TRUE once Stages A-C have finished and their main files exist.
main_done <- function() {
  state <- file.path(team_dir, "STATUS.txt")
  file.exists(state) &&
    any(grepl(complete_pattern, readLines(state, warn = FALSE))) &&
    all(file.exists(file.path(team_dir, "full",
        c("team_analysis.csv", "SQ1_scored.csv", "SQ4_summary.csv",
          "coverage.csv", "SQ4_paired.csv")))) &&
    file.exists(file.path(sq3_dir, "overnight", "full", "hourly", "SQ3_summary.csv"))
}

# TRUE once Stage D has compared every window without a request error.
replication_done <- function() {
  path <- file.path(team_dir, "full", "replication_summary.csv")
  file.exists(path) && sum(read.csv(path)$request_errors) == 0
}

# ---- 2. Kalshi candlesticks --------------------------------------------------

# Turn one saved or downloaded response into a list of candles.
parse_candles <- function(txt, ticker) {
  body <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
  if (!identical(body$ticker, ticker) || !("candlesticks" %in% names(body))) {
    stop("Invalid response")
  }
  if (is.null(body$candlesticks)) return(list())
  if (!is.list(body$candlesticks)) stop("Invalid response")
  body$candlesticks
}

# Closing trade price of one candle as a probability. NA means no trade.
close_price <- function(candle) {
  q <- candle[["price"]]
  if (length(q[["close_dollars"]])) return(as.numeric(q[["close_dollars"]]))
  raw <- q[["close"]]
  if (!length(raw)) NA_real_ else if (is.numeric(raw)) raw / 100 else as.numeric(raw)
}

# Save response text next to its final name, then rename it into place.
save_text <- function(txt, path) {
  tmp <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  writeLines(txt, tmp, useBytes = TRUE)
  if (!file.rename(tmp, path)) stop("Could not save checkpoint ", basename(path))
  invisible(path)
}

# Candles for one contract between l and h (seconds), `minutes` per candle.
#
# A saved response is always reused. Otherwise the tier recorded on December 10
# is tried first and the other tier second, because markets move from the live
# tier to the historical tier as they age. An empty answer from the first tier
# is double-checked against the second, so a market that moved tiers cannot be
# mistaken for a market without trades. `fixture_dir` is set only for the
# offline sample, which must never reach the network.
fetch_candles <- function(ticker, series, tier, l, h, minutes, cache,
                          fixture_dir = NULL) {
  key <- paste0(ticker, "_", num(l), "_", num(h), ".json")
  path <- file.path(cache, key)
  saved <- c(if (!is.null(fixture_dir)) file.path(fixture_dir, key), path)
  for (f in saved) {
    if (file.exists(f)) return(parse_candles(readLines(f, warn = FALSE), ticker))
  }
  if (!is.null(fixture_dir)) stop("Missing pilot cache: ", key)

  routes <- c(paste0("/series/", series), "/historical")
  if (identical(tier, "archive")) routes <- rev(routes)
  empty_answer <- NULL
  refused <- character()

  for (route in routes) {
    url <- paste0(kalshi_api, route, "/markets/", ticker, "/candlesticks")
    Sys.sleep(request_pause)
    res <- httr2::request(url) |>
      httr2::req_user_agent(user_agent) |>
      httr2::req_url_query(start_ts = num(l), end_ts = num(h),
                           period_interval = minutes) |>
      httr2::req_timeout(45) |>
      httr2::req_retry(max_tries = 5, retry_on_failure = TRUE) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform()
    code <- httr2::resp_status(res)

    # Rate limits and server errors are worth another pass later.
    if (code == 429L || code >= 500L) stop("HTTP ", code, " from Kalshi after retries")
    # Any other refusal usually means the market lives in the other tier.
    if (code >= 400L) {
      refused <- c(refused, as.character(code))
      next
    }

    txt <- httr2::resp_body_string(res)
    candles <- parse_candles(txt, ticker)
    is_last_route <- identical(route, routes[length(routes)])
    if (!length(candles) && is.null(empty_answer) && !is_last_route) {
      empty_answer <- txt
      next
    }
    save_text(txt, path)
    return(candles)
  }

  if (!is.null(empty_answer)) {
    save_text(empty_answer, path)
    return(list())
  }
  stop("Both Kalshi routes refused ", ticker, " (HTTP ",
       paste(refused, collapse = ", "), ")")
}

# The SQ1 price rule applied to one-minute candles: the last valid trade close
# ending 60 to 120 minutes before the reference start, both ends included.
pick_minute <- function(candles, start, outcome) {
  l <- start - 7200
  h <- start - 3600
  ends <- vapply(candles, function(x) as.numeric(x[["end_period_ts"]]), numeric(1))
  price <- vapply(candles, close_price, numeric(1))
  in_window <- is.finite(ends) & ends >= l & ends <= h
  good <- which(in_window & is.finite(price) & price >= 0 & price <= 1)
  counts <- list(candles_in_window = sum(in_window), valid_closes = length(good),
                 candle_source = "Kalshi 1-minute")
  if (!length(good)) {
    reason <- if (any(in_window)) "no valid trade close" else "no candle in window"
    return(c(counts, list(reason = reason)))
  }
  last <- max(ends[good])
  prob <- unique(price[good[ends[good] == last]])
  if (length(prob) != 1) {
    return(c(counts, list(reason = "conflicting closes at chosen time")))
  }
  c(counts, list(reason = "scored", candle_utc = stamp(last),
                 minutes_before = (start - last) / 60, probability = prob,
                 brier = (prob - as.numeric(outcome))^2))
}

# One-minute price for one contract. With skip_closed, a market that was not
# open at any point in the window is recorded without spending a request.
minute_price <- function(ticker, series, tier, open, close, start, outcome,
                         cache, fixture_dir = NULL, skip_closed = TRUE) {
  l <- start - 7200
  h <- start - 3600
  if (skip_closed && (utc(open) > h || utc(close) < l)) {
    return(list(reason = "market outside window", candles_in_window = 0,
                valid_closes = 0))
  }
  candles <- fetch_candles(ticker, series, tier, l, h, 1, cache, fixture_dir)
  pick_minute(candles, start, outcome)
}

# Call get_one(i) for i = 1..n. Failed requests are retried in a second and a
# third pass. Repeated failures pause the job, and 20 in a row stop it so that
# a dead connection cannot burn through the whole list.
request_loop <- function(n, get_one, label, full, tickers, error_path) {
  picks <- vector("list", n)
  errors <- rep("", n)
  todo <- seq_len(n)
  streak <- 0L
  for (pass in 1:3) {
    if (!length(todo)) break
    if (pass > 1 && full) Sys.sleep(if (pass == 2) 30 else 90)
    begin <- proc.time()[3]
    for (k in seq_along(todo)) {
      i <- todo[k]
      ans <- tryCatch(get_one(i), error = function(e) conditionMessage(e))
      if (is.character(ans)) {
        if (!full) stop(ans)
        errors[i] <- ans
        streak <- streak + 1L
        picks[[i]] <- list(reason = "request error")
        if (streak <= 3) message(tickers[i], ": ", ans)
        if (streak %in% c(5, 10, 15)) {
          status("Several request errors. Pausing for two minutes.")
          Sys.sleep(120)
        }
        if (streak >= 20) {
          write.csv(data.frame(ticker = tickers[errors != ""],
                               error = errors[errors != ""]),
                    error_path, row.names = FALSE)
          stop("20 consecutive request errors. Check the network and ",
               basename(error_path), ". Saved requests will be reused.")
        }
      } else {
        errors[i] <- ""
        streak <- 0L
        picks[[i]] <- ans
      }
      if (k %% 50 == 0 || k == length(todo) || k == 5) {
        status(sprintf(
          "%s pass %d: %d/%d | %.1f min left in this pass | unresolved: %d",
          label, pass, k, length(todo),
          (proc.time()[3] - begin) * (length(todo) - k) / k / 60,
          sum(errors != "")))
      }
    }
    todo <- which(nzchar(errors))
  }
  list(picks = picks, errors = errors)
}

# Pull one named field out of every result of request_loop(), as text.
pick_field <- function(picks, field) {
  vapply(picks, function(x) {
    if (is.null(x[[field]])) NA_character_ else as.character(x[[field]])
  }, character(1))
}

# Before the long download: ask Kalshi again for a few prices that are already
# saved and compare. A failure here stops the job in the first minute, while
# someone is still watching, instead of hours later.
live_check <- function() {
  tmp <- file.path(tempdir(), paste0("kalshi_live_check_", Sys.getpid()))
  dir.create(tmp, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  audit <- read_chars(file.path(snapshot_dir, "complete_price_audit.csv"))
  scored <- audit[audit$reason == "scored", ]
  pilot <- readLines(file.path(inputs_dir, "sample.txt"), warn = FALSE)
  newest <- scored$event_ticker[which.max(utc(scored$start_utc))]
  rows <- scored[scored$event_ticker %in% c(pilot, newest), ]
  stopifnot(nrow(rows) >= 1)

  matches <- logical(nrow(rows))
  for (r in seq_len(nrow(rows))) {
    start <- utc(rows$start_utc[r])
    # "recent" sends the request to the live tier first and the historical
    # tier second, so both routes and the fallback are exercised.
    got <- tryCatch(
      pick_minute(fetch_candles(rows$ticker[r], rows$series[r], "recent",
                                start - 7200, start - 3600, 1, tmp),
                  start, rows$outcome[r]),
      error = function(e) {
        stop("LIVE CHECK FAILED for ", rows$ticker[r], ": ", conditionMessage(e),
             call. = FALSE)
      })
    matches[r] <- identical(got$reason, "scored") &&
      abs(got$probability - as.numeric(rows$probability[r])) < 1e-9 &&
      identical(got$candle_utc, rows$candle_utc[r])
    if (!matches[r]) {
      message("Live check: ", rows$ticker[r], " was saved as ",
              rows$probability[r], " at ", rows$candle_utc[r],
              "; Kalshi now returns ", pick_field(list(got), "probability"),
              " at ", pick_field(list(got), "candle_utc"), ".")
    }
  }
  if (!any(matches)) {
    stop("LIVE CHECK FAILED: none of the ", nrow(rows), " saved prices could be ",
         "reproduced. Kalshi may have changed its data. Nothing was downloaded.",
         call. = FALSE)
  }

  # One hourly request for a pilot contract checks the 60-minute interval.
  m <- read_chars(inventory_csv)
  b <- read_chars(file.path(inputs_dir, "market_times.csv"))
  hourly <- m[m$Event_Ticker %in% pilot, ][1, ]
  bound <- b[match(hourly$Market_Ticker, b$ticker), ]
  candles <- tryCatch(
    fetch_candles(hourly$Market_Ticker, hourly$Series, "recent",
                  floor(utc(bound$open)), floor(utc(bound$close)), 60, tmp),
    error = function(e) {
      stop("LIVE CHECK FAILED for hourly prices of ", hourly$Market_Ticker, ": ",
           conditionMessage(e), call. = FALSE)
    })
  if (!length(candles)) {
    stop("LIVE CHECK FAILED: Kalshi returned no hourly candles for ",
         hourly$Market_Ticker, ".", call. = FALSE)
  }
  status(sprintf(
    "Live Kalshi check passed: %d of %d saved SQ1 prices reproduced; hourly route returned %d candles.",
    sum(matches), nrow(rows), length(candles)))
}

# ---- 3. Stage A: one-minute price for the other contract (SQ4) ---------------

# Returns one row per contract (two per event). The first half is the frozen
# SQ1 audit, untouched. The second half is the opposing contract with its own
# observed price. A missing price stays missing: it is never filled with 1 - p.
team_minutes <- function(full) {
  cache <- file.path(sq3_dir, "sq4_minute_cache")
  dest <- file.path(team_dir, if (full) "full" else "pilot")
  for (path in c(cache, dest)) dir.create(path, recursive = TRUE, showWarnings = FALSE)

  original <- read_chars(file.path(snapshot_dir, "complete_scored_events.csv"))
  audit <- read_chars(file.path(snapshot_dir, "complete_price_audit.csv"))
  m <- read_chars(inventory_csv)
  b <- read_chars(file.path(inputs_dir, "market_times.csv"))
  stopifnot(nrow(audit) == verified_events, nrow(original) == scored_events,
            !anyDuplicated(audit$event_ticker), !anyDuplicated(original$ticker),
            identical(names(original), names(audit)),
            setequal(audit$ticker[audit$reason == "scored"], original$ticker))
  ii <- match(original$ticker, audit$ticker)
  for (k in names(original)) stopifnot(identical(audit[[k]][ii], original[[k]]))

  if (!full) {
    sample_events <- readLines(file.path(inputs_dir, "sample.txt"), warn = FALSE)
    audit <- audit[audit$event_ticker %in% sample_events, ]
  }
  original <- original[original$event_ticker %in% audit$event_ticker, , drop = FALSE]

  # The other contract of each event: same event, different market ticker.
  m <- m[m$Event_Ticker %in% audit$event_ticker & !(m$Market_Ticker %in% audit$ticker), ]
  stopifnot(!anyDuplicated(m$Event_Ticker), setequal(m$Event_Ticker, audit$event_ticker))
  m <- m[match(audit$event_ticker, m$Event_Ticker), ]
  tk <- m$Market_Ticker
  bounds <- b[match(tk, b$ticker), ]
  stopifnot(all(tk == bounds$ticker), all(m$Result %in% c("yes", "no")),
            all(as.integer(m$Result == "yes") == 1 - as.integer(audit$outcome)))

  # Start from the audited row and swap everything that depends on the side.
  v <- audit
  v$ticker <- tk
  v$side <- audit$opponent
  v$opponent <- audit$side
  v$espn_side <- audit$espn_opponent
  v$espn_opponent <- audit$espn_side
  v$kalshi_result <- m$Result
  v$outcome <- as.character(as.integer(m$Result == "yes"))
  v$settled <- m$Settled
  for (k in c("probability", "minutes_before", "candle_utc", "brier", "candle_source",
              "valid_closes", "candles_in_window")) v[[k]] <- NA_character_
  v$reason <- "not requested"
  s <- utc(v$start_utc)
  stopifnot(all(is.finite(s)), all(audit$candle_interval_minutes == "1"))

  fixture_dir <- if (full) NULL else file.path(inputs_dir, "minute")
  get_one <- function(i) {
    minute_price(tk[i], v$series[i], bounds$tier[i], bounds$open[i],
                 bounds$close[i], s[i], v$outcome[i], cache, fixture_dir)
  }
  n <- length(tk)
  status(paste("One-hour data: keeping", n, "original audited sides; checking", n,
               "opposing sides."))
  run <- request_loop(n, get_one, "SQ4 minute", full, tk,
                      file.path(dest, "minute_errors.csv"))
  picks <- run$picks
  errors <- run$errors
  for (field in unique(unlist(lapply(picks, names)))) {
    v[[field]] <- pick_field(picks, field)
  }
  write_out(data.frame(ticker = tk[errors != ""], error = errors[errors != ""]),
            dest, "minute_errors.csv")

  # Keep the original columns first; one row per contract, and a flag for SQ1.
  d <- rbind(audit, v)
  d$sq1_side <- rep(c(TRUE, FALSE), each = n)
  d$sq1_included <- d$sq1_side & d$reason == "scored"
  d$price_1h <- as.numeric(d$probability)
  d$candle_utc_1h <- d$candle_utc
  d$minutes_before_1h <- as.numeric(d$minutes_before)
  d$brier_1h <- as.numeric(d$brier)
  d$correct_1h <- as.integer((d$price_1h >= .5) == (d$outcome == "1"))
  p <- d$price_1h
  opp <- c(n + seq_len(n), seq_len(n))
  valid <- !is.na(p)
  stopifnot(all(valid == (d$reason == "scored")),
            sum(d$sq1_included) == nrow(original),
            all(abs((p[valid] - as.numeric(d$outcome[valid]))^2 - d$brier_1h[valid]) < 1e-9),
            all(d$minutes_before_1h[valid] >= 60 & d$minutes_before_1h[valid] <= 120),
            all(abs((utc(d$start_utc[valid]) - utc(d$candle_utc[valid])) / 60 -
                      d$minutes_before_1h[valid]) < 1e-6))
  d$opponent_ticker <- d$ticker[opp]
  d$opponent_price_1h <- p[opp]
  d$opponent_minutes_before <- d$minutes_before_1h[opp]
  d$exact_60 <- valid & d$minutes_before_1h == 60

  # SQ4 labels use each participant's own traded price. Prices are not rounded.
  d$sq4_role <- ifelse(!valid | p == .5, NA_character_,
                       ifelse(p > .5, "Favorite", "Underdog"))
  d$sq4_tier <- ifelse(is.na(d$sq4_role), NA_character_,
                       ifelse(p > .75 | p < .25, "Uneven",
                              ifelse(p >= .60 | p <= .40, "Moderate", "Competitive")))
  d$sq4_classifiable <- !is.na(d$sq4_role)
  d$sq4_pair_status <- ifelse(!valid | !valid[opp], "missing price",
    ifelse(p == .5 | p[opp] == .5, "50/50 price",
      ifelse(d$sq4_role == d$sq4_role[opp], "both on same side of 50%", "paired")))
  d$sq4_paired <- d$sq4_pair_status == "paired"
  d$sq4_same_tier <- d$sq4_paired & d$sq4_tier == d$sq4_tier[opp]
  d$actual_minus_predicted <- as.numeric(d$outcome) - p
  d <- d[order(d$sport, d$event_day, d$event_ticker, !d$sq1_side), ]
  write_out(d, dest, "one_hour_both_sides.csv")
  write_out(d[d$sq4_paired, ], dest, "SQ4_paired.csv")

  groups <- list()
  for (sample in c("Paired", "Classifiable")) {
    z <- d[if (sample == "Paired") d$sq4_paired else d$sq4_classifiable, ]
    if (!nrow(z)) next
    for (group in c("All", "Competitive", "Moderate", "Uneven")) {
      for (role in c("Favorite", "Underdog")) {
        g <- z[z$sq4_role == role & (group == "All" | z$sq4_tier == group), ]
        if (!nrow(g)) next
        groups[[length(groups) + 1]] <- data.frame(
          sample = sample, tier = group, role = role, contracts = nrow(g),
          events = length(unique(g$event_ticker)), mean_brier = mean(g$brier_1h),
          predicted_pct = 100 * mean(g$price_1h),
          actual_pct = 100 * mean(as.numeric(g$outcome)),
          gap_pp = 100 * mean(g$actual_minus_predicted))
      }
    }
  }
  if (length(groups)) write_out(do.call(rbind, groups), dest, "SQ4_summary.csv")
  write_out(as.data.frame(table(status = d$sq4_pair_status[d$sq1_side])),
            dest, "SQ4_coverage.csv")
  status(sprintf("One-hour files saved. %d paired events, %d unresolved requests.",
                 sum(d$sq4_paired) / 2, sum(errors != "")))
  list(data = d, original = original, errors = sum(errors != ""), dest = dest)
}

# ---- 4. Stage B: hourly history for both contracts (SQ3) ---------------------

# Downloads (or reuses) the hourly candles of every contract from market open
# to market close, labels each candle with its SQ3 window and writes:
#   hourly/<sport>_combined.csv  long files in the team's original column layout
#   hourly/shared_prices.csv     every candle with window, outcome and Brier
#   hourly/SQ3_summary.csv       accuracy by sport and window
#   wide/combined_analysis.csv   one row per contract, one price per window
run_analysis <- function(full) {
local({
stopifnot(file.exists("SQ3_TEST_ONLY.txt"))

ext <- inputs_dir
root <- sq3_dir
out <- file.path(root, "overnight", if (full) "full" else "pilot", "hourly")
cache <- file.path(root, "hourly_cache")
for (p in c(out, cache)) dir.create(p, recursive = TRUE, showWarnings = FALSE)
if (full && !requireNamespace("httr2", quietly = TRUE)) stop("Install httr2 first")
stopifnot(requireNamespace("jsonlite", quietly = TRUE))
read <- function(p) read.csv(p, colClasses = "character", fileEncoding = "UTF-8")
base <- snapshot_dir

# SQ1: preserve the actual minute-level forecast, not an hourly approximation.
a <- read(file.path(base, "complete_scored_events.csv"))
p <- as.numeric(a$probability)
y <- as.numeric(a$outcome)
lead <- (utc(a$start_utc) - utc(a$candle_utc)) / 60
stopifnot(all(lead >= 60 & lead <= 120), all(abs((p - y)^2 - as.numeric(a$brier)) < 1e-7),
          !anyDuplicated(a$event_ticker), all(a$candle_interval_minutes == "1"))
one <- do.call(rbind, lapply(split(seq_along(p), a$sport), function(i) {
  b <- mean((p[i] - y[i])^2)
  data.frame(Sport = a$sport[i[1]], Events = length(i), Exact60 = sum(lead[i] == 60),
    Brier = round(b, 4), Improvement_pct = round(100 * (1 - b / .25), 2),
    YesNo_accuracy_pct = round(100 * mean((p[i] >= .5) == y[i]), 1))
}))
print(one, row.names = FALSE)
write.csv(one, file.path(out, "SQ1_one_hour.csv"), row.names = FALSE)

# SQ3: expand each verified event to both original contracts.
v <- read(file.path(base, "complete_verified_events.csv"))
m <- read(inventory_csv)
bounds <- read(file.path(ext, "market_times.csv"))
if (!full) v <- v[v$event_ticker %in% readLines(file.path(ext, "sample.txt"), warn = FALSE), ]
m <- m[m$Event_Ticker %in% v$event_ticker, ]
stopifnot(nrow(m) == 2 * nrow(v), all(table(m$Event_Ticker) == 2),
          !anyDuplicated(m$Market_Ticker),
          nrow(v) == if (full) verified_events else 4)
v <- v[match(m$Event_Ticker, v$event_ticker), ]
tk <- m$Market_Ticker
bounds <- bounds[match(tk, bounds$ticker), ]
lo <- floor(utc(bounds$open))
hi <- floor(utc(bounds$close))
s <- utc(v$start_utc)
stopifnot(all(tk == bounds$ticker), all(hi >= lo), all(is.finite(s)),
          all(m$Result %in% c("yes", "no")))
pair <- function(x, y) paste(pmin(x, y), pmax(x, y), sep = "_")
abbr <- sub(".*-", "", tk)
other <- match(m$Event_Ticker, m$Event_Ticker)
last <- length(tk) + 1 - match(m$Event_Ticker, rev(m$Event_Ticker))
opp <- ifelse(other == seq_along(tk), last, other)
name <- tolower(ifelse(tk == v$ticker, v$espn_side, v$espn_opponent))
day <- substr(v$start_utc, 1, 10)

# Every column any teammate's original CSV used; each sport keeps its own set.
meta <- data.frame(ticker = tk, event_ticker = m$Event_Ticker, title = m$Title,
  result = m$Result, status = m$Status, market_open_utc = bounds$open,
  market_close_utc = bounds$close, team_name = m$YES_Side, team_abbr = abbr,
  team_pair = pair(abbr, abbr[opp]), game_date = v$event_day,
  espn_game_id = v$espn_id, game_start_utc = v$start_utc, tour = v$tour,
  settlement_ts = m$Settled, player = name, player_pair = pair(name, name[opp]),
  espn_event_id = v$espn_event_id, espn_match_id = v$espn_id,
  match_start_utc = v$start_utc, time_valid = TRUE, game_date_espn = day,
  date_difference = as.integer(as.Date(day) - as.Date(v$event_day)), fighter = name,
  fighter_pair = pair(name, name[opp]), espn_fight_id = v$espn_id,
  fight_start_utc = v$start_utc, cutoff_1hr = stamp(s - 3600),
  cutoff_24hr = stamp(s - 86400), cutoff_72hr = stamp(s - 259200))

# Request only intervals not already on disk.
fixture_dir <- if (full) NULL else file.path(ext, "example")
fetch <- function(i, l, h) {
  fetch_candles(tk[i], v$series[i], bounds$tier[i], l, h, 60, cache, fixture_dir)
}
collect <- function(i) {
  key <- paste0(tk[i], "_", num(s[i]), ".json")
  files <- c(file.path(root, "pilot", key),
             if (!full) file.path(ext, "example", key),
             file.path(root, "history",
                       paste0("60_", num(s[i] - 604800), "_", num(s[i]), "_", key)))
  f <- files[file.exists(files)]
  # Kalshi allows 5,000 periods per request; long markets are split at 4,000 hours.
  interval <- function(l, h) {
    if (l > h) return(list())
    if (h - l > 4000 * 3600) {
      return(c(fetch(i, l, l + 4000 * 3600), interval(l + 4000 * 3600 + 1, h)))
    }
    fetch(i, l, h)
  }
  if (length(f)) {
    z <- c(interval(lo[i], min(hi[i], s[i] - 604801)),
           parse_candles(readLines(f[1], warn = FALSE), tk[i]),
           interval(max(lo[i], s[i] + 1), hi[i]))
  } else {
    z <- interval(lo[i], hi[i])
  }
  t <- vapply(z, function(x) as.numeric(x$end_period_ts), numeric(1))
  pr <- vapply(z, close_price, numeric(1))
  stopifnot(all(is.finite(t)), all(is.na(pr) | (pr >= 0 & pr <= 1)))
  keep <- t >= lo[i] & t <= hi[i] & !duplicated(t, fromLast = TRUE)
  j <- which(keep)
  j <- j[order(t[j])]
  data.frame(i = rep(i, length(j)), t = t[j], p = pr[j])
}

# Combine distinct observation types without repeating the SQ1 forecast on every hourly row.
caps <- during_caps
labels <- c("168-72h", "72-24h", "Final 24h", "During proxy")
audit <- data.frame(ticker = tk, sport = v$sport, rows = 0L, prices = 0L, error = "")
master <- file.path(out, "shared_prices.csv.part")
make_rows <- function(i, t, price, type, window, selected) {
  y0 <- as.integer(m$Result[i] == "yes")
  data.frame(sport = v$sport[i], tour = v$tour[i], event_ticker = v$event_ticker[i],
    ticker = tk[i], side = m$YES_Side[i], start_utc = v$start_utc[i],
    time_basis = v$time_basis[i], candle_time_utc = stamp(t),
    minutes_before = (s[i] - t) / 60, price_close = price, outcome = y0,
    brier = (price - y0)^2, correct = (price >= .5) == y0, analysis = type,
    window = window, selected = selected, in_sq1 = has_sq1[i],
    sq1_side = tk[i] == v$ticker[i])
}
has_sq1 <- v$event_ticker %in% a$event_ticker
j <- which(a$ticker %in% tk)
ii <- match(a$ticker[j], tk)
stopifnot(all(tk[ii] == v$ticker[ii]), all((m$Result[ii] == "yes") == y[j]),
          all(a$start_utc[j] == v$start_utc[ii]))
sq <- make_rows(ii, utc(a$candle_utc[j]), p[j], rep("SQ1", length(j)),
                rep("60-120 min", length(j)), rep(TRUE, length(j)))
write.csv(sq, master, row.names = FALSE, fileEncoding = "UTF-8")
append_rows <- function(x, f, first = FALSE) {
  write.table(x, f, append = !first, sep = ",", row.names = FALSE,
              col.names = first, fileEncoding = "UTF-8", qmethod = "double")
}
started <- proc.time()[3]
done <- 0L
picked <- picked_time <- matrix(NA_real_, length(tk), 4)
streak <- 0L
targets <- master
for (sp in names(caps)) {
  ids <- which(v$sport == sp)
  cols <- strsplit(readLines(file.path(ext, paste0(tolower(sp), ".txt")),
                             warn = FALSE), ",")[[1]]
  target <- file.path(out, paste0(tolower(sp), "_combined.csv.part"))
  targets <- c(targets, target)
  first <- TRUE
  todo <- ids
  for (pass in 1:3) {
    if (!length(todo)) break
    if (pass > 1) {
      status(paste("Retry", pass - 1, sp, length(todo), "contracts"))
      Sys.sleep(if (pass == 2) 30 else 120)
    }
    for (block in split(todo, ceiling(seq_along(todo) / 50))) {
      buf <- list()
      for (i in block) {
        d <- tryCatch(collect(i), error = function(e) conditionMessage(e))
        if (is.character(d)) {
          audit$error[i] <- d
          message(tk[i], ": ", d)
          streak <- streak + 1L
          if (full && streak %in% c(5, 10, 15)) {
            status(paste("Consecutive errors:", streak, "- pausing before retry"))
            Sys.sleep(120)
          }
          if (!full || streak >= 20) {
            write.csv(audit[audit$error != "", ], file.path(out, "errors.csv"),
                      row.names = FALSE)
            stop("Check hourly/errors.csv and restart. Saved requests will be reused.")
          }
          next
        }
        streak <- 0L
        audit$error[i] <- ""
        audit$rows[i] <- nrow(d)
        audit$prices[i] <- sum(!is.na(d$p))
        if (!nrow(d)) next
        # Hours from the candle's end to the reference start; negative is after.
        h <- (s[i] - d$t) / 3600
        w <- ifelse(h > 168 | h < -caps[[sp]], 0L,
                    ifelse(h > 72, 1L, ifelse(h > 24, 2L, ifelse(h > 0, 3L, 4L))))
        ok <- which(!is.na(d$p) & w > 0)
        # The last traded close inside each window is the one the team uses.
        sel <- ok[!duplicated(w[ok], fromLast = TRUE)]
        picked[i, w[sel]] <- d$p[sel]
        picked_time[i, w[sel]] <- d$t[sel]
        d$window <- c("Outside", labels)[w + 1]
        d$selected <- seq_along(h) %in% sel
        buf[[length(buf) + 1]] <- d
      }
      if (length(buf)) {
        u <- do.call(rbind, buf)
        z <- meta[u$i, , drop = FALSE]
        z$candle_time_utc <- stamp(u$t)
        z$price_close <- u$p
        append_rows(z[, cols], target, first)
        first <- FALSE
        append_rows(make_rows(u$i, u$t, u$p, rep("SQ3", nrow(u)), u$window, u$selected),
                    master)
      }
      if (pass == 1) done <- done + length(block)
      status(sprintf("%s %d/%d contracts | %.1f min left (SQ3 first pass) | errors: %d",
        sp, done, length(tk),
        (proc.time()[3] - started) * (length(tk) - done) / done / 60,
        sum(audit$error != "")))
    }
    todo <- ids[audit$error[ids] != ""]
  }
  if (first) stop("No candles for ", sp)
}
write.csv(audit, file.path(out, "audit.csv"), row.names = FALSE)
if (any(audit$error != "")) {
  write.csv(audit[audit$error != "", ], file.path(out, "errors.csv"), row.names = FALSE)
}
if (!any(audit$error != "") && file.exists(file.path(out, "errors.csv"))) {
  unlink(file.path(out, "errors.csv"))
}
results <- do.call(rbind, lapply(names(caps), function(sp) {
  do.call(rbind, lapply(1:4, function(k) {
    ix <- which(v$sport == sp & is.finite(picked[, k]))
    hit <- (picked[ix, k] >= .5) == (m$Result[ix] == "yes")
    same <- complete.cases(picked[ix, , drop = FALSE])
    shared <- has_sq1[ix] & tk[ix] == v$ticker[ix] & same
    pct <- function(x) if (length(x)) round(mean(x) * 100, 1) else NA_real_
    data.frame(Sport = sp, Window = labels[k], Contracts = length(ix),
      Events = length(unique(v$event_ticker[ix])), Accuracy_pct = pct(hit),
      All_four = sum(same), All_four_pct = pct(hit[same]),
      Shared_events = sum(shared), Shared_pct = pct(hit[shared]),
      Shared_SQ1_pct = pct(sq$correct[match(tk[ix[shared]], sq$ticker)]))
  }))
}))
for (f in targets) {
  dest <- sub("[.]part$", "", f)
  if (file.exists(dest) && !file.remove(dest)) stop("Close CSV: ", dest)
  if (!file.rename(f, dest)) stop("Cannot finalize ", dest)
}
write.csv(results, file.path(out, "SQ3_summary.csv"), row.names = FALSE)
print(results, row.names = FALSE)
status("Checking results and building wide CSV files")
  # Start with every downloaded contract, including ones without a valid price.
  stopifnot(!anyNA(m$Market_Ticker), !anyDuplicated(m$Market_Ticker),
            all(table(m$Event_Ticker) == 2), all(m$Result %in% c("yes", "no")))

  main <- m$Market_Ticker == v$ticker
  stopifnot(all(v$sport == audit$sport), all(tapply(main, m$Event_Ticker, sum) == 1))
  outcome <- as.integer(m$Result == "yes")
  stopifnot(all(outcome == ifelse(main, as.integer(v$outcome), 1 - as.integer(v$outcome))))
  wide <- data.frame(sport = v$sport, tour = v$tour, event_ticker = v$event_ticker,
    ticker = m$Market_Ticker, side = m$YES_Side,
    opponent = ifelse(main, v$opponent, v$side), game_date = v$event_day,
    start_utc = v$start_utc, result = m$Result, outcome = outcome, sq1_side = main)
  windows <- c("168-72h", "72-24h", "Final 24h", "60-120 min", "During proxy")
  tags <- c("168_72h", "72_24h", "final_24h", "1h", "during_proxy")
  price <- paste0("price_", tags)
  when <- paste0("candle_utc_", tags)
  for (k in seq_along(tags)) {
    wide[[price[k]]] <- NA_real_
    wide[[when[k]]] <- NA_character_
  }

  # Reuse exactly the selected hourly prices; SQ1 uses its own minute-level snapshot.
  idx <- c(1, 2, 3, 5)
  for (k in 1:4) {
    wide[[price[idx[k]]]] <- picked[, k]
    wide[[when[idx[k]]]] <- stamp(picked_time[, k])
  }
  wide$price_1h[ii] <- p[j]
  wide$candle_utc_1h[ii] <- a$candle_utc[j]
  wide$minutes_before_1h <- NA_real_
  wide$minutes_before_1h[ii] <- lead[j]
  wide$download_status <- ifelse(nzchar(audit$error), "request_error",
                           ifelse(audit$prices == 0, "no_valid_hourly_price", "ok"))
  wide$time_basis <- v$time_basis
  wide$espn_event_id <- v$espn_event_id
  wide$espn_id <- v$espn_id
  wide$title <- m$Title
  wide$all_four_sq3 <- complete.cases(wide[price[-4]])
  for (k in seq_along(tags)) {
    q <- wide[[price[k]]]
    wide[[paste0("brier_", tags[k])]] <- (q - outcome)^2
    wide[[paste0("correct_", tags[k])]] <- as.integer((q >= .50) == outcome)
  }

  # Check the same SQ1 prices and SQ3 denominators before writing anything.
  scored <- a
  ref <- results
  original <- one
  a <- match(wide$ticker, scored$ticker)
  stopifnot(identical(is.na(a), is.na(wide$price_1h)),
            all(wide$price_1h[!is.na(a)] == as.numeric(scored$probability[a[!is.na(a)]])))
  for (r in seq_len(nrow(ref))) {
    k <- match(ref$Window[r], windows)
    z <- wide[[paste0("correct_", tags[k])]][wide$sport == ref$Sport[r]]
    z <- z[!is.na(z)]
    stopifnot(length(z) == as.integer(ref$Contracts[r]))
    if (length(z)) stopifnot(round(100 * mean(z), 1) == as.numeric(ref$Accuracy_pct[r]))
  }
  if (full) for (r in seq_len(nrow(original))) {
    b <- wide$brier_1h[wide$sport == original$Sport[r] & !is.na(wide$brier_1h)]
    stopifnot(length(b) == as.integer(original$Events[r]),
              round(mean(b), 4) == as.numeric(original$Brier[r]))
  }

  # Preserve both contracts for the team. Keep only the original SQ1 side for event comparisons.
  wide <- wide[, c(names(wide)[1:11], price, when,
                   setdiff(names(wide), c(names(wide)[1:11], price, when)))]
  wide <- wide[order(wide$sport, wide$game_date, wide$event_ticker, !wide$sq1_side), ]
  events <- wide[wide$sq1_side, ]
  stopifnot(!anyDuplicated(events$event_ticker), nrow(events) * 2 == nrow(wide))
  dest <- file.path(dirname(out), "wide")
  dir.create(dest, showWarnings = FALSE, recursive = TRUE)
  save_csv <- function(d, name) {
    write.csv(d, file.path(dest, name), row.names = FALSE, na = "NA",
              fileEncoding = "UTF-8")
  }
  save_csv(wide, "combined_analysis.csv")
  save_csv(events, "combined_events.csv")
  save_csv(events[!is.na(events$price_1h), ], "SQ1_scored.csv")
  save_csv(events[!is.na(events$price_1h) & events$all_four_sq3, ],
           "same_events_all_windows.csv")
  for (sp in unique(wide$sport)) {
    save_csv(wide[wide$sport == sp, ], paste0(tolower(sp), "_combined.csv"))
  }
  counts <- do.call(rbind, lapply(split(wide, wide$sport), function(d) {
    data.frame(Sport = d$sport[1], Events = sum(d$sq1_side), Contracts = nrow(d),
               SQ1_scored = sum(!is.na(d$price_1h)),
               All_four_contracts = sum(d$all_four_sq3))
  }))
  save_csv(counts, "coverage.csv")
  print(counts, row.names = FALSE)
  print(head(wide[c("sport", "side", price, "outcome")], 8), row.names = FALSE)
  cat("Checks passed. Saved to:", normalizePath(dest), "\n")
  cat("During proxy is based on scheduled time, not verified live play.\n")

  if (any(audit$error != "")) {
    stop("PARTIAL: check hourly/errors.csv. Rerun START_HERE.R to retry missing data.")
  }
  if (full) {
    status(sprintf(
      "SQ3 stage saved: %d contracts, %d events, %d scored SQ1 events. See wide/coverage.csv for availability.",
      nrow(wide), nrow(events), sum(!is.na(events$price_1h))))
  }
})
}

# ---- 5. Stage C: merge, validate and package for the team --------------------

# Use an earlier, complete hourly export if there is one. NULL means "not yet".
read_hourly <- function(full, d) {
  directory <- file.path(sq3_dir, "overnight", if (full) "full" else "pilot")
  path <- file.path(directory, "wide", "combined_analysis.csv")
  audit_path <- file.path(directory, "hourly", "audit.csv")
  if (!all(file.exists(c(path, audit_path))) ||
      length(list.files(file.path(directory, "hourly"), pattern = "[.]part$"))) {
    return(NULL)
  }
  check <- read_chars(audit_path)
  if (any(!is.na(check$error) & nzchar(check$error)) ||
      !setequal(check$ticker, d$ticker)) {
    return(NULL)
  }
  w <- read_chars(path)
  if (nrow(w) != nrow(d) || anyDuplicated(w$ticker) || !setequal(w$ticker, d$ticker)) {
    return(NULL)
  }
  w <- w[match(d$ticker, w$ticker), ]
  stopifnot(all(w$event_ticker == d$event_ticker), all(w$outcome == d$outcome),
            all(w$start_utc == d$start_utc),
            all(w$sq1_side == as.character(d$sq1_side)))
  w
}

# Copy what teammates need into one folder that can be zipped and sent.
share_with_team <- function(dest) {
  share <- file.path(team_dir, "share_with_team")
  dir.create(share, recursive = TRUE, showWarnings = FALSE)
  hourly <- file.path(sq3_dir, "overnight", "full", "hourly")
  files <- c(
    file.path(dest, c("team_analysis.csv", "SQ4_paired.csv", "SQ4_summary.csv",
                      "SQ4_coverage.csv", "coverage.csv")),
    file.path(hourly, c("nba_combined.csv", "nfl_combined.csv",
                        "tennis_combined.csv", "ufc_combined.csv",
                        "SQ3_summary.csv")),
    "Team_Guide.txt", "Read_Team_Data.R")
  files <- files[file.exists(files)]
  copied <- file.copy(files, share, overwrite = TRUE)
  if (!all(copied)) {
    warning("Could not copy to share_with_team: ",
            paste(basename(files[!copied]), collapse = ", "))
  }
  invisible(share)
}

finish_team <- function(res, full) {
  d <- res$data
  dest <- res$dest
  original <- res$original
  w <- if (full) read_hourly(full, d) else NULL
  if (is.null(w)) {
    status("Starting SQ3 hourly stage. Reusing previously saved JSON requests.")
    run_analysis(full)
    w <- read_hourly(full, d)
    if (is.null(w)) stop("Incomplete hourly files. Check the hourly audit.")
  } else {
    status("Reusing completed hourly export. No more hourly requests.")
  }
  tags <- c("168_72h", "72_24h", "final_24h", "during_proxy")
  add <- c("title", "result", "game_date", "all_four_sq3", "download_status",
           unlist(lapply(c("price_", "candle_utc_", "correct_", "brier_"),
                         function(prefix) paste0(prefix, tags))))
  stopifnot(all(add %in% names(w)))
  d <- cbind(d, w[add])
  d$all_four_sq3 <- as.logical(d$all_four_sq3)
  d$all_five <- d$all_four_sq3 & !is.na(d$price_1h)
  lead <- c(names(original), "sq1_included", "price_168_72h", "price_72_24h",
            "price_final_24h", "price_1h", "price_during_proxy", "sq4_role",
            "sq4_tier", "sq4_paired")
  d <- d[, c(lead, setdiff(names(d), lead))]
  i <- match(original$ticker, d$ticker)
  sq <- d[i, ]
  stopifnot(!anyDuplicated(names(d)), all(sq$sq1_included),
            !anyDuplicated(sq$event_ticker))
  for (k in names(original)) stopifnot(identical(sq[[k]], original[[k]]))
  write_out(d, dest, "team_analysis.csv")
  write_out(sq, dest, "SQ1_scored.csv")
  write_out(d[d$sq1_included & d$all_four_sq3, ], dest, "same_events_all_windows.csv")
  # Wide slices by sport. The long files with the same sport names live in
  # overnight/full/hourly, so these get a different name.
  for (sp in unique(d$sport)) {
    write_out(d[d$sport == sp, ], dest, paste0(tolower(sp), "_team_wide.csv"))
  }
  # Verify the saved SQ1 data round-trip, including IDs, order, and original field values.
  check <- read_chars(file.path(dest, "SQ1_scored.csv"))
  for (k in names(original)) stopifnot(identical(check[[k]], original[[k]]))
  counts <- do.call(rbind, lapply(split(d, d$sport), function(z) {
    data.frame(sport = z$sport[1], events = sum(z$sq1_side), contracts = nrow(z),
      sq1_events = sum(z$sq1_included), sq3_all_four_contracts = sum(z$all_four_sq3),
      sq4_paired_events = sum(z$sq4_paired) / 2,
      sq4_unpaired_events = sum(!z$sq4_paired) / 2)
  }))
  print(counts, row.names = FALSE)
  write_out(counts, dest, "coverage.csv")
  if (res$errors > 0) {
    stop("Partial SQ4: see minute_errors.csv and rerun START_HERE.R.")
  }
  if (full) {
    share_with_team(dest)
    status(sprintf(
      "COMPLETE: %d contracts, %d SQ1 events unchanged, %d SQ4 paired events. Results: %s",
      nrow(d), nrow(sq), sum(d$sq4_paired) / 2, normalizePath(dest)))
  }
}

# ---- 6. Stage D: replication audit of the SQ1 prices -------------------------

# Requests the one-minute window of every originally selected contract again
# and compares the answer with the December 10 audit. The saved snapshot stays
# the input of the report; this stage only reports whether Kalshi still returns
# the same prices. Differences are listed, never applied.
replicate_sq1 <- function() {
  cache <- file.path(sq3_dir, "sq1_minute_cache")
  dest <- file.path(team_dir, "full")
  for (path in c(cache, dest)) dir.create(path, recursive = TRUE, showWarnings = FALSE)

  audit <- read_chars(file.path(snapshot_dir, "complete_price_audit.csv"))
  b <- read_chars(file.path(inputs_dir, "market_times.csv"))
  bounds <- b[match(audit$ticker, b$ticker), ]
  s <- utc(audit$start_utc)
  n <- nrow(audit)
  stopifnot(n == verified_events, all(audit$ticker == bounds$ticker), all(is.finite(s)))

  status(paste("Replication audit: requesting the", n,
               "original SQ1 one-minute windows again."))
  get_one <- function(i) {
    minute_price(audit$ticker[i], audit$series[i], bounds$tier[i], bounds$open[i],
                 bounds$close[i], s[i], audit$outcome[i], cache,
                 fixture_dir = NULL, skip_closed = FALSE)
  }
  run <- request_loop(n, get_one, "SQ1 replication", TRUE, audit$ticker,
                      file.path(dest, "replication_errors.csv"))

  new_reason <- pick_field(run$picks, "reason")
  new_price <- as.numeric(pick_field(run$picks, "probability"))
  new_candle <- pick_field(run$picks, "candle_utc")
  old_price <- as.numeric(audit$probability)
  # Two values agree when both are missing or both are present and equal.
  agree <- function(a, b, equal) {
    (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & equal)
  }
  same_price <- agree(old_price, new_price, abs(old_price - new_price) < 1e-9)
  same_time <- agree(audit$candle_utc, new_candle, audit$candle_utc == new_candle)
  result <- ifelse(new_reason == "request error", "request error",
                   ifelse(audit$reason == new_reason & same_price & same_time,
                          "identical", "different"))

  check <- data.frame(
    sport = audit$sport, event_ticker = audit$event_ticker, ticker = audit$ticker,
    start_utc = audit$start_utc, original_reason = audit$reason,
    new_reason = new_reason, original_probability = old_price,
    new_probability = new_price, original_candle_utc = audit$candle_utc,
    new_candle_utc = new_candle, result = result, stringsAsFactors = FALSE)
  write_out(check, dest, "replication_audit.csv")

  by_sport <- do.call(rbind, lapply(split(check, check$sport), function(z) {
    data.frame(sport = z$sport[1], events = nrow(z),
               identical = sum(z$result == "identical"),
               different = sum(z$result == "different"),
               request_errors = sum(z$result == "request error"))
  }))
  by_sport$checked_on <- format(Sys.Date())
  write_out(by_sport, dest, "replication_summary.csv")
  print(by_sport, row.names = FALSE)
  status(sprintf(
    "REPLICATION %s: %d of %d original SQ1 windows identical, %d different, %d request errors. See replication_audit.csv.",
    if (sum(by_sport$request_errors)) "PARTIAL" else "DONE",
    sum(by_sport$identical), n, sum(by_sport$different),
    sum(by_sport$request_errors)))
}

# ---- 7. Run ------------------------------------------------------------------

if (!file.exists("SQ3_TEST_ONLY.txt")) stop("Open SQ_Team_Project.Rproj first.")
dir.create(team_dir, recursive = TRUE, showWarnings = FALSE)

tryCatch({
  if (!requireNamespace("jsonlite", quietly = TRUE)) stop("Install jsonlite first.")
  if (!pilot_only && !requireNamespace("httr2", quietly = TRUE)) stop("Install httr2 first.")
  if (!pilot_only && main_done()) {
    cat("Team files are already complete. No Kalshi requests for Stages A-C.\n")
  } else {
    status("Checking offline sample and original data")
    finish_team(team_minutes(FALSE), FALSE)
    if (!pilot_only) {
      status("Offline sample passed. Checking the live Kalshi API.")
      live_check()
      status("Full run: SQ1 and SQ4 first, then SQ3.")
      minutes_result <- team_minutes(TRUE)
      finish_team(minutes_result, TRUE)
    } else {
      status("Offline pilot finished.")
    }
  }
}, interrupt = function(e) {
  status("INTERRUPTED: run START_HERE.R again to resume.")
}, error = function(e) {
  status(paste("STOPPED:", conditionMessage(e)))
  stop(conditionMessage(e), call. = FALSE)
})

# Stage D runs only after the team files are complete, and it reports to its
# own status file. Whatever happens here cannot change STATUS.txt, the team
# files or the report's inputs.
if (!pilot_only && run_replication && main_done() && !replication_done()) {
  status_file <- "REPLICATION_STATUS.txt"
  tryCatch(replicate_sq1(), interrupt = function(e) {
    status("INTERRUPTED: run START_HERE.R again to resume the replication audit.")
  }, error = function(e) {
    status(paste("REPLICATION STOPPED:", conditionMessage(e)))
  })
}

})
