# Run from the project root. Keep customer IDs only in memory or a temporary file.
source("source-code/prepare_comparisons.R")
source("eda/verify_export.R")

# Explicitly enumerate baseline records in the selected windows. An interval
# starts just after an event and includes the exact time of the next event,
# because baseline history is strictly before the window.
window_records <- function(d, windows, cutoff, all_events = FALSE, measure = NULL) {
  first <- d$journey_steps_until_end == 1L
  tick <- all_events | d$ed_id != 1L
  clock <- last_row(tick)
  prev <- shift(clock, fill = 0L)
  prev_row <- pmax(1L, prev)
  start <- first | (tick & (prev < last_row(first) |
             d$time - d$time[prev_row] >= 60 * DAY | d$ed_id[prev_row] == 28L))
  episode <- last_row(start)
  approval <- last_row(d$ed_id %in% c(12L, 15L))
  action <- last_row(d$ed_id %in% CUSTOMER_ACTIONS)
  terminal <- last_row(d$ed_id %in% c(7L, 18L, 28L, 29L))
  eligible <- which(approval >= episode & action >= episode & terminal < episode)
  next_time <- shift(d$time, type = "lead", fill = Inf)
  next_time[shift(first, type = "lead", fill = TRUE)] <- Inf
  last_baseline <- pmin(next_time[eligible], d$time[clock[eligible]] + 60 * DAY - 1,
                        d$time[action[eligible]] + 60 * DAY - 1)
  lo <- findInterval(d$time[eligible], windows) + 1L
  hi <- findInterval(last_baseline, windows)
  ok <- lo <= hi
  if (!any(ok)) return(NULL)
  lengths <- hi[ok] - lo[ok] + 1L
  base <- rep(eligible[ok], lengths)
  w <- windows[sequence(lengths, from = lo[ok])]
  age <- w - d$time[action[base]]
  group <- fifelse(age <= 7 * DAY, "recent", fifelse(age >= 30 * DAY, "lapsed", "in_between"))
  after_approval <- function(events) {
    last <- last_row(d$ed_id %in% events)[base]
    last > approval[base] & d$time[pmax(1L, last)] > d$time[approval[base]]
  }
  end <- c(which(start)[-1L] - 1L, nrow(d))
  final <- clock[end][cumsum(start)[base]]
  shipped <- d$ed_id[final] == 28L
  status <- fcase(shipped & d$time[final] < w + WINDOW, "shipment_in_window",
                  shipped, "shipped_after_window",
                  d$time[final] + 60 * DAY <= cutoff, "no_shipment_closed",
                  default = "ongoing")
  out <- data.table(customer_id = d$customer_id[base], episode = episode[base], w,
                    activity_group = group, prior_catalog = after_approval(c(20L, 21L)),
                    prior_promotion = after_approval(1L), status, offered = FALSE)
  promo <- which(d$ed_id == 1L & clock >= episode &
                 d$ed_id[pmax(clock, 1L)] != 28L & d$time - d$time[pmax(clock, 1L)] < 60 * DAY)
  hits <- unique(data.table(episode = episode[promo], w = floor(d$time[promo] / WINDOW) * WINDOW))
  out[hits, on = .(episode, w), offered := TRUE]
  if (!is.null(measure)) return(measure(out, d, episode))
  out[, episode := NULL]
  out
}

visit_window_blocks <- function(path, process) {
  con <- file(path, "rt")
  on.exit(close(con))
  header <- readLines(con, 1L)
  carry <- NULL
  repeat {
    lines <- readLines(con, 500000L, warn = FALSE)
    if (!length(lines)) break
    d <- fread(text = paste(c(header, lines), collapse = "\n"), colClasses = c(event_timestamp = "POSIXct"))
    stopifnot(nrow(d) == length(lines))
    d[, time := round(as.numeric(event_timestamp) * 1000)]
    d[, event_timestamp := NULL]
    d <- rbindlist(list(carry, d))
    tail_start <- tail(which(d$journey_steps_until_end == 1L), 1L)
    stopifnot(length(tail_start) == 1L)
    carry <- d[tail_start:.N]
    process(d[seq_len(tail_start - 1L)])
  }
  process(carry)
  invisible(NULL)
}

read_window_histories <- function(path, windows, cutoff) {
  main <- alternative <- audits <- list()
  process <- function(d) {
    if (!nrow(d)) return()
    i <- length(audits) + 1L
    audits[[i]] <<- audit_block(d)
    main[i] <<- list(window_records(d, windows, cutoff))
    alternative[i] <<- list(window_records(d, windows, cutoff, all_events = TRUE))
    if (i %% 20L == 0L) message(i, " blocks checked against selected windows")
  }
  visit_window_blocks(path, process)
  list(records = rbindlist(main), all_events = rbindlist(alternative), audit = combine_audits(audits))
}
