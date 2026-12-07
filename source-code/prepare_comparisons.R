library(data.table)

DAY <- 86400000
WINDOW <- 30 * 60000
GROUPS <- c("recent", "in_between", "lapsed")
MIN_AGE <- c(0, 7 * DAY + 1, 30 * DAY)
MAX_AGE <- c(7 * DAY, 30 * DAY - 1, 60 * DAY - 1)
OUTCOMES <- c("shipped_after_window", "no_shipment_closed", "ongoing", "shipment_in_window")
CUSTOMER_ACTIONS <- c(2L, 3L, 4L, 5L, 6L, 9L, 11L, 19L, 23L, 24L)

read_blocks <- function(path, visit, chunk_size = 500000L) {
  connection <- file(path, "rt")
  on.exit(close(connection))
  header <- readLines(connection, n = 1L)
  selected <- c("customer_id", "account_id", "ed_id", "event_timestamp")

  repeat {
    lines <- readLines(connection, n = chunk_size, warn = FALSE)
    if (!length(lines)) break
    block <- fread(text = paste(c(header, lines), collapse = "\n"), header = TRUE,
                   select = selected,
                   colClasses = c(event_timestamp = "POSIXct"))
    stopifnot(nrow(block) == length(lines), !anyNA(block$event_timestamp))
    block[, time := round(as.numeric(event_timestamp) * 1000)]
    block[, event_timestamp := NULL]
    visit(block)
  }
}

# Index all observed promotion windows and find the end of the export.
inventory <- function(path) {
  windows <- numeric()
  cutoff <- -Inf
  rows <- 0L

  read_blocks(path, function(block) {
    rows <<- rows + nrow(block)
    windows <<- union(windows, unique(block[ed_id == 1L, floor(time / WINDOW) * WINDOW]))
    cutoff <<- max(cutoff, block$time)
    if (rows %% 10000000L == 0L) message(format(rows, big.mark = ","), " event rows indexed")
  })
  list(windows = sort(windows), cutoff = cutoff)
}

last_row <- function(flag) {
  cummax(ifelse(flag, seq_along(flag), 0L))
}

window_counts <- function(lower, upper, profile, windows) {
  n_windows <- length(windows)
  edges <- n_windows + 1L
  offsets <- (profile - 1L) * edges
  first <- offsets + findInterval(lower - 1, windows) + 1L
  after_last <- offsets + findInterval(upper, windows) + 1L
  # Add at the first eligible window and subtract just after the last.
  # The cumulative sum counts all windows without expanding each journey.
  deltas <- tabulate(first, 4L * edges) - tabulate(after_last, 4L * edges)
  apply(matrix(deltas, nrow = edges), 2L, cumsum)[seq_len(n_windows), , drop = FALSE]
}

# Count opportunities from complete customer-account histories.
count_block <- function(block, windows, cutoff, eligible_counts, offered_counts) {
  if (!nrow(block)) return(list(eligible = eligible_counts, offered = offered_counts))

  n <- nrow(block)
  time <- block$time
  event <- block$ed_id
  pair <- rleid(block$customer_id, block$account_id)
  new_pair <- !duplicated(pair)
  stopifnot(all(new_pair[-1L] | diff(time) >= 0))

  # Promotions update the outreach history without resetting inactivity.
  resets_clock <- event != 1L
  clock <- last_row(resets_clock)
  clock_row <- pmax(clock, 1L)
  previous_clock <- shift(clock, fill = 0L)
  previous_clock_row <- pmax(previous_clock, 1L)
  new_journey <- new_pair | (resets_clock & (
    previous_clock < last_row(new_pair) |
      time - time[previous_clock_row] >= 60 * DAY |
      event[previous_clock_row] == 28L
  ))
  journey_start <- last_row(new_journey)
  approval <- last_row(event %in% c(12L, 15L))
  action <- last_row(event %in% CUSTOMER_ACTIONS)
  terminal <- last_row(event %in% c(7L, 18L, 28L, 29L))

  history <- which(approval >= journey_start & action >= journey_start & terminal < journey_start)
  if (!length(history)) return(list(eligible = eligible_counts, offered = offered_counts))

  after_approval <- function(event_codes) {
    preceding <- last_row(event %in% event_codes)[history]
    preceding > approval[history] & time[pmax(preceding, 1L)] > time[approval[history]]
  }
  profile <- 1L + 2L * after_approval(c(20L, 21L)) + after_approval(1L)

  next_event <- shift(time, type = "lead", fill = tail(windows, 1L))
  next_event[shift(new_pair, type = "lead", fill = TRUE)] <- tail(windows, 1L)
  interval_end <- pmin(next_event[history], time[clock_row[history]] + 60 * DAY - 1)
  last_action <- time[action[history]]

  # Assign the eventual shipment status from the same reconstructed journey.
  starts <- which(new_journey)
  ends <- c(starts[-1L] - 1L, n)
  final_clock <- clock[ends]
  final_row <- pmax(final_clock, 1L)
  shipped <- final_clock >= starts & event[final_row] == 28L
  episode <- cumsum(new_journey)[history]
  ship_window <- ifelse(shipped, floor(time[final_row] / WINDOW) * WINDOW, -1)[episode]
  closed <- (final_clock >= starts & time[final_row] + 60 * DAY <= cutoff)[episode]

  # Recover the last history row strictly before each recorded offer window.
  promo <- which(event == 1L & clock >= journey_start & event[clock_row] != 28L &
                   time - time[clock_row] < 60 * DAY)
  offer_window <- floor(time[promo] / WINDOW) * WINDOW
  offers <- data.table(pair = pair[promo], lookup_time = offer_window - 1)
  timeline <- data.table(pair, time, row = seq_len(n))
  baseline <- timeline[offers, on = .(pair, time = lookup_time), roll = Inf, mult = "last", row]
  exposed <- match(baseline, history)
  linked <- !is.na(exposed) & journey_start[pmax(baseline, 1L)] == journey_start[promo]
  unique_offers <- !duplicated(offers[linked])
  exposed <- exposed[linked][unique_offers]
  offer_window <- offer_window[linked][unique_offers]
  offer_index <- match(offer_window, windows)
  stopifnot(!anyNA(offer_index))

  n_windows <- length(windows)
  for (group in seq_along(GROUPS)) {
    lower <- pmax(time[history] + 1, last_action + MIN_AGE[group])
    upper <- pmin(interval_end, last_action + MAX_AGE[group])
    ranges <- list(
      list(valid = ship_window >= 0, start = lower, end = pmin(upper, ship_window - 1)),
      list(valid = ship_window < 0 & closed, start = lower, end = upper),
      list(valid = ship_window < 0 & !closed, start = lower, end = upper),
      list(valid = ship_window >= 0, start = pmax(lower, ship_window), end = pmin(upper, ship_window))
    )
    for (status in seq_along(ranges)) {
      period <- ranges[[status]]
      valid <- period$valid & period$start <= period$end
      eligible_counts[, , status, group] <- eligible_counts[, , status, group] +
        window_counts(period$start[valid], period$end[valid], profile[valid], windows)

      treated <- valid[exposed] & offer_window >= period$start[exposed] &
        offer_window <= period$end[exposed]
      bin <- (profile[exposed[treated]] - 1L) * n_windows + offer_index[treated]
      offered_counts[, , status, group] <- offered_counts[, , status, group] +
        matrix(tabulate(bin, 4L * n_windows), nrow = n_windows)
    }
  }
  list(eligible = eligible_counts, offered = offered_counts)
}

scan_export <- function(path, windows, cutoff) {
  dims <- c(length(windows), 4L, length(OUTCOMES), length(GROUPS))
  counts <- list(eligible = array(0, dims), offered = array(0, dims))
  carry <- NULL
  rows <- 0L

  read_blocks(path, function(block) {
    rows <<- rows + nrow(block)
    block <- rbindlist(list(carry, block))
    last <- block[.N]
    trailing <- block$customer_id == last$customer_id & block$account_id == last$account_id
    carry <<- block[trailing]
    counts <<- count_block(block[!trailing], windows, cutoff, counts$eligible, counts$offered)
    if (rows %% 10000000L == 0L) message(format(rows, big.mark = ","), " event rows screened")
  })
  counts <- count_block(carry, windows, cutoff, counts$eligible, counts$offered)
  stopifnot(all(counts$eligible >= counts$offered))
  message(format(rows, big.mark = ","), " event rows screened")
  counts
}

make_cells <- function(counts, windows) {
  offered <- counts$offered
  unoffered <- counts$eligible - offered
  idx <- which(apply(counts$eligible, c(1L, 2L, 4L), sum) > 0, arr.ind = TRUE)
  cells <- data.table(
    utc_window_start = as.POSIXct(windows[idx[, 1L]] / 1000, origin = "1970-01-01", tz = "UTC"),
    activity_group = GROUPS[idx[, 3L]],
    prior_catalog = idx[, 2L] > 2L,
    prior_promotion = idx[, 2L] %% 2L == 0L
  )

  for (arm in c("offered", "not_offered")) {
    values <- if (arm == "offered") offered else unoffered
    names <- paste(arm, OUTCOMES, sep = "_")
    for (status in seq_along(OUTCOMES)) {
      cells[, (names[status]) := values[cbind(idx[, 1L], idx[, 2L], status, idx[, 3L])]]
    }
    cells[, (arm) := rowSums(.SD), .SDcols = names]
  }
  setcolorder(cells, c("utc_window_start", "activity_group", "prior_catalog", "prior_promotion",
                       "offered", "not_offered"))
  setorder(cells, activity_group, prior_catalog, prior_promotion, utc_window_start)
  cells
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  export <- if (length(args) >= 1L) args[1L] else "ci420-fingerhut/export-001.csv"
  output <- if (length(args) >= 2L) args[2L] else "output"
  index <- inventory(export)
  stopifnot(length(index$windows) > 0L)
  message(length(index$windows), " promotion windows indexed")
  counts <- scan_export(export, index$windows, index$cutoff)
  cells <- make_cells(counts, index$windows)
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  fwrite(cells, file.path(output, "final_dag_comparisons_cells.csv"))
  fwrite(data.table(windows = length(index$windows), cutoff = index$cutoff),
         file.path(output, "export_index.csv"))
}
