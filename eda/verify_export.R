# Full-export checks accumulated over complete customer-account histories.
audit_block <- function(d) {
  pair_start <- !duplicated(d, by = c("customer_id", "account_id"))
  step <- d$journey_steps_until_end
  stopifnot(!anyNA(d), all(step[pair_start] == 1L),
            all(diff(step)[!pair_start[-1L]] == 1L),
            all(diff(d$time)[!pair_start[-1L]] >= 0))
  shipments <- d[ed_id == 28L, time]
  list(pairs = d[pair_start, .(customer_id, account_id)],
       labels = unique(d[, .(ed_id, event_name)]),
       rows = nrow(d), first = min(d$time), last = max(d$time),
       repeated = sum(duplicated(d, by = c("customer_id", "account_id", "ed_id", "event_name", "time"))),
       shipments = length(shipments), midnight = sum(shipments %% DAY == 0))
}

combine_audits <- function(blocks) {
  pairs <- rbindlist(lapply(blocks, "[[", "pairs"))
  labels <- unique(rbindlist(lapply(blocks, "[[", "labels")))
  stopifnot(!anyDuplicated(pairs), !anyDuplicated(labels$ed_id),
            labels[ed_id == 1L, event_name] == "promotion_created")
  totals <- function(name) sum(vapply(blocks, "[[", numeric(1), name))
  data.table(rows = totals("rows"), customers = uniqueN(pairs$customer_id),
             accounts = uniqueN(pairs$account_id), pairs = nrow(pairs),
             multiple_accounts = pairs[, .N, by = customer_id][N > 1, .N],
             shared_accounts = pairs[, .N, by = account_id][N > 1, .N],
             first_ms = min(vapply(blocks, "[[", numeric(1), "first")),
             last_ms = max(vapply(blocks, "[[", numeric(1), "last")),
             repeated = totals("repeated"), shipments = totals("shipments"),
             midnight = totals("midnight"), event_codes = nrow(labels))
}
