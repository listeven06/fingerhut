# Run from the project root after prepare_comparisons.R.
source("source-code/window_histories.R")
library(Matrix)
setDTthreads(3L)
profiles <- c("w", "prior_catalog", "prior_promotion")
group_key <- c(profiles, "activity_group")
arm_key <- c(group_key, "offered")
main_groups <- c("recent", "lapsed")

as_arms <- function(cells) {
  rbindlist(lapply(c(FALSE, TRUE), function(exposure) {
    arm <- if (exposure) "offered" else "not_offered"
    data.table(w = as.numeric(cells$utc_window_start) * 1000,
               prior_catalog = cells$prior_catalog, prior_promotion = cells$prior_promotion,
               activity_group = cells$activity_group, offered = exposure, n = as.numeric(cells[[arm]]),
               shipped = cells[[paste0(arm, "_shipped_after_window")]],
               closed = cells[[paste0(arm, "_no_shipment_closed")]],
               ongoing = cells[[paste0(arm, "_ongoing")]],
               same_window = cells[[paste0(arm, "_shipment_in_window")]])
  }))
}

supported_arms <- function(arms, groups, minimum) {
  adequate <- arms[activity_group %in% groups, .(pass = .N == 2L && all(shipped + closed >= minimum)),
                   by = group_key][pass == TRUE]
  common <- adequate[, .N, by = profiles][N == length(groups)]
  arms[activity_group %in% groups][common[, ..profiles], on = profiles, nomatch = NULL]
}

# Lecture 4 vignette, section 5: predict under each offer status and average.
# With discrete covariates, a separate mean for each observed cell fits the
# conditional risk directly. Use the same pooled opportunity distribution.
standardize <- function(arms) {
  weights <- arms[, .(population = sum(n)), by = profiles]
  dat <- weights[arms, on = profiles]
  stopifnot(all(dat$shipped + dat$closed > 0L))
  rates <- dat[, .(risk = weighted.mean(shipped / (shipped + closed), population),
                    crude = sum(shipped) / sum(shipped + closed)), by = .(activity_group, offered)]
  result <- dcast(rates, activity_group ~ offered, value.var = c("risk", "crude"))
  result[, lift := 100 * (risk_TRUE - risk_FALSE)]
  result[]
}

gap <- function(est) est[activity_group == "lapsed", lift] - est[activity_group == "recent", lift]

count_records <- function(d) {
  d[, .(n = as.numeric(.N), shipped = sum(status == "shipped_after_window"),
        closed = sum(status == "no_shipment_closed"), ongoing = sum(status == "ongoing"),
        same_window = sum(status == "shipment_in_window")), by = arm_key]
}

# Lecture 4 vignette, pp. 3-4: basic bootstrap interval. Draw customers
# with replacement, keeping all their contributions together across arms,
# windows and accounts. Refit the cell means and target weights on each draw.
customer_intervals <- function(records, arms, B = 499L) {
  d <- records[arms[, ..arm_key], on = arm_key, nomatch = NULL]
  layout <- unique(arms[, ..arm_key])
  setorderv(layout, arm_key)
  layout[, arm_id := .I]
  d <- layout[d, on = arm_key]
  status <- match(d$status, c("shipped_after_window", "no_shipment_closed", "ongoing", "shipment_in_window"))
  customer <- match(d$customer_id, unique(d$customer_id))
  n_customers <- max(customer)
  n_arms <- nrow(layout)
  # Each column contains one customer's counts. Multiplication sums the
  # history columns with their resampling multiplicities.
  counts <- sparseMatrix(i = d$arm_id + (status - 1L) * n_arms, j = customer, x = 1,
                         dims = c(4L * n_arms, n_customers))
  evaluate <- function(totals) {
    m <- matrix(totals, nrow = n_arms)
    fit <- standardize(layout[, .(w, prior_catalog, prior_promotion, activity_group, offered,
                                  n = rowSums(m), shipped = m[, 1L], closed = m[, 2L])])
    c(recent = fit[activity_group == "recent", lift], lapsed = fit[activity_group == "lapsed", lift],
      gap = gap(fit))
  }
  point <- evaluate(Matrix::rowSums(counts))
  set.seed(420L)
  boot <- replicate(B, {
    frequency <- tabulate(sample.int(n_customers, n_customers, replace = TRUE), n_customers)
    evaluate(as.numeric(counts %*% frequency))
  })
  endpoints <- apply(boot, 1, quantile, probs = c(.975, .025))
  limits <- -sweep(endpoints, 2L, 2 * point, "-")
  # Rows are endpoints, columns are named contrasts.
  list(point = point, lo = limits[1L, ], hi = limits[2L, ], customers = n_customers)
}

# Lecture 10 vignette, section 1.2. Hide the prior-promotion flag and
# benchmark its associations within the windows/catalog histories in which
# both flag values have support. Pool the same remaining history in all arms.
promotion_benchmark <- function(main) {
  remaining <- c("w", "prior_catalog")
  complete <- main[, .(levels = uniqueN(prior_promotion)), by = remaining][levels == 2L]
  d <- main[complete, on = remaining]
  d[, weight := sum(n), by = remaining]
  q <- d[, .(prob = sum(n * prior_promotion) / sum(n), wt = first(weight)),
         by = c(remaining, "activity_group", "offered")]
  q <- q[, .(prob = weighted.mean(prob, wt)), by = .(activity_group, offered)]
  exposures <- dcast(q, activity_group ~ offered, value.var = "prob")
  exposures[, exposure_rr := pmax(`TRUE` / `FALSE`, (1 - `TRUE`) / (1 - `FALSE`))]
  y <- d[, .(risk = weighted.mean(shipped / (shipped + closed), weight)),
         by = .(activity_group, offered, prior_promotion)]
  risks <- dcast(y, activity_group + offered ~ prior_promotion, value.var = "risk")
  strengths <- risks[, .(outcome_rr = max(`TRUE` / `FALSE`, `FALSE` / `TRUE`)), by = activity_group]
  list(estimates = strengths[exposures[, .(activity_group, exposure_rr)], on = "activity_group"],
       windows = uniqueN(d$w))
}

summarize_screen <- function(arms, minimum) {
  fit <- supported_arms(arms, main_groups, minimum)
  adequate <- arms[activity_group %in% main_groups,
                   .(pass = all(shipped + closed >= minimum)), by = group_key][pass == TRUE]
  loose <- adequate[, .(groups = uniqueN(activity_group)), by = w][groups == 2L]
  data.table(minimum, loose = nrow(loose), windows = uniqueN(fit$w),
             profiles = uniqueN(fit, by = profiles), gap = gap(standardize(fit)))
}

# Partition the one-per-arm estimate using the same pooled opportunity weights.
support_contributions <- function(arms) {
  retained <- supported_arms(arms, main_groups, 1L)
  retained[, minimum := min(shipped + closed), by = profiles]
  retained[, band := cut(minimum, c(0, 4, 19, Inf), labels = c("1--4", "5--19", "20+"))]
  total <- sum(retained$n)
  result <- retained[, {
    share <- sum(n) / total
    list(profiles_count = uniqueN(.SD, by = profiles), weight = share,
         contribution_pp = share * gap(standardize(.SD)))
  }, by = band]
  stopifnot(isTRUE(all.equal(sum(result$weight), 1)),
            isTRUE(all.equal(sum(result$contribution_pp), gap(standardize(retained)))))
  result[order(band)]
}

run_analysis <- function(cells, index, details) {
  arms <- as_arms(cells)
  stopifnot(all(arms$n == arms$shipped + arms$closed + arms$ongoing + arms$same_window))
  main <- supported_arms(arms, main_groups, 20L)
  # Independent enumeration must reproduce every nonempty arm in the 52
  # selected windows, including the intermediate group and unresolved rows.
  actual <- count_records(details$records)
  expected <- arms[w %in% main$w & n > 0]
  setcolorder(actual, names(expected))
  stopifnot(isTRUE(all.equal(setorderv(actual, arm_key), setorderv(expected, arm_key),
                             check.attributes = FALSE)))
  estimates <- standardize(main)
  intervals <- customer_intervals(details$records, main)
  stopifnot(isTRUE(all.equal(unname(intervals$point), c(estimates[match(main_groups, activity_group), lift],
                                                       gap(estimates)))))
  # Fix the primary profiles for the all-event clock comparison. Re-apply
  # the minimum in the alternative data and report the actual support.
  primary_profiles <- unique(main[, ..profiles])
  alt <- supported_arms(count_records(details$all_events)[primary_profiles, on = profiles, nomatch = NULL],
                        main_groups, 20L)
  middle <- supported_arms(arms, c(main_groups, "in_between"), 20L)
  list(arms = arms, main = main, estimates = estimates, intervals = intervals,
       screens = rbindlist(lapply(c(1L, 5L, 20L), function(k) summarize_screen(arms, k))),
       alt = alt, alt_estimates = standardize(alt), middle = middle, middle_estimates = standardize(middle),
       audit = details$audit, index = index)
}

if (sys.nframe() == 0L) {
  cells <- fread("output/final_dag_comparisons_cells.csv")
  index <- fread("output/export_index.csv", integer64 = "double")
  main <- supported_arms(as_arms(cells), main_groups, 20L)
  details <- read_window_histories("ci420-fingerhut/export-001.csv", sort(unique(main$w)), index$cutoff)
  result <- run_analysis(cells, index, details)
  source("source-code/report_tables.R")
  write_report_tables(result)
}
