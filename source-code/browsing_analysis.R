# From the project root: Rscript source-code/browsing_analysis.R
# Add --resume to reuse the checkpoint from the same export and primary profiles.
source("source-code/promotion_analysis.R")

browsing_checkpoint <- function(arms, cutoff, path) {
  layout <- copy(arms[, ..arm_key])
  setorderv(layout, arm_key)
  layout[, arm := .I]
  windows <- sort(unique(layout$w))
  stopifnot(max(windows) + WINDOW + DAY <= cutoff)
  measure <- function(out, d, episode) {
    out <- out[layout, on = arm_key, nomatch = NULL]
    events <- data.table(episode, time = d$time, code = d$ed_id)
    stops <- events[code %in% c(7L, 18L, 28L), .(stop_at = min(time)), by = episode]
    browses <- events[code == 4L, .(episode, time, stamp = time)]
    out[, follow_start := w + WINDOW]
    first <- browses[out, on = .(episode, time >= follow_start), mult = "first", stamp]
    stop_at <- stops$stop_at[match(out$episode, stops$episode)]
    yes <- !is.na(first) & first < out$follow_start + DAY & (is.na(stop_at) | first < stop_at)
    out[, .(customer_id, arm, browsed = yes)]
  }
  chunks <- list()
  visit_window_blocks(path, function(d) {
    if (nrow(d)) chunks[length(chunks) + 1L] <<- list(window_records(d, windows, cutoff, measure = measure))
  })
  records <- rbindlist(chunks)
  # Keep repeated opportunities together. Save only counts by anonymous column.
  customer <- match(records$customer_id, unique(records$customer_id))
  k <- nrow(layout)
  counts <- sparseMatrix(i = records$arm + k * records$browsed, j = customer, x = 1,
                         dims = c(2L * k, max(customer)))
  list(layout = layout, counts = counts)
}

# Lecture 4 vignette, section 5: estimate a risk per arm, then average using
# each profile's share of opportunities pooled over both groups and offer arms.
browsing_risks <- function(totals, layout) {
  counts <- matrix(totals, ncol = 2L)
  d <- copy(layout)
  d[, n := rowSums(counts)]
  stopifnot(all(d$n > 0))
  d[, risk := counts[, 2L] / n]
  d[, weight := sum(n), by = profiles]
  rates <- d[, .(risk = weighted.mean(risk, weight)), by = .(activity_group, offered)]
  fit <- dcast(rates, activity_group ~ offered, value.var = "risk")
  fit[, lift := 100 * (`TRUE` - `FALSE`)]
  fit[]
}

contrasts <- function(fit) {
  c(recent = fit[activity_group == "recent", lift], lapsed = fit[activity_group == "lapsed", lift],
    gap = gap(fit))
}

main <- supported_arms(as_arms(fread("output/final_dag_comparisons_cells.csv")), main_groups, 20L)
checkpoint <- "output/browsing_counts.rds"
if ("--resume" %in% commandArgs(trailingOnly = TRUE)) {
  saved <- readRDS(checkpoint)
} else {
  cutoff <- fread("output/export_index.csv", integer64 = "double")$cutoff
  saved <- browsing_checkpoint(main, cutoff, "ci420-fingerhut/export-001.csv")
  tmp <- tempfile(tmpdir = dirname(checkpoint))
  saveRDS(saved, tmp)
  stopifnot(file.rename(tmp, checkpoint))
}

totals <- Matrix::rowSums(saved$counts)
cells <- copy(saved$layout)
cells[, c("no", "yes") := as.data.table(matrix(totals, ncol = 2L))]
expected <- main[cells, on = arm_key]
stopifnot(nrow(expected) == nrow(main), all(expected$n == expected$no + expected$yes))
print(cells[, .(n = sum(no + yes), browsed = sum(yes)), by = .(activity_group, offered)])
fit <- browsing_risks(totals, saved$layout)
print(fit)
point <- contrasts(fit)
results <- data.table(contrast = names(point), difference_pp = unname(point))
fwrite(fit, "output/browsing_risks.csv")
fwrite(results, "output/browsing_contrasts.csv")

# Lecture 4 vignette, pp. 3-4. As in the shipment analysis, resample customers,
# refitting all four risks and the pooled weights together in each replicate.
set.seed(420L)
n_customers <- ncol(saved$counts)
boot <- replicate(499L, {
  frequency <- tabulate(sample.int(n_customers, n_customers, replace = TRUE), n_customers)
  contrasts(browsing_risks(as.numeric(saved$counts %*% frequency), saved$layout))
})
limits <- apply(boot, 1L, quantile, probs = c(.975, .025))
results[, lower_pp := 2 * difference_pp - limits[1L, ]]
results[, upper_pp := 2 * difference_pp - limits[2L, ]]
fwrite(results, "output/browsing_contrasts.csv")
print(results)

# Render the report rows directly from the estimates above.
browse_table <- "output/browsing_table.tex"
rows <- merge(fit, results, by.x = "activity_group", by.y = "contrast")
rows <- rows[match(c("recent", "lapsed"), activity_group)]
risk_rows <- with(rows, sprintf("%s & %.2f & %.2f & $%+.2f$ & $[%+.2f, %+.2f]$",
                                c("Recently active", "Lapsed"), 100 * `FALSE`, 100 * `TRUE`,
                                difference_pp, lower_pp, upper_pp))
gap_row <- results[contrast == "gap", sprintf(
  "Lapsed minus recent & & & $%+.2f$ & $[%+.2f, %+.2f]$", difference_pp, lower_pp, upper_pp)]
lines <- paste0(c(risk_rows, gap_row), " \\\\")
writeLines(paste0("\\newcommand{\\BrowsingRows}{", paste(lines, collapse = "\n"), "}"), browse_table)
