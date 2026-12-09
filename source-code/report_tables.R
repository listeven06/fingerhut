# The PDF reads these numbers directly. All percentages are computed from the
# unrounded cell counts. Only the displayed values are rounded.
write_report_tables <- function(r) {
  e <- r$estimates[match(main_groups, activity_group)]
  alt <- r$alt_estimates[match(main_groups, activity_group)]
  it <- r$intervals
  e[, `:=`(lo = unname(it$lo[main_groups]), hi = unname(it$hi[main_groups]),
           risk_ratio = risk_TRUE / risk_FALSE)]
  e[, e_value := risk_ratio + sqrt(risk_ratio * (risk_ratio - 1))]
  summary <- e[, .(contrast = activity_group, risk_no_offer = risk_FALSE, risk_offer = risk_TRUE,
                   crude_no_offer = crude_FALSE, crude_offer = crude_TRUE, difference_pp = lift,
                   lower_95_pp = lo, upper_95_pp = hi, risk_ratio, e_value)]
  interaction <- data.table(contrast = "lapsed_minus_recent", difference_pp = unname(it$point["gap"]),
                            lower_95_pp = unname(it$lo["gap"]), upper_95_pp = unname(it$hi["gap"]))
  fwrite(rbindlist(list(summary, interaction), fill = TRUE), "output/promotion_estimates.csv")
  macros <- character()
  add <- function(name, value) {
    macros <<- c(macros, paste0("\\newcommand{\\", name, "}{", value, "}"))
  }
  count <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  num <- function(x) sprintf("%.2f", x)
  signed <- function(x) sprintf("$%+.2f$", x)
  rows <- function(...) {
    columns <- list(...)
    lines <- do.call(paste, c(columns, sep = " & "))
    paste(paste0(lines, " \\\\"), collapse = "\n")
  }
  ci <- function(lo, hi) sprintf("$[%+.2f, %+.2f]$", lo, hi)
  names_long <- c("Recently active", "Lapsed")
  add("ResultRows", rows(names_long, num(100 * e$risk_FALSE), num(100 * e$risk_TRUE),
                         signed(e$lift), ci(e$lo, e$hi)))
  add("GapEstimate", signed(it$point["gap"]))
  add("GapInterval", ci(it$lo["gap"], it$hi["gap"]))
  add("SensitivityRows", rows(names_long, num(e$risk_ratio), num(e$e_value)))
  bench <- promotion_benchmark(r$main)
  add("BenchmarkWindows", bench$windows)
  strengths <- bench$estimates[match(main_groups, activity_group)]
  add("RecentBenchmark", paste(num(strengths$exposure_rr[1]), "and", num(strengths$outcome_rr[1])))
  add("LapsedBenchmark", paste(num(strengths$exposure_rr[2]), "and", num(strengths$outcome_rr[2])))
  add("TieRisk", num(100 * e$risk_FALSE[1] + e$lift[2]))
  b <- e$risk_TRUE[1] / (e$risk_FALSE[1] + e$lift[2] / 100)
  add("BiasFactor", sprintf("%.3f", b))
  add("GapStrength", num(b + sqrt(b * (b - 1))))
  add("CrudeRecent", signed(100 * (e$crude_TRUE[1] - e$crude_FALSE[1])))
  add("CrudeLapsed", signed(100 * (e$crude_TRUE[2] - e$crude_FALSE[2])))
  add("CustomerCount", count(it$customers))
  add("OpportunityCount", count(sum(r$main$n)))
  add("MainWindows", uniqueN(r$main$w))
  add("MainProfiles", uniqueN(r$main, by = profiles))
  add("ClockWindows", uniqueN(r$alt$w))
  add("ClockProfiles", uniqueN(r$alt, by = profiles))
  add("ClockRecent", signed(alt$lift[1]))
  add("ClockLapsed", signed(alt$lift[2]))
  add("ClockGap", signed(gap(alt)))
  add("MidWindows", uniqueN(r$middle$w))
  add("MidProfiles", uniqueN(r$middle, by = profiles))
  three <- r$middle_estimates[match(c("recent", "in_between", "lapsed"), activity_group)]
  add("MiddleResults", paste(signed(three$lift), collapse = ", "))
  add("ScreenRows", with(r$screens, rows(minimum, count(loose), count(windows), count(profiles), signed(gap))))
  bands <- support_contributions(r$arms)
  add("SupportRows", with(bands, rows(as.character(band), count(profiles_count),
                                     num(100 * weight), signed(contribution_pp))))
  counts <- r$main[, .(n = sum(n), shipped = sum(shipped), closed = sum(closed),
                       ongoing = sum(ongoing), ambiguous = sum(same_window)), by = .(activity_group, offered)]
  counts[, activity_group := factor(activity_group, levels = main_groups, labels = names_long)]
  setorder(counts, activity_group, offered)
  add("DenominatorRows", with(counts, rows(activity_group, ifelse(offered, "Yes", "No"), count(n),
                                           count(shipped), count(closed), count(ongoing), count(ambiguous))))
  add("OngoingCount", count(sum(counts$ongoing)))
  a <- r$audit
  stopifnot(a$shipments == a$midnight, sum(counts$ambiguous) == 0L)
  add("EventRows", count(a$rows))
  add("EventCodes", count(a$event_codes))
  add("ExportCustomers", count(a$customers))
  add("ExportPairs", count(a$pairs))
  add("MultiAccounts", count(a$multiple_accounts))
  add("SharedAccounts", count(a$shared_accounts))
  add("DuplicateRows", count(a$repeated))
  add("ShipmentRows", count(a$shipments))
  date <- function(ms) format(as.POSIXct(ms / 1000, origin = "1970-01-01", tz = "UTC"), "%d %b %Y", tz = "UTC")
  add("FirstDate", date(a$first_ms))
  add("LastDate", date(a$last_ms))
  add("FirstWindow", date(min(r$main$w)))
  add("LastWindow", date(max(r$main$w)))
  add("IndexedWindows", count(r$index$windows))
  totals <- r$arms[, .(n = sum(n)), by = .(w, offered)]
  wide <- dcast(totals, w ~ offered, value.var = "n")
  stopifnot(!any(wide[["TRUE"]] > 0 & wide[["FALSE"]] == 0))
  add("EligibleWindows", count(nrow(wide)))
  batch_time <- as.numeric(as.POSIXct("2022-04-12 12:00:00", tz = "UTC")) * 1000
  add("BatchOffered", count(wide[w == batch_time][["TRUE"]]))
  add("BatchUnoffered", count(wide[w == batch_time][["FALSE"]]))
  add("AllOffered", count(sum(wide[["TRUE"]])))
  add("AllUnoffered", count(sum(wide[["FALSE"]])))
  writeLines(macros, "output/report_tables.tex")
}
