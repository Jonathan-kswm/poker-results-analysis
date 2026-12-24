# Tests for markupCash() and markupCashFromStats(). Base R only.
# Run from the project root: Rscript tests/test_markup_cash.R
source("code/app/markup.R")

failures <- 0
check <- function(name, ok, detail = "") {
  ok <- isTRUE(ok)
  if (!ok) failures <<- failures + 1
  cat(if (ok) "PASS" else "FAIL", " ", name, if (nzchar(detail)) paste0("  [", detail, "]"), "\n", sep = "")
}
near <- function(name, actual, expected, tol = 1e-9) {
  check(name, isTRUE(all.equal(unname(actual), expected, tolerance = tol)),
        paste("got", paste(signif(actual, 7), collapse = ", ")))
}
# Message from the first error or warning, or "" if there was none
signalled <- function(expr, class) {
  tryCatch({ expr; "" }, condition = function(e) if (inherits(e, class)) conditionMessage(e) else "")
}
fails <- function(name, expr, pattern) {
  msg <- signalled(expr, "error")
  check(name, grepl(pattern, msg, fixed = TRUE), msg)
}
warns <- function(name, expr, pattern) {
  msg <- signalled(expr, "warning")
  check(name, grepl(pattern, msg, fixed = TRUE), msg)
}

cat("-- Worked example --\n")
r <- markupCashFromStats(mu = 1, sigma = 8, total_hours = 200, deal_hours = 40, total_stake = 200)
near("se = 0.566 (3 dp)", round(r$se, 3), 0.566)
near("breakeven_markup = 1.20", r$breakeven_markup, 1.2)
near("shared_markup = 1.10", r$shared_markup, 1.1)
# 1 + (1 - 0.565685) * 40 / 200 = 1.086863, which rounds to 1.087 (1.086 is truncated)
near("careful_markup = 1.087 (3 dp)", round(r$careful_markup, 3), 1.087)
near("investor_price", r$investor_price, c(120, 110, 100 * (1 + (1 - 8 / sqrt(200)) * 0.2)))

cat("-- Sessions of different lengths (expected values worked by hand) --\n")
s <- data.frame(profit = c(10, -5, 20), hours = c(2, 1, 5))
r <- markupCash(s, deal_hours = 10, total_stake = 100, investor_share = 0.4, edge_split = 0.25)
near("mu = 25 / 8", r$mu, 3.125)
near("sigma = sqrt(25.625)", r$sigma, sqrt(25.625))
near("se", r$se, sqrt(25.625 / 8))
near("breakeven_markup", r$breakeven_markup, 1.3125)
near("shared_markup", r$shared_markup, 1.078125)
near("careful_markup", r$careful_markup, 1 + (3.125 - sqrt(25.625 / 8)) / 10)
near("investor_price", r$investor_price, 40 * c(1.3125, 1.078125, 1 + (3.125 - sqrt(25.625 / 8)) / 10))
near("n_sessions and total_hours", c(r$n_sessions, r$total_hours), c(3, 8))
check("matches markupCashFromStats()",
      identical(r[names(r) != "n_sessions"],
                markupCashFromStats(r$mu, r$sigma, 8, 10, 100, 0.4, 0.25)))
check("no warning for a clear edge", signalled(markupCash(s, 10, 100), "warning") == "")

cat("-- Limits that are allowed --\n")
near("edge_split 0 gives shared 1", markupCash(s, 10, 100, edge_split = 0)$shared_markup, 1)
near("edge_split 1 gives breakeven", markupCash(s, 10, 100, edge_split = 1)$shared_markup, 1.3125)
near("investor_share 0 costs nothing", markupCash(s, 10, 100, investor_share = 0)$investor_price, c(0, 0, 0))

cat("-- Errors --\n")
fails("not a data frame", markupCash(list(profit = 1, hours = 1), 10, 100), "must be a data frame")
fails("missing profit", markupCash(s["hours"], 10, 100), "missing column(s): profit")
fails("missing hours", markupCash(s["profit"], 10, 100), "missing column(s): hours")
fails("no rows", markupCash(s[0, ], 10, 100), "no rows")
fails("NA profit", markupCash(data.frame(profit = c(1, NA), hours = 1), 10, 100), "NA values")
fails("NA hours", markupCash(data.frame(profit = 1, hours = c(1, NA)), 10, 100), "NA values")
fails("text profit", markupCash(data.frame(profit = "a", hours = 1), 10, 100), "finite numbers")
fails("zero hours", markupCash(data.frame(profit = 1, hours = c(1, 0)), 10, 100), "more than 0")
fails("negative hours", markupCash(data.frame(profit = 1, hours = c(5, -1)), 10, 100), "more than 0")
fails("deal_hours 0", markupCash(s, 0, 100), "deal_hours must be more than 0")
fails("deal_hours NA", markupCash(s, NA, 100), "deal_hours must be a single number")
fails("total_stake 0", markupCash(s, 10, 0), "total_stake must be more than 0")
fails("investor_share below 0", markupCash(s, 10, 100, investor_share = -0.1), "investor_share must be from 0 to 1")
fails("investor_share above 1", markupCash(s, 10, 100, investor_share = 1.1), "investor_share must be from 0 to 1")
fails("edge_split below 0", markupCash(s, 10, 100, edge_split = -0.1), "edge_split must be from 0 to 1")
fails("edge_split above 1", markupCash(s, 10, 100, edge_split = 1.1), "edge_split must be from 0 to 1")
fails("negative sigma", markupCashFromStats(1, -1, 200, 40, 200), "sigma must be at least 0")
fails("total_hours 0", markupCashFromStats(1, 8, 0, 40, 200), "total_hours must be more than 0")

cat("-- Warnings --\n")
warns("mu below 0", markupCash(data.frame(profit = c(-10, 5), hours = c(2, 3)), 10, 100), "mu is 0 or less")
warns("mu exactly 0", markupCashFromStats(0, 8, 200, 40, 200), "mu is 0 or less")
warns("careful_markup below 1", markupCashFromStats(0.1, 8, 200, 40, 200), "careful_markup is below 1")

cat("\n", if (failures == 0) "All tests passed" else paste(failures, "test(s) failed"), "\n", sep = "")
if (failures > 0) quit(status = 1)
