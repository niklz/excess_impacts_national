test_that("Sen's slope is the median pairwise slope, robust to an outlier", {
  expect_equal(sen_slope(c(0, 1, 2, 3)), 1)
  expect_equal(sen_slope(c(0, 1, 2, 100, 4)), 1)
  expect_equal(sen_slope(c(5, 5, 5)), 0)
})

test_that("Mann-Kendall detects monotonic series and not flat ones", {
  up <- mann_kendall(1:12)
  expect_equal(up$tau, 1)
  expect_lt(up$p_val, 0.001)
  expect_equal(mann_kendall(rep(2, 12)), list(p_val = 1, tau = 0))
  expect_equal(mann_kendall(c(1, NA, 3)), list(p_val = 1, tau = 0))
})

# 60 months of synthetic providers with 1,000 Type 1 admissions a month, so
# the rate per 1,000 equals excess_mort.
months <- seq(as.Date("2021-11-01"), as.Date("2026-10-01"), by = "month")
season <- 0.15 * sin(2 * pi * seq_along(months) / 12)
synthetic <- function(code, rate, waiters = 100, keep = seq_along(months)) {
  tibble(org_code = code, period = months, tot_ae_adm = 1000, excess_mort = rate, dta_gt4 = waiters)[keep, ]
}
set.seed(1)
noise <- \() rnorm(length(months), 0, 0.01)
last12 <- c(rep(0, 48), 1:12)
input <- bind_rows(
  synthetic("GROW", 1 + season + 0.04 * last12 + noise()),   # +4% a month for the last year
  synthetic("FALL", 1 + season - 0.04 * last12 + noise()),
  synthetic("FLAT", 1 + season + noise()),                   # seasonal only
  synthetic("NOISY", 1 + season + rnorm(length(months), 0, 0.4)),  # noise ~40% of the rate
  synthetic("SMALL", 1 + season + 0.04 * last12, waiters = 10),
  synthetic("SHORT", 1 + season + 0.04 * last12, keep = 31:60)
)
status <- suppressWarnings(classify_trends(input)) %>% select(org_code, status_arrow, trend_velocity_pct) %>%
  { setNames(.$status_arrow, .$org_code) }

test_that("each synthetic provider gets the expected arrow", {
  expect_equal(status[["GROW"]], "▲ Growth")
  expect_equal(status[["FALL"]], "▼ Decline")
  expect_equal(status[["FLAT"]], "■ Stable")        # seasonality alone is not a trend
  expect_equal(status[["NOISY"]], "≁ High Volatility")
  expect_equal(status[["SMALL"]], "✖ Low Baseline")
  expect_equal(status[["SHORT"]], "✖ Insufficient Data")
})

test_that("the rate, not the count, drives the arrow", {
  # A merger doubles admissions and deaths together: the rate is flat.
  merged <- synthetic("MERGE", 1 + season + noise()) %>%
    mutate(tot_ae_adm = if_else(row_number() > 54, 2000, 1000),
           excess_mort = if_else(row_number() > 54, 2 * excess_mort, excess_mort))
  expect_equal(suppressWarnings(classify_trends(merged))$status_arrow, "■ Stable")
})
