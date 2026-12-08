oct <- as.Date("2026-10-01")
nnh <- 69

test_that("the NNH is the paper's published 69 (exact from the model inputs: 69.674)", {
  expect_equal(impact_constants$mort_nnh, 69)
  with(impact_constants, {
    exact <- (1 + mort_peer * (mort_or - 1)) / (mort_peer * (mort_or - 1) * (1 - mort_peer))
    expect_equal(round(exact, 3), 69.674)
  })
})

est <- suppressWarnings(estimate_impacts(fixture_tidy()))
row <- function(code, p = oct) filter(est, org_code == code, period == p)

test_that("only Type 1 rows are estimated, one per provider-month", {
  expect_true(all(est$ae_type == "Type 1 (Major)"))
  expect_equal(nrow(est), 27 + 3 + 27)
  expect_equal(anyDuplicated(est[c("org_code", "period")]), 0)
})

test_that("Type 2/3 admissions are deducted from that provider's waits", {
  expect_equal(row("RAA")$dta_gt4, 400 - 50)       # 50 Type 3 admissions deducted
  expect_equal(row("TOTAL")$dta_gt4, 520 - 200)    # England deducted at national level
})

test_that("the deduction floors at zero", {
  expect_equal(row("RBB")$dta_gt4, 0)               # 150 Type 2 > 120 waits
  expect_equal(row("RBB")$excess_mort, 0)
})

test_that("deaths and beds use the NNH and the whole month's hours", {
  expect_equal(row("RAA")$excess_mort, 350 / nnh)
  expect_equal(row("RAA")$hours_per_period, 31 * 24)
  expect_equal(row("RAA", as.Date("2026-09-01"))$hours_per_period, 30 * 24)
  expect_equal(row("RAA", as.Date("2025-02-01"))$hours_per_period, 28 * 24)
  expect_equal(row("RAA")$excess_beds, 350 * impact_constants$los_hours / (31 * 24))
  expect_equal(row("RAA")$excess_mort_per_adm, 350 / nnh / 1000)  # per Type 1 admission
  expect_equal(row("RAA")$tot_ae_adm, 1000)          # not raised to the waits
})

test_that("trend status depends on volume, then history", {
  expect_equal(row("RBB")$status_arrow, "✖ Low Baseline")        # no waits left after deduction
  expect_equal(row("RAA")$status_arrow, "✖ Insufficient Data")   # 27 months < 48
  expect_true(is.na(row("RAA")$trend_velocity_pct))
})
