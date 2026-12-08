tidy <- fixture_tidy()
est <- suppressWarnings(estimate_impacts(tidy))
failing <- function(...) { r <- run_checks(...); r$check[!r$passed] }
today <- as.Date("2026-12-07")

test_that("consistent data passes every check", {
  expect_length(failing(tidy, est, published = est, today = today), 0)
})

test_that("each kind of problem fails its own check", {
  expect_equal(failing(tidy, filter(est, period != as.Date("2025-06-01")), est, today), c("no missing months", "rows not fewer than published"))
  expect_equal(failing(tidy, bind_rows(est, est[1, ]), est, today), "one row per provider-month")
  expect_equal(failing(tidy, filter(est, period < max(period)), est, today),
               c("latest month not older than published", "rows not fewer than published"))
  expect_equal(failing(mutate(tidy, dta_gt12 = if_else(org_code == "RAA" & period == max(period), dta_gt12 + 1, dta_gt12)), est, est, today),
               "England total = sum of providers (source)")
  expect_equal(failing(tidy, mutate(est, excess_mort = -excess_mort), est, today), "estimates present and non-negative")
  expect_equal(failing(tidy, est, NULL, today), "compared with published data")
  expect_equal(failing(tidy, est, est, as.Date("2027-06-01")), "latest month is recent")
})
