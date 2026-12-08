test_that("financial years run to the one containing today", {
  expect_equal(financial_years(as.Date("2027-03-31")), 2020:2026)
  expect_equal(financial_years(as.Date("2027-04-01")), 2020:2027)
  expect_match(nhse_ae_page_url(2026), "ae-attendances-and-emergency-admissions-2026-27/$")
  expect_match(nhse_ae_page_url(2029), "2029-30/$")
})

test_that("a provider appearing twice in a month stops the run", {
  d <- bind_rows(raw_row(as.Date("2026-10-01"), "RAA", "A") %>% mutate(url = "x/original.csv"),
                 raw_row(as.Date("2026-10-01"), "RAA", "A") %>% mutate(url = "x/revised.csv"))
  expect_error(check_one_row_per_org_month(d), "original.csv, revised.csv")
})

tidy <- fixture_tidy()

test_that("each raw row becomes one row per A&E type", {
  expect_equal(nrow(tidy), 3 * (27 + 3 + 27))
  expect_setequal(unique(tidy$ae_type), c("Type 1 (Major)", "Type 2 (Specialist)", "Type 3 (Minor/Other)"))
  expect_equal(range(tidy$period), range(fixture_months))
})

test_that("a renamed provider keeps one name: its latest", {
  expect_equal(unique(tidy$org[tidy$org_code == "RAA"]), "New Name NHS Trust")
  expect_equal(unique(tidy$org[tidy$org_code == "TOTAL"]), "Total")
})

test_that("two codes sharing a name get the code added", {
  raw <- bind_rows(raw_row(as.Date("2026-09-01"), "X1", "SAME WALK IN CENTRE"),
                   raw_row(as.Date("2026-10-01"), "X2", "SAME WALK IN CENTRE"))
  t <- suppressMessages(tidy_ae_data(raw, tibble(org_code = c("X1", "X2"), icb_code = "", icb_name = ""), fixture_clusters))
  expect_setequal(unique(t$org), c("Same Walk in Centre (X1)", "Same Walk in Centre (X2)"))
})

test_that("display names use the curated spelling, else the capitalisation rule", {
  expect_equal(display_org_name("EAST BERKS PRIMARY CARE OOH(WAM)"), "East Berks Primary Care OOH (WAM)")
  expect_equal(display_org_name("NEW TOWN AND DISTRICT NHS FOUNDATION TRUST"), "New Town and District NHS Foundation Trust")
})
