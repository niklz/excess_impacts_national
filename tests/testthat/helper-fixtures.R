# Raw NHS England rows, in the published column names.
raw_row <- function(period, code, name, parent = "NHS ENGLAND NORTH WEST", t1 = 0, t2 = 0, t3 = 0, d412 = 0, d12 = 0) {
  tibble(
    Period = paste0("MSitAE-", toupper(format(period, "%B-%Y"))),
    `Org Code` = code, `Parent Org` = parent, `Org name` = name,
    `Patients who have waited 4-12 hs from DTA to admission` = d412,
    `Patients who have waited 12+ hrs from DTA to admission` = d12,
    `Emergency admissions via A&E - Type 1` = t1,
    `Emergency admissions via A&E - Type 2` = t2,
    `Emergency admissions via A&E - Other A&E department` = t3
  )
}

# 27 months to October 2026. Provider A (RAA): 1,000 Type 1 and 50 Type 3
# admissions, 300 + 100 waits over 4h each month, renamed in the last month.
# Provider B (RBB): last 3 months only, 150 Type 2 admissions against 120
# waits, so the deduction floors it at zero. TOTAL is the sum, as in the source.
fixture_months <- seq(as.Date("2024-08-01"), as.Date("2026-10-01"), by = "month")

fixture_raw <- function() {
  a <- map_dfr(fixture_months, \(p) raw_row(p, "RAA",
    if (p == max(fixture_months)) "NEW NAME NHS TRUST" else "OLD NAME NHS TRUST",
    t1 = 1000, t3 = 50, d412 = 300, d12 = 100))
  b <- map_dfr(tail(fixture_months, 3), \(p) raw_row(p, "RBB", "SMALL NHS TRUST", t1 = 200, t2 = 150, d412 = 100, d12 = 20))
  providers <- bind_rows(a, b)
  total <- providers %>%
    group_by(Period) %>%
    summarise(across(where(is.numeric), sum), .groups = "drop") %>%
    mutate(`Org Code` = "TOTAL", `Parent Org` = "TOTAL", `Org name` = "TOTAL")
  bind_rows(providers, total)
}

fixture_icb <- tibble(org_code = c("RAA", "RBB", "TOTAL"), icb_code = c("QOP", "QOP", ""),
                      icb_name = c("Greater Manchester ICB", "Greater Manchester ICB", ""))
fixture_clusters <- tibble(icb = "Greater Manchester ICB", cluster = NA_character_)

fixture_tidy <- function() {
  suppressMessages(tidy_ae_data(fixture_raw(), fixture_icb, fixture_clusters))
}
