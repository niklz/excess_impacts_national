# Stage 3: checks before publishing. run_checks() returns one row per check;
# a failed "fail" check stops --publish, a failed "warn" check is only logged.
# The results are recorded in the run metadata either way.

expected_columns <- c(
  "period", "parent_org", "org", "org_code", "ae_type", "tot_ae_adm", "dta_4_12", "dta_gt12",
  "icb_code", "icb_name", "cluster", "dta_gt4", "hours_per_period", "excess_mort", "excess_beds",
  "excess_mort_per_adm", "excess_beds_per_adm", "trend_velocity_pct", "mk_p_val", "mk_q_val", "mk_tau",
  "is_highly_volatile", "status_arrow"
)

# The dataset currently published on GitHub, or NULL if it can't be read.
read_published <- function(owner = "niklz", repo = "excess_impacts_national",
                           branch = Sys.getenv("PUBLISH_BRANCH", "main")) {
  url <- sprintf("https://raw.githubusercontent.com/%s/%s/%s/data/ae_impacts.csv", owner, repo, branch)
  tryCatch(read_csv(url, show_col_types = FALSE, progress = FALSE), error = \(e) NULL)
}

run_checks <- function(ae_data_sum, ae_impacts, published = NULL, today = Sys.Date()) {
  check <- function(name, severity, passed, detail) {
    tibble(check = name, severity = severity, passed = isTRUE(passed), detail = detail)
  }
  months <- sort(unique(ae_impacts$period))
  month_index <- year(months) * 12 + month(months)
  dup <- ae_impacts %>% count(org_code, period) %>% filter(n > 1)

  source_totals <- ae_data_sum %>%
    mutate(is_total = org_code == "TOTAL") %>%
    group_by(period, ae_type, is_total) %>%
    summarise(across(c(tot_ae_adm, dta_4_12, dta_gt12), \(x) sum(x, na.rm = TRUE)), .groups = "drop") %>%
    pivot_wider(names_from = is_total, values_from = c(tot_ae_adm, dta_4_12, dta_gt12))
  total_mismatch <- source_totals %>%
    filter(is.na(tot_ae_adm_TRUE) | tot_ae_adm_TRUE != tot_ae_adm_FALSE |
             dta_4_12_TRUE != dta_4_12_FALSE | dta_gt12_TRUE != dta_gt12_FALSE)

  key_cols <- c("tot_ae_adm", "dta_gt4", "excess_mort", "excess_beds")
  key_values <- as.matrix(select(ae_impacts, any_of(key_cols)))
  bad_values <- sum(!is.finite(key_values) | key_values < 0) +
    nrow(ae_impacts) * sum(!key_cols %in% names(ae_impacts))

  out <- bind_rows(
    check("columns", "fail", identical(names(ae_impacts), expected_columns),
          paste("columns:", paste(names(ae_impacts), collapse = ", "))),
    check("one row per provider-month", "fail", nrow(dup) == 0,
          sprintf("%d duplicated provider-months", nrow(dup))),
    check("no missing months", "fail", length(months) > 0 && all(diff(month_index) == 1),
          sprintf("%d months, %s to %s", length(months), min(months), max(months))),
    check("England total = sum of providers (source)", "fail", nrow(total_mismatch) == 0,
          sprintf("%d month/type combinations differ", nrow(total_mismatch))),
    check("estimates present and non-negative", "fail", bad_values == 0,
          sprintf("%d missing, infinite or negative values", bad_values)),
    check("latest month is recent", "warn", as.numeric(today - max(months)) <= 100,
          sprintf("latest month %s, %d days before %s", max(months), as.numeric(today - max(months)), today))
  )

  if (is.null(published)) {
    return(bind_rows(out, check("compared with published data", "fail", FALSE,
                                "published dataset could not be read")))
  }
  prev_latest <- max(published$period)
  prev_n <- sum(published$period == prev_latest)
  now_n <- sum(ae_impacts$period == max(months))
  bind_rows(
    out,
    check("latest month not older than published", "fail", max(months) >= prev_latest,
          sprintf("latest month %s; published %s", max(months), prev_latest)),
    check("providers in latest month close to published", "fail", now_n >= 0.9 * prev_n,
          sprintf("%d providers in %s; published had %d in %s", now_n, max(months), prev_n, prev_latest)),
    check("rows not fewer than published", "fail", nrow(ae_impacts) >= 0.98 * nrow(published),
          sprintf("%d rows; published %d", nrow(ae_impacts), nrow(published)))
  )
}
