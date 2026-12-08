# Stage 2: estimate delay-related deaths and excess bed use, and classify each
# organisation's recent trend.

# Effect sizes applied to each patient who waited more than 4 hours from
# decision to admit. Kept in one place so run metadata can report them.
# Mortality: from the multilevel model in ed_performance_local
# (03_code_modelling_downstream.R): the adjusted odds ratio of 30-day death
# for >4h vs <=4h from decision to admit, and the 30-day mortality of
# patients admitted within 4 hours (PEER). Neither is saved directly: both
# are recovered exactly from mort_effects_output_multilvl.RDS (its saved NNH,
# 68.6337541088887, and its patient-level data).
mort_or <- 1.29245344151268
mort_peer <- 0.0525979137964968

impact_constants <- list(
  mort_or = mort_or,
  mort_peer = mort_peer,
  # Patients delayed >4h per additional 30-day death: the NNH as published in
  # Howlett et al. (69), kept for consistency with the paper. Computed exactly
  # from the inputs above, (1 + PEER(OR - 1)) / (PEER(OR - 1)(1 - PEER)), it is
  # 69.67; dividing by 69 instead gives about 1% more deaths.
  mort_nnh = 69,
  los_hours = 27.2195616793324,         # additional inpatient hours per patient delayed >4h
  los_hours_conf_low = 22.554111464927,
  los_hours_conf_high = 31.8850118937377,
  los_p_value = 3.04514339395093e-30
)

estimate_impacts <- function(ae_data_sum) {
  # We only compute impacts for Type 1 A&E departments, but the >4h DTA waits
  # are reported per provider across Types 1, 2 and 3. To keep the estimate a
  # lower bound, assume every Type 2/3 admission via A&E was one of the >4h
  # waiters and deduct them all, flooring at zero.
  ae_impacts_clean <- ae_data_sum %>%
    mutate(dta_gt4 = dta_4_12 + dta_gt12) %>%
    mutate(
      ae_adm_typ23 = sum(tot_ae_adm[ae_type %in% c("Type 2 (Specialist)", "Type 3 (Minor/Other)")], na.rm = TRUE),
      dta_gt4 = pmax(0, dta_gt4 - ae_adm_typ23),
      .by = c(org_code, period)
    ) %>%
    filter(ae_type == "Type 1 (Major)") %>%
    select(-ae_adm_typ23)

  # effect sizes (from 2026 paper)
  mort_nnh <- impact_constants$mort_nnh

  los_eff <- data.frame(
    estimate = c(impact_constants$los_hours),
    conf.low = c(impact_constants$los_hours_conf_low),
    conf.high = c(impact_constants$los_hours_conf_high),
    p.value = c(impact_constants$los_p_value)
  )

  hours_per_period <- ae_impacts_clean %>%
    distinct(period) %>%
    # Hours in the whole month. (rollforward() gives the month's last day at
    # 00:00, so an interval to it is one day short.)
    mutate(hours_per_period = unname(lubridate::days_in_month(period)) * 24)

  ae_impacts_clean <- ae_impacts_clean %>%
    left_join(hours_per_period, by = "period") %>%
    mutate(
      excess_mort = dta_gt4 / mort_nnh,
      excess_beds = (dta_gt4 * los_eff$estimate[1]) / hours_per_period
    ) %>%
    mutate(across(
      c(excess_mort, excess_beds),
      \(x) x / tot_ae_adm,
      .names = "{.col}_per_adm"
    ))

  left_join(ae_impacts_clean, classify_trends(ae_impacts_clean), by = "org_code")
}

# Trend classification. Works on the rate of delay-related deaths per 1,000
# Type 1 admissions, so trust size and mergers don't drive it. Each provider's
# monthly rate is decomposed with STL; the test and slope use the seasonally
# adjusted series (trend + remainder), since the smoothed trend component alone
# is autocorrelated and makes almost any change look significant.
trend_params <- list(
  window_months = 12,          # recent window tested for a trend
  min_history_months = 48,     # providers with less history are not classified
  alpha = 0.05,                # false discovery rate across trusts (Benjamini-Hochberg)
  status_cutoff_pct = 2.5,     # minimum change per month in the rate, % of its mean
  volatility_threshold = 0.25, # max IQR of the recent STL remainder, as a share of the mean rate
  low_volume_waiters = 50,     # min mean monthly >4h waits in the window
  min_change_per_year = 1      # min change in the rate over a year, deaths per 1,000 admissions
)

# Sen's slope: median of the slopes between every pair of points.
sen_slope <- function(x) {
  pairs <- combn(length(x), 2)
  median((x[pairs[2, ]] - x[pairs[1, ]]) / (pairs[2, ] - pairs[1, ]))
}

# Mann-Kendall test for a monotonic trend over time (Kendall's tau of x
# against its order; exact p-value when there are no ties).
mann_kendall <- function(x) {
  if (length(x) < 3 || anyNA(x) || var(x) == 0) return(list(p_val = 1, tau = 0))
  r <- suppressWarnings(cor.test(seq_along(x), x, method = "kendall"))
  list(p_val = unname(r$p.value), tau = unname(r$estimate))
}

classify_trends <- function(ae_impacts_clean, params = trend_params) {
  w <- params$window_months

  ae_ts_data <- ae_impacts_clean %>%
    mutate(
      yearmon = yearmonth(period),
      rate_per_1000 = if_else(tot_ae_adm > 0, 1000 * excess_mort / tot_ae_adm, NA_real_)
    ) %>%
    select(org_code, yearmon, dta_gt4, rate_per_1000) %>%
    as_tsibble(index = yearmon, key = org_code) %>%
    group_by_key() %>%
    fill_gaps() %>%
    tidyr::fill(dta_gt4, rate_per_1000, .direction = "downup") %>%
    ungroup() %>%
    add_count(org_code)

  recent_waiters <- ae_ts_data %>%
    as_tibble() %>%
    arrange(yearmon) %>%
    summarise(mean_recent_waiters = mean(tail(dta_gt4, w), na.rm = TRUE), .by = org_code)

  modelled <- ae_ts_data %>%
    filter(n > params$min_history_months, !is.na(rate_per_1000)) %>%
    group_by(org_code) %>%
    filter(!anyNA(rate_per_1000)) %>%
    ungroup() %>%
    select(-n)

  trends <- if (nrow(modelled) == 0) {
    tibble(org_code = character(), mk_p_val = numeric(), mk_tau = numeric(), trend_velocity_pct = numeric(), change_per_year = numeric(),
           is_highly_volatile = logical(), exceeds_history = logical(), below_history = logical())
  } else {
    modelled %>%
      model(stl = STL(rate_per_1000 ~ trend() + season(window = "periodic"))) %>%
      components() %>%
      as_tibble() %>%
      arrange(yearmon) %>%
      summarise(
        mk = list(mann_kendall(tail(season_adjust, w))),
        sen = sen_slope(tail(season_adjust, w)),
        recent_mean = mean(tail(season_adjust, w)),
        noise_iqr = IQR(tail(remainder, w)),
        historical_baseline = quantile(head(trend, -w), 0.75, names = FALSE),
        recent_level = mean(tail(trend, 3)),
        .by = org_code
      ) %>%
      mutate(
        mk_p_val = map_dbl(mk, "p_val"),
        mk_tau = map_dbl(mk, "tau"),
        # change per month in the rate, as a % of its recent mean
        trend_velocity_pct = if_else(abs(recent_mean) > 1e-6, 100 * sen / recent_mean, 0),
        # change in the rate over a year, deaths per 1,000 admissions
        change_per_year = 12 * sen,
        is_highly_volatile = abs(recent_mean) > 1e-6 & noise_iqr / abs(recent_mean) > params$volatility_threshold,
        exceeds_history = recent_level > historical_baseline * (1 + params$status_cutoff_pct / 100),
        below_history = recent_level < historical_baseline * (1 - params$status_cutoff_pct / 100)
      )
  }

  recent_waiters %>%
    left_join(trends, by = "org_code") %>%
    # About 110 trusts are tested at once, so p-values are adjusted to control
    # the false discovery rate among those that could get an arrow (enough
    # volume and history, not volatile). England is a single test of its own.
    mutate(
      eligible = coalesce(mean_recent_waiters >= params$low_volume_waiters & !is.na(mk_p_val) & !is_highly_volatile, FALSE),
      is_england = org_code == "TOTAL"
    ) %>%
    mutate(mk_q_val = p.adjust(if_else(eligible, mk_p_val, NA_real_), "BH"), .by = is_england) %>%
    mutate(status_arrow = case_when(
      mean_recent_waiters < params$low_volume_waiters ~ "✖ Low Baseline",
      is.na(mk_p_val) ~ "✖ Insufficient Data",
      is_highly_volatile ~ "≁ High Volatility",
      mk_q_val < params$alpha & mk_tau > 0 & trend_velocity_pct > params$status_cutoff_pct &
        change_per_year >= params$min_change_per_year & exceeds_history ~ "▲ Growth",
      mk_q_val < params$alpha & mk_tau < 0 & trend_velocity_pct < -params$status_cutoff_pct &
        change_per_year <= -params$min_change_per_year & below_history ~ "▼ Decline",
      TRUE ~ "■ Stable"
    )) %>%
    select(org_code, trend_velocity_pct, mk_p_val, mk_q_val, mk_tau, is_highly_volatile, status_arrow)
}
