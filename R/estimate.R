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
  # patients delayed >4h per additional 30-day death (69.67):
  # NNH from an OR = (1 + PEER(OR - 1)) / (PEER(OR - 1)(1 - PEER))
  mort_nnh = (1 + mort_peer * (mort_or - 1)) / (mort_peer * (mort_or - 1) * (1 - mort_peer)),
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

  # Base time-series tracking structure
  ae_ts_data <- ae_impacts_clean %>%
    mutate(yearmon = yearmonth(period)) %>%
    as_tsibble(index = yearmon, key = c(org_code)) %>%
    group_by_key() %>%
    fill_gaps() %>%
    tidyr::fill(
      c(tot_ae_adm, dta_gt4, excess_mort, excess_beds),
      .direction = "down"
    ) %>%
    add_count(org_code)

  # Extract waiter history for all organizations before filtering history size
  waiter_history <- ae_ts_data %>%
    as_tibble() %>%
    group_by(org_code) %>%
    arrange(yearmon) %>%
    summarise(
      last_3_months_waiters = list(tail(dta_gt4, 3))
    )

  # Run modeling ONLY on organizations with sufficient history
  ae_trends_calculated <- ae_ts_data %>%
    filter(n > 24) %>%
    select(-n) %>%
    model(
      stl_decomposition = STL(
        excess_mort ~ trend() + season(window = "periodic")
      )
    ) %>%
    components() %>%
    as_tibble() %>%
    group_by(org_code) %>%
    arrange(yearmon) %>%
    summarise(
      latest_raw_value = last(excess_mort),
      latest_pure_trend = last(trend),
      trend_mom_delta = last(trend) - nth(trend, -2),
      last_3_months_trend = list(tail(trend, 3)),
      trend_velocity_pct = map_dbl(last_3_months_trend, function(x) {
        if (any(is.na(x)) || all(x == 0)) {
          return(0)
        }

        slope <- lm(x ~ seq_along(x))$coefficients[2]
        mean_val <- mean(x, na.rm = TRUE)

        if (is.na(slope) || is.na(mean_val) || abs(mean_val) < 1e-5) {
          return(0)
        }

        # --- THE FIX: VOLATILITY GATEKEEPER ---
        # If the baseline trend is tiny, avoid percentage division explosions.
        # Instead, map a small absolute change to a sensible, capped percentage scale.
        if (mean_val < 5) {
          # e.g., an absolute slope of -0.2 becomes -2% instead of -2000%
          return(slope * 10)
        }

        # Standard percentage calculation for robust baselines
        return((slope / mean_val) * 100)
      })
    )

  # Combine calculations with waiter profiles and calculate final metrics
  ae_trends_final <- waiter_history %>%
    left_join(ae_trends_calculated, by = "org_code") %>%
    mutate(
      is_low_volume = map_lgl(
        last_3_months_waiters,
        ~ mean(.x, na.rm = TRUE) < 50
      ),

      status_arrow = case_when(
        # If an organization was dropped due to short history, trend_velocity_pct is NA
        is.na(trend_velocity_pct) ~ "✖ Insufficient Data",
        is_low_volume ~ "✖ Low Baseline",
        trend_velocity_pct > 1 ~ "▲ Growth",
        trend_velocity_pct < -1 ~ "▼ Decline",
        TRUE ~ "■ Stable"
      )
    ) %>%
    select(org_code, trend_velocity_pct, status_arrow)

  # Map back to the full structural history cleanly
  left_join(ae_impacts_clean, ae_trends_final, by = "org_code")
}
