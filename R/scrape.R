# Stage 1: fetch NHS England monthly A&E data and the provider -> ICB lookup.
#
# fetch_sources() does all the network access and caches what it fetched, so
# the estimate stage can be re-run offline on exactly the same inputs
# (run_pipeline.R --use-cache). tidy_ae_data() is pure: same inputs, same output.

# Start years of the financial years to fetch: April 2020 up to the one
# containing `today`.
financial_years <- function(today = Sys.Date(), first = 2020) {
  first:(year(today) - (month(today) < 4))
}

nhse_ae_page_url <- function(fy_start) {
  sprintf(paste0("https://www.england.nhs.uk/statistics/statistical-work-areas/",
                 "ae-waiting-times-and-activity/ae-attendances-and-emergency-admissions-%d-%02d/"),
          fy_start, (fy_start + 1) %% 100)
}

# Links to every monthly CSV on the NHS England A&E statistics pages, one page
# per financial year. The current year's page may not exist yet in its first
# weeks; any other missing page is an error.
nhse_ae_csv_urls <- function(fy = financial_years()) {
  urls <- map(fy, \(y) {
    page <- tryCatch(read_html(nhse_ae_page_url(y)), error = \(e) {
      if (y != max(fy)) stop("Could not read ", nhse_ae_page_url(y), ": ", conditionMessage(e), call. = FALSE)
      message("No page yet for financial year ", y, "-", (y + 1) %% 100, "; skipping it.")
      NULL
    })
    if (is.null(page)) character(0) else str_subset(html_attr(html_nodes(page, "a"), "href"), "csv")
  }) %>%
    reduce(c) %>%
    unique()
  if (!length(urls)) stop("No CSV links found on the NHS England A&E pages.", call. = FALSE)
  urls
}

download_nhse_ae <- function(urls) {
  ae_data <- map(urls, \(x) {
    read_csv(x) %>%
      mutate(url = x,
             Period = first(Period) # Remove "TOTAL" flag from period which is duplicated in org
      )
  }) %>%
    bind_rows()
  check_one_row_per_org_month(ae_data)
  ae_data
}

# Stop if any provider appears twice in a month, e.g. when a page links both
# an original and a revised file for the same month.
check_one_row_per_org_month <- function(ae_data) {
  dup <- ae_data %>%
    group_by(Period, `Org Code`) %>%
    filter(n() > 1) %>%
    ungroup()
  if (nrow(dup)) {
    stop("Duplicate provider-months in the NHS England data (", n_distinct(dup$Period), " months), from: ",
         paste(unique(basename(dup$url)), collapse = ", "), call. = FALSE)
  }
  invisible(ae_data)
}

# Current ICB for each provider code, from the ODS API.
build_icb_lookup <- function(org_codes) {
  tibble(org_code = org_codes) %>%
    mutate(icb_code = map_chr(org_code, \(x) ods_info(x) %>% ods_icb_extract() %>% coalesce("")),
           icb_name = map_chr(icb_code, \(x) ods_info(x) %>% pluck("Organisation") %>% pluck("Name") %>% coalesce(""))) %>%
    mutate(icb_name = str_replace_all(icb_name, pattern = "INTEGRATED CARE BOARD", replacement = "ICB")) %>%
    mutate(icb_name = str_remove_all(icb_name, pattern = "NHS")) %>%
    mutate(icb_name = str_trim(icb_name))
}

# Everything the pipeline reads from the internet, in one object.
fetch_sources <- function(cache_file) {
  urls <- nhse_ae_csv_urls()
  ae_data <- download_nhse_ae(urls)
  icb_lkup <- build_icb_lookup(ae_data$`Org Code` %>% unique())

  sources <- list(
    ae_data = ae_data,
    icb_lkup = icb_lkup,
    urls = urls,
    fetched_at = Sys.time()
  )
  dir.create(dirname(cache_file), showWarnings = FALSE, recursive = TRUE)
  saveRDS(sources, cache_file)
  sources
}

read_cached_sources <- function(cache_file) {
  if (!file.exists(cache_file)) {
    stop("No cached sources at ", cache_file, "; run without --use-cache first.", call. = FALSE)
  }
  readRDS(cache_file)
}

# One row per organisation, month and A&E type, with ICB, cluster and region.
tidy_ae_data <- function(ae_data, icb_lkup, icb_cluster_lkup = read_csv("data/icb_cluster.csv")) {
  ae_data %>%
    janitor::clean_names() %>%
    pivot_longer(
      cols = c(emergency_admissions_via_a_e_type_1,
               emergency_admissions_via_a_e_type_2,
               emergency_admissions_via_a_e_other_a_e_department),
      names_to = "ae_type",
      values_to = "admissions"
    ) %>%
    mutate(ae_type = case_when(
      str_detect(ae_type, "type_1") ~ "Type 1 (Major)",
      str_detect(ae_type, "type_2") ~ "Type 2 (Specialist)",
      TRUE ~ "Type 3 (Minor/Other)"
    )) %>%
    select(
      period = period,
      parent_org = parent_org,
      org = org_name,
      org_code = org_code,
      ae_type,
      tot_ae_adm = admissions,
      dta_4_12 = patients_who_have_waited_4_12_hs_from_dta_to_admission,
      dta_gt12 = patients_who_have_waited_12_hrs_from_dta_to_admission
    ) %>%
    mutate(
      period = str_to_lower(period),
      across(matches("org", ignore.case = TRUE), str_to_upper),
      # tot_ae_adm is each type's own admissions. (It used to be raised to at
      # least the provider's >4h DTA count; estimate_impacts() now deducts
      # Type 2/3 admissions from that count instead.)
      period = my(str_remove_all(period, regex("MSitAE-", ignore_case = TRUE)))
    ) %>%
    left_join(icb_lkup, by = "org_code") %>%
    left_join(mutate(icb_cluster_lkup, icb = str_to_upper(icb)), by = join_by(icb_name == icb)) %>%
    mutate(
      icb_name = recode(icb_name, !!!icb_recodes),
      parent_org = recode(parent_org, !!!region_recodes)
    ) %>%
    mutate(cluster = case_when(is.na(cluster) ~ icb_name, .default = cluster)) %>%
    # Providers are identified by org code. A renamed trust keeps its code, so
    # its whole history is labelled with its latest name rather than being
    # split into two organisations.
    mutate(org = display_org_name(org[which.max(period)]), .by = org_code) %>%
    # Where two codes share a name (a site whose provider contract changed
    # hands), add the code so every display name is one provider.
    mutate(org = if (n_distinct(org_code) > 1) paste0(org, " (", org_code, ")") else org, .by = org)
}
