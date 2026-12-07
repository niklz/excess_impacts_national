# Stage 1: fetch NHS England monthly A&E data and the provider -> ICB lookup.
#
# fetch_sources() does all the network access and caches what it fetched, so
# the estimate stage can be re-run offline on exactly the same inputs
# (run_pipeline.R --use-cache). tidy_ae_data() is pure: same inputs, same output.

# Links to every monthly CSV on the NHS England A&E statistics pages,
# one page per financial year.
nhse_ae_csv_urls <- function(year_range = 2020:2027) {
  url_stem <- glue::glue("https://www.england.nhs.uk/statistics/statistical-work-areas/ae-waiting-times-and-activity/ae-attendances-and-emergency-admissions-20{(year_range[-length(year_range)] - 2000)}-{(year_range[-1] - 2000)}/")

  map(url_stem, \(url) str_subset(html_attr(html_nodes(read_html(url), "a"), "href"), "csv")) %>%
    reduce(c)
}

download_nhse_ae <- function(urls) {
  map(urls, \(x) {
    read_csv(x) %>%
      mutate(url = x,
             Period = first(Period) # Remove "TOTAL" flag from period which is duplicated in org
      )
  }) %>%
    bind_rows()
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
      org = recode(org, !!!org_recodes),
      icb_name = recode(icb_name, !!!icb_recodes),
      parent_org = recode(parent_org, !!!region_recodes)
    ) %>%
    mutate(cluster = case_when(is.na(cluster) ~ icb_name, .default = cluster))
}
