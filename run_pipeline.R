# Weekly pipeline: NHS England A&E data -> estimated delay-related impacts.
#
#   Rscript run_pipeline.R                 fetch sources, estimate, write output/
#   Rscript run_pipeline.R --use-cache     re-estimate from the last fetch (offline)
#   Rscript run_pipeline.R --publish       as above, then publish to GitHub
#
# Outputs go to output/ (not tracked by git). Only --publish changes what the
# dashboard shows: it commits output/ae_impacts.csv and its metadata to
# data/ on GitHub. Publishing refuses to run from uncommitted or unidentified
# code, so every published file can be traced to a commit.
#
# Sourcing this file from an interactive session runs it without publishing and
# leaves ae_data_sum and ae_impacts in the global environment.

args <- commandArgs(trailingOnly = TRUE)
use_cache <- "--use-cache" %in% args
publish   <- "--publish" %in% args

suppressPackageStartupMessages({
  library(xml2)
  library(rvest)
  library(dplyr)
  library(purrr)
  library(glue)
  library(stringr)
  library(lubridate)
  library(tidyr)
  library(readr)
  library(tsibble)
  library(feasts)
  library(fabletools)
})
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) source(f)

output_dir <- "output"
cache_file <- file.path(output_dir, "cache", "sources.rds")
csv_path   <- file.path(output_dir, "ae_impacts.csv")
meta_path  <- file.path(output_dir, "ae_impacts_meta.json")

commit <- pipeline_commit()
if (publish && !is_publishable_commit(commit)) {
  stop("Refusing to publish from code at '", commit, "'. Commit your changes ",
       "(or build the Docker image with PIPELINE_COMMIT set) and re-run.", call. = FALSE)
}

# 1. Fetch
sources <- if (use_cache) read_cached_sources(cache_file) else fetch_sources(cache_file)
ae_data_sum <- tidy_ae_data(sources$ae_data, sources$icb_lkup)

# 2. Estimate
ae_impacts <- estimate_impacts(ae_data_sum)

# 3. Check (outputs are written either way, for inspection)
checks <- run_checks(ae_data_sum, ae_impacts, published = read_published())
failed <- filter(checks, !passed)
for (i in seq_len(nrow(failed))) {
  message(sprintf("Check %s: %s (%s)", if (failed$severity[i] == "fail") "FAILED" else "warning",
                  failed$check[i], failed$detail[i]))
}
blocking <- filter(failed, severity == "fail")

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
write_csv(ae_impacts, csv_path)
meta <- pipeline_metadata(ae_impacts, sources, csv_path, commit)
meta$checks <- checks
jsonlite::write_json(meta, meta_path, auto_unbox = TRUE, pretty = TRUE, digits = NA, dataframe = "rows")

message(sprintf(
  "Estimated %s rows for %s organisations, %s to %s (code %s).",
  format(meta$output$rows, big.mark = ","), meta$output$organisations,
  meta$output$first_period, meta$output$last_period, substr(commit, 1, 12)
))

# 4. Publish
if (publish && nrow(blocking)) {
  stop("Not publishing: ", nrow(blocking), " check(s) failed. Outputs are in ", output_dir, "/.", call. = FALSE)
}
if (publish) {
  publish_to_github(
    files = c("data/ae_impacts.csv" = csv_path, "data/ae_impacts_meta.json" = meta_path),
    message = sprintf("auto: update calculation dataset (pipeline %s) [skip ci]", substr(commit, 1, 7))
  )
}
