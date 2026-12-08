# Run metadata, written next to the CSV, so anyone can tell which code and
# which source data produced a given published file.

# The commit the pipeline is running from. In Docker the image is built with
# PIPELINE_COMMIT set (there is no .git inside the image); elsewhere it is read
# from git, with "-dirty" appended if tracked files have uncommitted changes.
pipeline_commit <- function() {
  from_env <- Sys.getenv("PIPELINE_COMMIT", "")
  if (nzchar(from_env)) return(from_env)

  git <- function(...) {
    tryCatch(
      suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE)),
      error = function(e) character()
    )
  }
  sha <- git("rev-parse", "HEAD")
  if (length(sha) != 1 || !grepl("^[0-9a-f]{40}$", sha)) return("unknown")
  dirty <- git("status", "--porcelain", "--untracked-files=no")
  if (length(dirty) > 0) paste0(sha, "-dirty") else sha
}

is_publishable_commit <- function(commit) {
  grepl("^[0-9a-f]{40}$", commit)
}

pipeline_metadata <- function(ae_impacts, sources, csv_path, commit) {
  list(
    schema_version = 1L,
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    pipeline_commit = commit,
    r_version = paste(R.version$major, R.version$minor, sep = "."),
    sources = list(
      fetched_at = format(sources$fetched_at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      nhse_csv_files = length(sources$urls),
      providers_looked_up = nrow(sources$icb_lkup)
    ),
    output = list(
      file = basename(csv_path),
      md5 = unname(tools::md5sum(csv_path)),
      rows = nrow(ae_impacts),
      organisations = n_distinct(ae_impacts$org),
      first_period = as.character(min(ae_impacts$period)),
      last_period = as.character(max(ae_impacts$period))
    ),
    constants = impact_constants
  )
}
