# Stage 3: publish the outputs to GitHub, where the dashboard reads them.
#
# All files go into ONE commit via the Git Data API, so the CSV and its
# metadata can never be out of step. The branch is moved with a fast-forward
# only: if anything else was pushed after we read the branch, publishing fails
# rather than overwriting it. Needs a token in GITHUB_PAT with contents:write.

publish_to_github <- function(files,
                              message,
                              owner = "niklz",
                              repo = "excess_impacts_national",
                              branch = Sys.getenv("PUBLISH_BRANCH", "main")) {
  stopifnot(is.character(files), !is.null(names(files)), all(file.exists(files)))

  api <- function(endpoint, ...) gh::gh(endpoint, owner = owner, repo = repo, ...)

  head <- api("GET /repos/{owner}/{repo}/git/ref/heads/{branch}", branch = branch)
  parent_sha <- head$object$sha
  base_tree <- api("GET /repos/{owner}/{repo}/git/commits/{sha}", sha = parent_sha)$tree$sha

  # names(files) are paths in the repo; values are local files
  tree <- unname(Map(function(repo_path, local_path) {
    blob <- api(
      "POST /repos/{owner}/{repo}/git/blobs",
      content = base64enc::base64encode(local_path),
      encoding = "base64"
    )
    list(path = repo_path, mode = "100644", type = "blob", sha = blob$sha)
  }, names(files), files))

  new_tree <- api("POST /repos/{owner}/{repo}/git/trees", base_tree = base_tree, tree = tree)
  commit <- api(
    "POST /repos/{owner}/{repo}/git/commits",
    message = message,
    tree = new_tree$sha,
    parents = list(parent_sha)
  )
  api(
    "PATCH /repos/{owner}/{repo}/git/refs/heads/{branch}",
    branch = branch,
    sha = commit$sha,
    force = FALSE
  )

  message("Published ", length(files), " file(s) to ", owner, "/", repo, "@", branch,
          " in commit ", substr(commit$sha, 1, 7))
  invisible(commit$sha)
}
