# GitHub release helpers (gh CLI), used by inst/scripts/tide_tables_update.R.
# Same calls as the helpers inside inst/scripts/daily_update.R.

gh_ensure_release <- function(tag, repo, notes = "Data release") {
  exists <- system2("gh", c("release", "view", tag, "--repo", repo),
                    stdout = FALSE, stderr = FALSE)
  if (exists != 0L) {
    cli::cli_inform("Creating release {.val {tag}}")
    rc <- system2("gh", c("release", "create", tag, "--repo", repo,
                          "--title", tag, "--notes", shQuote(notes)),
                  stdout = FALSE, stderr = FALSE)
    if (rc != 0L) cli::cli_abort("Could not create release {.val {tag}} on {.val {repo}}.")
  }
  invisible(tag)
}

gh_release_assets <- function(tag, repo) {
  out <- suppressWarnings(system2(
    "gh", c("release", "view", tag, "--repo", repo,
            "--json", "assets", "--jq", shQuote(".assets[].name")),
    stdout = TRUE, stderr = FALSE
  ))
  status <- attr(out, "status")
  if (!is.null(status) && status != 0L) {
    cli::cli_abort("Could not list the assets of release {.val {tag}} on {.val {repo}}.")
  }
  out
}

gh_upload <- function(files, tag, repo) {
  vapply(files, function(f) {
    system2("gh", c("release", "upload", tag, shQuote(f), "--repo", repo, "--clobber"),
            stdout = FALSE, stderr = FALSE) == 0L
  }, logical(1))
}

gh_download <- function(assets, tag, repo, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  vapply(assets, function(a) {
    system2("gh", c("release", "download", tag, "--repo", repo,
                    "--pattern", shQuote(a), "--dir", shQuote(dir), "--clobber"),
            stdout = FALSE, stderr = FALSE) == 0L
  }, logical(1))
}
