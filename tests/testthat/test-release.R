local_fake_gh <- function(view_status = 0L, env = parent.frame()) {
  skip_on_os("windows")
  bin <- withr::local_tempdir(.local_envir = env)
  log <- file.path(bin, "gh.log")
  writeLines(c(
    "#!/bin/sh",
    'echo "$@" >> "$GH_FAKE_LOG"',
    'case "$1 $2" in',
    '  "release view")',
    '    [ "$GH_FAKE_VIEW_STATUS" = 0 ] || exit "$GH_FAKE_VIEW_STATUS"',
    '    case "$*" in *--json*) printf "a.json\\nb.pdf\\n" ;; esac',
    "    exit 0 ;;",
    '  "release upload")',
    '    case "$4" in *fail*) exit 1 ;; esac',
    "    exit 0 ;;",
    '  "release download")',
    '    while [ $# -gt 0 ]; do',
    '      case "$1" in --pattern) p="$2" ;; --dir) d="$2" ;; esac',
    "      shift",
    "    done",
    '    case "$p" in *missing*) exit 1 ;; esac',
    '    touch "$d/$p"',
    "    exit 0 ;;",
    "esac",
    "exit 0"
  ), file.path(bin, "gh"))
  Sys.chmod(file.path(bin, "gh"), "0755")
  withr::local_envvar(
    PATH = paste(bin, Sys.getenv("PATH"), sep = .Platform$path.sep),
    GH_FAKE_LOG = log,
    GH_FAKE_VIEW_STATUS = as.character(view_status),
    .local_envir = env
  )
  log
}

test_that("gh_release_assets lists asset names", {
  local_fake_gh()
  expect_equal(gh_release_assets("tabuas", "owner/repo"), c("a.json", "b.pdf"))
})

test_that("gh_release_assets aborts when the release cannot be read", {
  local_fake_gh(view_status = 1L)
  expect_error(gh_release_assets("tabuas", "owner/repo"), "tabuas")
})

test_that("gh_ensure_release creates a missing release only", {
  log <- local_fake_gh()
  gh_ensure_release("tabuas", "owner/repo", notes = "Tide tables")
  expect_false(any(grepl("release create", readLines(log))))

  log <- local_fake_gh(view_status = 1L)
  expect_message(gh_ensure_release("tabuas", "owner/repo", notes = "Tide tables"), "tabuas")
  calls <- readLines(log)
  expect_true(any(grepl("^release create tabuas --repo owner/repo --title tabuas --notes Tide tables$", calls)))
})

test_that("gh_upload reports success per file and quotes paths", {
  log <- local_fake_gh()
  ok <- gh_upload(c("/tmp/x y/a.json", "/tmp/fail.pdf"), "tabuas", "owner/repo")
  expect_equal(unname(ok), c(TRUE, FALSE))
  calls <- readLines(log)
  expect_true(any(calls == "release upload tabuas /tmp/x y/a.json --repo owner/repo --clobber"))
})

test_that("gh_download fetches named assets into a directory", {
  local_fake_gh()
  dir <- withr::local_tempdir()
  ok <- gh_download(c("tabua_a_2026.pdf", "missing.pdf"), "tabuas-fonte", "owner/repo", dir)
  expect_equal(unname(ok), c(TRUE, FALSE))
  expect_true(file.exists(file.path(dir, "tabua_a_2026.pdf")))
})
