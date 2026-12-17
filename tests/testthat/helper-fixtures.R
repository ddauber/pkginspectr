# The example package bundled in inst/extdata has hand-counted contents, so
# tests can assert exact numbers.
fixture_path <- function() {
  pkginspectr_example()
}

# Writable copy of the example package inside `parent`, removed when `env`
# exits. `parent` lets tests place it under folders such as `tests/`.
local_fixture_copy <- function(parent = NULL, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  if (!is.null(parent)) {
    dir <- fs::path(dir, parent)
    fs::dir_create(dir)
  }
  fs::dir_copy(fixture_path(), fs::path(dir, "examplepkg"))
  fs::path(dir, "examplepkg")
}

# Point the session and persistent caches at a throwaway folder, so tests
# never read or clear a user's real cache.
local_test_cache <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  withr::local_options(
    pkginspectr.session_cache = fs::path(root, "session"),
    pkginspectr.persistent_cache = fs::path(root, "persistent"),
    .local_envir = env
  )
  root
}

# A .tar.gz shaped like a GitHub or CRAN download: one top-level folder that
# holds the example package (optionally inside `subdir`).
local_tarball <- function(top = "examplepkg-main", subdir = NULL, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  target <- if (is.null(subdir)) fs::path(dir, top) else fs::path(dir, top, subdir)
  fs::dir_create(fs::path_dir(target))
  fs::dir_copy(fixture_path(), target)
  tarball <- fs::path(dir, "pkg.tar.gz")
  withr::with_dir(dir, utils::tar(tarball, top, compression = "gzip", tar = "internal"))
  tarball
}

# Replace the network: downloads copy `tarball` and are recorded in
# `$urls`; `cran_db` lists current CRAN versions; `archive` lists the file
# names in CRAN's archive folder (optionally named by file, with dates as
# values); `published` is the current release's publication date.
local_fake_network <- function(
  tarball,
  cran_db = c(desc = "1.4.3"),
  archive = character(),
  published = "2023-12-10",
  env = parent.frame()
) {
  if (is.null(names(archive))) {
    files <- archive
    dates <- sprintf("2020-01-%02d", seq_along(archive))
  } else {
    files <- names(archive)
    dates <- unname(archive)
  }
  # Pin the mirror so expected URLs do not depend on the session's options
  # (CI runners set e.g. "https://cloud.R-project.org").
  withr::local_options(
    repos = c(CRAN = "https://cloud.r-project.org"),
    .local_envir = env
  )
  # Use the public archive URLs unless a test sets a token itself.
  withr::local_envvar(GITHUB_PAT = NA, GITHUB_TOKEN = NA, .local_envir = env)
  log <- new.env()
  log$urls <- character()
  log$headers <- list()
  db <- matrix(
    cran_db,
    ncol = 1,
    dimnames = list(names(cran_db), "Version")
  )
  testthat::local_mocked_bindings(
    download_file = function(url, dest, label, headers = NULL) {
      log$urls <- c(log$urls, url)
      log$headers <- c(log$headers, list(headers))
      fs::file_copy(tarball, dest)
      invisible(dest)
    },
    cran_available = function(repos) db,
    read_url_lines = function(url) {
      if (endsWith(url, "/DESCRIPTION")) {
        return(paste0("Date/Publication: ", published, " 11:40:08 UTC"))
      }
      sprintf('<a href="%s">%s</a>  %s 10:00  10K', files, files, dates)
    },
    .env = env
  )
  log
}

# The example package's pkg_inspect() result, optionally reduced to its file-count
# (`n_*`) or line-count (`*_lines`) columns.
example_result <- function(cols = c("all", "files", "lines")) {
  cols <- match.arg(cols)
  x <- pkg_inspect(fixture_path(), quiet = TRUE)
  keep <- switch(
    cols,
    all = names(x),
    files = file_count_cols,
    lines = grep("_lines$", names(x), value = TRUE)
  )
  x[unique(c("package", "version", keep))]
}
