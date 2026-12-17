#' Ask before a large number of downloads
#'
#' In an interactive session, asks the user to confirm before downloading
#' more than `getOption("pkginspectr.ask_threshold", 50)` packages that are
#' not already cached. Does nothing when `ask` is `FALSE`, outside
#' interactive sessions, or below the threshold. Declining is an error, so
#' nothing is downloaded.
#'
#' @param n_new Number of downloads that are not already cached.
#' @param what What is being downloaded, e.g. `"packages"` or
#'   `"releases of dplyr"`.
#' @param ask Whether to ask at all.
#' @return `TRUE`, invisibly, when the run may go ahead.
#' @keywords internal
#' @noRd
confirm_downloads <- function(n_new, what, ask) {
  threshold <- getOption("pkginspectr.ask_threshold", 50)
  if (!isTRUE(ask) || !rlang::is_interactive() || n_new <= threshold) {
    return(invisible(TRUE))
  }
  question <- paste0(
    "This will download and analyse ", n_new, " ", what,
    " (roughly ", format_duration(n_new), "). Do you want to continue?"
  )
  if (!isTRUE(ask_yes_no(question))) {
    cli::cli_abort(
      c(
        "Cancelled; nothing was downloaded.",
        "i" = "Use {.arg ask = FALSE} or {.code options(pkginspectr.ask = FALSE)} to skip this question."
      ),
      class = "pkginspectr_cancelled",
      call = NULL
    )
  }
  invisible(TRUE)
}

#' Ask a yes/no question (a wrapper so tests can answer it)
#' @noRd
ask_yes_no <- function(question) {
  utils::askYesNo(question)
}

#' Rough time for `n` downloads, assuming 1 to 4 seconds each
#' @noRd
format_duration <- function(n) {
  low <- n * 1 / 60
  high <- n * 4 / 60
  if (high < 1) {
    return("under a minute")
  }
  if (low < 60) {
    return(paste0(max(1, floor(low)), "-", ceiling(high), " minutes"))
  }
  paste0(round(low / 60, 1), "-", round(high / 60, 1), " hours")
}

#' Which specifications need a download that is not already cached?
#'
#' Local folders never do. GitHub refs and CRAN versions do unless their
#' cache folder exists. A CRAN package without a version needs a network
#' lookup to know its current version, so it is counted as a download.
#' Anything that fails to parse is not counted: it fails later, with a clear
#' error, without downloading anything.
#' @noRd
needs_download <- function(path, cache) {
  vapply(
    path,
    function(p) {
      spec <- tryCatch(parse_pkg_spec(p), error = function(e) NULL)
      if (is.null(spec)) {
        return(FALSE)
      }
      switch(
        spec$source,
        local = FALSE,
        github = !fs::dir_exists(github_cache_dest(spec, cache)),
        cran = is.null(spec$version) ||
          !fs::dir_exists(cran_cache_dest(spec$name, spec$version, cache))
      )
    },
    logical(1),
    USE.NAMES = FALSE
  )
}

#' Cache folder for a GitHub specification
#' @noRd
github_cache_dest <- function(spec, cache) {
  ref <- spec$ref %||% "HEAD"
  root <- cache_root(cache, pinned = is_pinned_ref(spec$ref))
  fs::path(root, "github", spec$owner, spec$repo, safe_dir_name(ref))
}

#' Cache folder for a CRAN release
#' @noRd
cran_cache_dest <- function(name, version, cache) {
  fs::path(cache_root(cache, pinned = TRUE), "cran", name, version)
}
