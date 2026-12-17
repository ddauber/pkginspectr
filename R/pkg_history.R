#' List the CRAN releases of packages
#'
#' Return every version of one or more packages published on CRAN, with its
#' release date, sorted by package and version number (oldest first). Nothing
#' is downloaded except CRAN's index pages, so this is quick even for many
#' packages: use it to see how many releases [pkg_history()] would analyse
#' before running it, or to choose versions for `"cran::pkg@version"`
#' specifications.
#'
#' Dates are those recorded by CRAN: the file date in CRAN's archive for
#' older releases, and the `Date/Publication` field for the current one.
#' A date is `NA` if CRAN does not report it.
#'
#' With several packages, one that is not on CRAN (or cannot be looked up)
#' does not stop the others: it is reported in a warning and left out. A
#' single package that fails, or all packages failing, is an error.
#'
#' @param package A character vector of CRAN package names, such as
#'   `"dplyr"` or `c("dplyr", "tidyr")`. A `"cran::"` prefix is accepted.
#'
#' @return A tibble with one row per release and columns `package`,
#'   `version`, `date` (a `Date`) and `current` (`TRUE` for the release
#'   currently on CRAN). Archived packages have no current release.
#' @seealso [pkg_history()] to analyse several releases, and
#'   `vignette("history")` for a worked example.
#' @export
#'
#' @examples
#' \donttest{
#' if (requireNamespace("curl", quietly = TRUE) && curl::has_internet()) {
#'   tryCatch(
#'     pkg_versions("desc"),
#'     error = function(e) message(conditionMessage(e))
#'   )
#' }
#' }
#'
#' @examplesIf interactive()
#' # How many releases would a full history of each package download?
#' releases <- pkg_versions(c("desc", "fs", "cli"))
#' table(releases$package)
pkg_versions <- function(package) {
  names <- check_cran_names(package)
  repos <- cran_repos()
  db <- cran_available(repos)

  outcomes <- lapply(names, function(name) {
    tryCatch(versions_one(name, repos, db), error = function(e) e)
  })
  failed <- vapply(outcomes, inherits, logical(1), what = "error")
  if (length(names) == 1 && failed) {
    rlang::cnd_signal(outcomes[[1]])
  }
  failures <- outcomes[failed]
  names(failures) <- names[failed]
  if (all(failed)) {
    abort_all_failed(failures)
  }
  if (any(failed)) {
    cli::cli_warn(c(
      "{cli::qty(length(failures))}{length(failures)} package{?s} could not be listed and {?is/are} left out:",
      failure_bullets(failures)
    ))
  }
  vctrs::vec_rbind(!!!outcomes[!failed])
}

#' Releases of a single CRAN package
#' @noRd
versions_one <- function(name, repos, db) {
  current <- if (name %in% rownames(db)) db[name, "Version"] else NA_character_
  releases <- cran_archive_listing(name, repos)

  if (is.na(current) && nrow(releases) == 0) {
    cli::cli_abort("Package {.pkg {name}} not found on CRAN.")
  }
  if (!is.na(current) && !current %in% releases$version) {
    releases <- rbind(
      releases,
      tibble::tibble(version = current, date = cran_publication_date(name, repos))
    )
  }

  releases <- releases[order(package_version(releases$version)), ]
  tibble::tibble(
    package = rep(name, nrow(releases)),
    version = releases$version,
    date = releases$date,
    current = releases$version %in% current
  )
}

#' Follow a package across its CRAN releases
#'
#' Run [pkg_inspect()] on several CRAN releases of one package to see how it
#' grew over time. By default `n` releases are picked evenly across the
#' package's history, always including the first and the latest; or name the
#' versions you want.
#'
#' Each release is a separate download, so a long history takes a while:
#' check how many releases there are with [pkg_versions()] first, especially
#' before using `n = Inf` or analysing many packages. Old releases never
#' change, so `cache = "persistent"` downloads each of them only once, ever.
#' In interactive sessions, a run of more than 50 releases that are not
#' already cached asks for confirmation first (see `ask`).
#' See `vignette("history")` for a worked example.
#'
#' @param package Name of a CRAN package, such as `"dplyr"`.
#' @param versions Optional character vector of versions to analyse, e.g.
#'   `c("0.8.0", "1.0.0")`. See [pkg_versions()] for what is available. If
#'   given, `n` is ignored.
#' @param n Number of releases to pick when `versions` is not given, spread
#'   evenly across the history. Use `n = Inf` to analyse every release. If
#'   the package has `n` releases or fewer, all are used.
#' @inheritParams pkg_inspect
#'
#' @return A `pkginspectr_tbl` like [pkg_inspect()], with one row per release,
#'   sorted by version number (oldest first), and an extra `date` column
#'   after `version`. Plot it with `pkg_plot(type = "metric")` to compare
#'   releases side by side.
#' @seealso [pkg_versions()] to list the releases.
#' @export
#'
#' @examples
#' \donttest{
#' if (requireNamespace("curl", quietly = TRUE) && curl::has_internet()) {
#'   # Two specific releases, cached for this session only
#'   tryCatch(
#'     pkg_history("desc", versions = c("1.2.0", "1.4.0"), quiet = TRUE),
#'     error = function(e) message(conditionMessage(e))
#'   )
#' }
#' }
#'
#' @examplesIf interactive()
#' # Five releases spread across desc's history
#' history <- pkg_history("desc")
#' history
#' pkg_plot(history, type = "metric")
#'
#' # Specific releases, kept across R sessions
#' pkg_history("desc", versions = c("1.2.0", "1.4.0"), cache = "persistent")
#'
#' # Every release
#' pkg_history("desc", n = Inf, cache = "persistent")
pkg_history <- function(
  package,
  versions = NULL,
  n = 5,
  include_ignored = FALSE,
  quiet = FALSE,
  cache = c("session", "persistent", "none"),
  ask = getOption("pkginspectr.ask", TRUE)
) {
  cache <- match.arg(cache)
  name <- check_cran_name(package)
  releases <- pkg_versions(name)

  if (is.null(versions)) {
    valid_n <- is.numeric(n) && length(n) == 1 && !is.na(n) && n >= 1 &&
      (is.infinite(n) || n == round(n))
    if (!valid_n) {
      cli::cli_abort(
        "{.arg n} must be a whole number of at least 1, or {.code Inf} for every release."
      )
    }
    chosen <- releases[pick_spread(nrow(releases), n), ]
  } else {
    versions <- as.character(versions)
    missing <- setdiff(versions, releases$version)
    if (length(missing) > 0) {
      recent <- utils::tail(releases$version, 5)
      cli::cli_abort(c(
        "{cli::qty(missing)}Version{?s} {.val {missing}} of {.pkg {name}} {?is/are} not on CRAN.",
        "i" = "Most recent releases: {.val {recent}}. See {.fn pkg_versions}."
      ))
    }
    chosen <- releases[releases$version %in% versions, ]
  }

  with_quiet(quiet, cli::cli_inform(
    "Analysing {nrow(chosen)} of {nrow(releases)} release{?s} of {.pkg {name}}."
  ))
  specs <- paste0("cran::", name, "@", chosen$version)
  confirm_downloads(
    sum(needs_download(specs, cache)),
    paste("releases of", name),
    ask
  )
  history <- inspect_packages(
    specs,
    include_ignored = include_ignored,
    quiet = quiet,
    cache = cache,
    ask = FALSE,
    what = paste("releases of", name)
  )
  # Failed downloads come back as NA rows; label them with the release.
  history$package <- name
  history$version <- chosen$version
  history$date <- chosen$date
  first <- c("package", "version", "date")
  new_pkginspectr_tbl(history[c(first, setdiff(names(history), first))])
}

#' Indices of `n` items spread evenly over `1:total`, always including the
#' last one (and the first when `n > 1`)
#' @noRd
pick_spread <- function(total, n) {
  if (n >= total) {
    return(seq_len(total))
  }
  if (n == 1) {
    return(total)
  }
  unique(round(seq(1, total, length.out = n)))
}

#' Validate CRAN package names, dropping optional `cran::` prefixes
#' @noRd
check_cran_names <- function(package, call = rlang::caller_env()) {
  if (!is.character(package) || length(package) == 0 || anyNA(package)) {
    cli::cli_abort(
      "{.arg package} must be a character vector of CRAN package names.",
      call = call
    )
  }
  vapply(package, check_one_cran_name, character(1), call = call, USE.NAMES = FALSE)
}

#' Validate a single CRAN package name, dropping an optional `cran::` prefix
#' @noRd
check_cran_name <- function(package, call = rlang::caller_env()) {
  if (!is.character(package) || length(package) != 1 || is.na(package)) {
    cli::cli_abort("{.arg package} must be a single CRAN package name.", call = call)
  }
  check_one_cran_name(package, call = call)
}

check_one_cran_name <- function(package, call = rlang::caller_env()) {
  if (looks_like_github(package)) {
    repo <- sub("@.*$", "", sub("^github::", "", package))
    repo <- sub("^https?://(www\\.)?github\\.com/", "", repo)
    repo <- sub("(\\.git)?/*$", "", repo)
    cli::cli_abort(
      c(
        "Version history is only available for CRAN packages, not GitHub repos like {.val {package}}.",
        "i" = "To compare GitHub versions, pass tags or commits to {.fn pkg_inspect}, e.g. {.code pkg_inspect(c(\"{repo}@v1.0.0\", \"{repo}@v2.0.0\"))}."
      ),
      class = "pkginspectr_not_cran",
      call = call
    )
  }
  name <- sub("^cran::", "", package)
  if (grepl("@", name, fixed = TRUE)) {
    cli::cli_abort(
      c(
        "{.arg package} must be a package name without a version.",
        "i" = "Use the {.arg versions} argument of {.fn pkg_history} to choose versions."
      ),
      call = call
    )
  }
  parse_cran_spec(name, package, call = call)$name
}

#' Does a package spec point at GitHub rather than CRAN?
#' @noRd
looks_like_github <- function(x) {
  startsWith(x, "github::") ||
    grepl("^https?://(www\\.)?github\\.com/", x) ||
    grepl("^[^/@:]+/[^/@]+(@.+)?$", x)
}
