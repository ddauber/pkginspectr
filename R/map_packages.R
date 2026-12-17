#' Apply a per-package function to one or more packages
#'
#' Shared driver for [pkg_inspect()] and [pkg_functions()]: resolves each entry of `path` (downloading GitHub or
#' CRAN packages if needed), reads its name and version once, applies `fun`
#' and row-binds the results.
#'
#' With several packages, one that fails (a typo, a failed download, an
#' unreadable folder) does not abort the others: it is reported in a single
#' warning and, if `failed_rows = TRUE`, kept as a row of `NA`s whose
#' `package` is the specification as given. A single package, or all packages
#' failing, is an error.
#'
#' @param path Character vector of local paths, GitHub repos or CRAN names.
#' @param fun Function of `(pkg_path, info)` returning a tibble, where `info`
#'   is the list returned by `get_pkg_name_version()`.
#' @param verb Progress message verb, e.g. `"Inspecting"`.
#' @param done Past tense of `verb`, for finished steps, e.g. `"Inspected"`.
#' @param what What the packages are, for the closing summary of a run over
#'   several packages, e.g. `"packages"` or `"releases of desc"`.
#' @param quiet If `TRUE`, suppress progress messages (not warnings).
#' @param cache Cache mode passed to `resolve_one()`.
#' @param class Class added to the combined result.
#' @param failed_rows Keep an `NA` row for each failed package?
#' @param ask Ask before downloading many packages; see `confirm_downloads()`.
#' @return The combined tibble.
#' @keywords internal
#' @noRd
map_packages <- function(
  path,
  fun,
  verb,
  done,
  what = "packages",
  quiet = FALSE,
  cache = c("session", "persistent", "none"),
  class = "pkginspectr_tbl",
  failed_rows = TRUE,
  ask = FALSE
) {
  cache <- match.arg(cache)
  path <- check_path(path)
  if (isTRUE(ask) && length(path) > 1) {
    confirm_downloads(sum(needs_download(path, cache)), "packages", ask)
  }

  # One package: a spinner per step (download, analysis) that turns into a
  # tick. Several packages: the overall progress bar shows what is going on,
  # and each finished package gets one tick line, as cli shows only one
  # progress display at a time.
  analyse <- function(p, several = FALSE) {
    started <- Sys.time()
    pkg_path <- resolve_one(p, cache)
    if (cache == "none") {
      # Downloads not meant to be cached are deleted once analysed (or failed).
      on.exit(delete_uncached(pkg_path), add = TRUE)
    }
    if (!fs::dir_exists(pkg_path)) {
      cli::cli_abort("The path {.path {pkg_path}} does not exist.")
    }
    info <- get_pkg_name_version(pkg_path)
    label <- paste(info$name, info$version)
    progress_step(
      quiet,
      "{verb} {.pkg {label}}",
      "{done} {.pkg {label}}",
      "Could not finish {tolower(verb)} {.pkg {label}}"
    )
    out <- fun(pkg_path, info)
    if (several) {
      cli::cli_alert_success(
        "{done} {.pkg {label}} {.timestamp {format_elapsed(started)}}"
      )
    }
    out
  }

  started <- Sys.time()

  with_quiet(quiet, {
    if (length(path) == 1) {
      results <- list(analyse(path))
      failures <- list()
    } else {
      # A progress bar with an ETA, shown by cli once the run takes a while,
      # and only where it can be redrawn in place; elsewhere (scripts, knitr,
      # logs) the tick lines report progress on their own.
      bar <- if (!isTRUE(quiet) && cli::is_dynamic_tty()) {
        cli::cli_progress_bar(
          "Analysing",
          total = length(path),
          format = paste(
            "{cli::pb_bar} {cli::pb_current}/{cli::pb_total}",
            "| ETA: {cli::pb_eta} | {cli::pb_status}"
          )
        )
      }
      old <- options(pkginspectr.steps = FALSE)
      on.exit(options(old), add = TRUE)
      outcomes <- lapply(path, function(p) {
        if (!is.null(bar)) {
          cli::cli_progress_update(id = bar, set = match(p, path) - 1, status = spec_label(p))
        }
        out <- tryCatch(analyse(p, several = TRUE), error = function(e) e)
        if (inherits(out, "error")) {
          cli::cli_alert_danger("Could not analyse {.val {p}}")
        }
        if (!is.null(bar)) cli::cli_progress_update(id = bar)
        out
      })
      failed <- vapply(outcomes, inherits, logical(1), what = "error")
      failures <- outcomes[failed]
      names(failures) <- path[failed]
      if (all(failed)) {
        abort_all_failed(failures)
      }
      results <- outcomes
      if (failed_rows) {
        template <- outcomes[[which(!failed)[1]]]
        results[failed] <- lapply(path[failed], na_row, template = template)
      } else {
        results[failed] <- list(NULL)
      }
    }

    result <- vctrs::vec_rbind(!!!results)
    class(result) <- unique(c(class, class(result)))
    if (length(path) > 1) {
      if (!is.null(bar)) cli::cli_progress_done(id = bar)
      n_ok <- length(path) - length(failures)
      of <- if (length(failures) > 0) paste(" of", length(path)) else ""
      cli::cli_alert_success(
        "{done} {n_ok}{of} {what} {.timestamp {format_elapsed(started)}}"
      )
    }
    if (length(failures) > 0) {
      warn_failed(failures, failed_rows)
    }
    result
  })
}

#' A one-row tibble shaped like `template`, all `NA` except `package`
#' @noRd
na_row <- function(spec, template) {
  row <- tibble::as_tibble(lapply(template[1, ], function(col) col[NA_integer_]))
  row$package <- spec
  row
}

#' One bullet per failure: the specification and the error's first line
#' @noRd
failure_bullets <- function(failures) {
  escape <- function(x) gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
  reasons <- vapply(
    failures,
    function(e) strsplit(cli::ansi_strip(conditionMessage(e)), "\n", fixed = TRUE)[[1]][1],
    character(1)
  )
  specs <- vapply(names(failures), function(s) cli::format_inline("{.val {s}}"), character(1))
  bullets <- escape(paste0(specs, ": ", reasons))
  names(bullets) <- rep("x", length(bullets))
  bullets
}

warn_failed <- function(failures, failed_rows) {
  outcome <- if (failed_rows) "{?is/are} shown as {.code NA}" else "{?is/are} left out"
  cli::cli_warn(c(
    paste0(
      "{cli::qty(length(failures))}{length(failures)} package{?s} could not be analysed and ",
      outcome,
      ":"
    ),
    failure_bullets(failures)
  ))
}

abort_all_failed <- function(failures, call = rlang::caller_env()) {
  cli::cli_abort(
    c("None of the packages could be analysed:", failure_bullets(failures)),
    call = call
  )
}

#' Mark a tibble as a pkginspectr result
#' @noRd
new_pkginspectr_tbl <- function(x) {
  class(x) <- unique(c("pkginspectr_tbl", class(x)))
  x
}

#' Start a cli progress step that finishes when the calling function returns
#'
#' Shows a spinner while the step runs, then a tick (or a cross on error)
#' with the time it took. Does nothing when `quiet` is `TRUE`.
#' @noRd
progress_step <- function(quiet, msg, msg_done, msg_failed, .envir = parent.frame()) {
  if (isTRUE(quiet) || isTRUE(getOption("pkginspectr.quiet")) ||
      isFALSE(getOption("pkginspectr.steps"))) {
    return(invisible())
  }
  cli::cli_progress_step(
    msg,
    msg_done = msg_done,
    msg_failed = msg_failed,
    .envir = .envir
  )
}

#' Short label for a package specification, for the progress bar
#' @noRd
spec_label <- function(spec) {
  out <- sub("^(cran|github|local)::", "", spec)
  sub("@", " ", out, fixed = TRUE)
}

#' Time since `started`, e.g. "850ms", "4.2s" or "2m 5s"
#' @noRd
format_elapsed <- function(started) {
  secs <- as.double(difftime(Sys.time(), started, units = "secs"))
  if (secs < 1) {
    paste0(round(secs * 1000), "ms")
  } else if (secs < 60) {
    paste0(format(round(secs, 1), nsmall = 1), "s")
  } else {
    paste0(secs %/% 60, "m ", round(secs %% 60), "s")
  }
}

#' Evaluate `expr`, suppressing messages when `quiet` is `TRUE`
#' @noRd
with_quiet <- function(quiet, expr) {
  if (!isTRUE(quiet)) {
    return(expr)
  }
  old <- options(pkginspectr.quiet = TRUE)
  on.exit(options(old), add = TRUE)
  suppressMessages(expr)
}
