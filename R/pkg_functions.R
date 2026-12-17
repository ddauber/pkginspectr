#' List the functions defined in packages
#'
#' Return one row per named function defined in the R source files of one or
#' more packages, with its size, number of arguments and whether it is
#' exported. Use it to find the largest functions, or to see how much of a
#' package is internal.
#'
#' A function is listed when it is assigned to a name at the top level of a
#' file, with `<-`, `=` or `<<-`, written as `function(...)` or `\(...)`.
#' Functions defined inside other functions, inside lists or R6 classes, or
#' with `setMethod()` are not listed. Files that fail to parse are skipped
#' with a warning.
#'
#' The same files are analysed as in [pkg_inspect()]: R source files in `R/`,
#' `tests/` and `data-raw/` that `R CMD build` would ship.
#'
#' @inheritParams pkg_inspect
#'
#' @return A tibble of class `pkginspectr_functions` with one row per
#'   function and columns:
#'   * `package`, `version`
#'   * `file`: path relative to the package root, e.g. `"R/utils.R"`.
#'   * `location`: `"R"`, `"tests"` or `"other"` (e.g. `data-raw/`).
#'   * `name`: the function's name.
#'   * `line`: the line where the definition starts.
#'   * `code_lines`: code lines in the definition, excluding comments and
#'     blank lines (as in [pkg_inspect()]).
#'   * `n_args`: number of arguments, counting `...` as one.
#'   * `exported`: whether the package's `NAMESPACE` exports the function,
#'     via `export()` or `exportPattern()`. `NA` for functions outside `R/`
#'     or when the package has no readable `NAMESPACE`. S3 methods registered
#'     with `S3method()` are not exported in this sense.
#'
#'   Rows are ordered by package, file and line. A package without functions
#'   contributes no rows.
#' @seealso [pkg_inspect()] for package-level counts.
#' @export
#'
#' @examples
#' fns <- pkg_functions(pkginspectr_example())
#' fns
#'
#' # The largest functions
#' fns[order(fns$code_lines, decreasing = TRUE), c("name", "code_lines")]
#'
#' # Exported vs internal functions
#' table(fns$exported)
#'
#' @examplesIf interactive()
#' # The ten longest functions in cli
#' fns <- pkg_functions("r-lib/cli", quiet = TRUE)
#' head(fns[order(fns$code_lines, decreasing = TRUE), ], 10)
pkg_functions <- function(
  path = ".",
  include_ignored = FALSE,
  quiet = FALSE,
  cache = c("session", "persistent", "none"),
  ask = getOption("pkginspectr.ask", TRUE)
) {
  map_packages(
    path,
    function(pkg_path, info) functions_one(pkg_path, info, include_ignored),
    verb = "Listing functions in",
    done = "Listed functions in",
    what = "packages",
    quiet = quiet,
    cache = cache,
    class = "pkginspectr_functions",
    failed_rows = FALSE,
    ask = ask
  )
}

#' Function table for a single package
#'
#' @inheritParams inspect_one
#' @return A tibble (see [pkg_functions()]), possibly with zero rows.
#' @keywords internal
#' @noRd
functions_one <- function(pkg_path, info, include_ignored = FALSE) {
  files <- list_pkg_files(pkg_path, include_ignored)$files
  r_files <- r_source_files(files)

  defs <- lapply(r_files, function(rel) {
    lines <- readLines(fs::path(pkg_path, rel), warn = FALSE, encoding = "UTF-8")
    out <- find_functions(lines, label = rel)
    out$file <- rep(rel, nrow(out))
    out
  })
  defs <- vctrs::vec_rbind(!!!defs)

  if (nrow(defs) == 0) {
    defs <- empty_function_defs()
    defs$file <- character()
  }

  location <- file_location(defs$file)
  exported <- is_exported(defs$name, namespace_info(pkg_path))
  exported[location != "R"] <- NA

  tibble::tibble(
    package = rep(info$name, nrow(defs)),
    version = rep(info$version, nrow(defs)),
    file = defs$file,
    location = location,
    name = defs$name,
    line = defs$line,
    code_lines = defs$code_lines,
    n_args = defs$n_args,
    exported = exported
  )
}

#' Find top-level named function definitions in source lines
#'
#' @param lines Character vector of source lines.
#' @param label Name used in the warning if parsing fails.
#' @return A tibble with `name`, `line`, `code_lines` and `n_args`.
#' @keywords internal
#' @noRd
find_functions <- function(lines, label = "<text>") {
  exprs <- tryCatch(
    parse(text = lines, keep.source = TRUE),
    error = function(e) {
      reason <- conditionMessage(e)
      cli::cli_warn(c(
        "Could not parse {.file {label}}; its functions are not listed.",
        "x" = "{reason}"
      ))
      NULL
    }
  )
  if (length(exprs) == 0) {
    return(empty_function_defs())
  }

  code_lines <- code_line_numbers(utils::getParseData(exprs, includeText = FALSE))
  srcrefs <- attr(exprs, "srcref")

  defs <- lapply(seq_along(exprs), function(i) {
    def <- as_function_definition(exprs[[i]])
    if (is.null(def)) {
      return(NULL)
    }
    first <- srcrefs[[i]][[1]]
    last <- srcrefs[[i]][[3]]
    tibble::tibble(
      name = def$name,
      line = first,
      code_lines = sum(code_lines >= first & code_lines <= last),
      n_args = def$n_args
    )
  })

  vctrs::vec_rbind(empty_function_defs(), !!!defs)
}

#' If `expr` assigns a function to a name, return its name and arity
#' @noRd
as_function_definition <- function(expr) {
  # The head must be a plain name: `pkg::f(a, b)` or `obj$f(a, b)` have a
  # call as their head, which is never an assignment.
  if (!is.call(expr) || length(expr) != 3 || !is.symbol(expr[[1]])) {
    return(NULL)
  }
  op <- as.character(expr[[1]])
  if (!op %in% c("<-", "=", "<<-")) {
    return(NULL)
  }
  target <- expr[[2]]
  value <- expr[[3]]
  is_function <- is.call(value) && identical(value[[1]], as.name("function"))
  is_name <- is.symbol(target) || (is.character(target) && length(target) == 1)
  if (!is_function || !is_name) {
    return(NULL)
  }
  list(name = as.character(target), n_args = length(value[[2]]))
}

#' Zero-row function table with the right column types
#' @noRd
empty_function_defs <- function() {
  tibble::tibble(
    name = character(),
    line = integer(),
    code_lines = integer(),
    n_args = integer()
  )
}

#' Exports declared in a package's `NAMESPACE`, read without running it
#'
#' `base::parseNamespaceFile()` evaluates `if ()` conditions and some
#' directive arguments, so it would run code from the package being
#' inspected. Here the file is only parsed: `export()` and `exportPattern()`
#' directives are collected, from both branches of any `if ()`.
#'
#' @return A list with character vectors `exports` and `patterns`, or `NULL`
#'   if the package has no readable `NAMESPACE`.
#' @noRd
namespace_info <- function(pkg_path) {
  file <- fs::path(pkg_path, "NAMESPACE")
  if (!fs::file_exists(file)) {
    return(NULL)
  }
  exprs <- tryCatch(
    parse(file, keep.source = FALSE, encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(exprs)) {
    return(NULL)
  }

  ns <- list(exports = character(), patterns = character())
  collect <- function(e) {
    if (!is.call(e) || !is.symbol(e[[1]])) {
      return(invisible())
    }
    directive <- as.character(e[[1]])
    args <- as.list(e)[-1]
    if (directive == "if") {
      # Never evaluate the condition: take both branches.
      lapply(args[-1], collect)
    } else if (directive == "{") {
      lapply(args, collect)
    } else if (directive %in% c("export", "exportPattern")) {
      values <- unlist(lapply(args, function(a) {
        if (is.symbol(a) || is.character(a)) as.character(a)
      }))
      field <- if (directive == "export") "exports" else "patterns"
      ns[[field]] <<- c(ns[[field]], values)
    }
    invisible()
  }
  for (e in exprs) {
    collect(e)
  }
  ns
}

#' Which names a `NAMESPACE` exports (`NA` if there is none)
#' @noRd
is_exported <- function(names, ns) {
  if (is.null(ns)) {
    return(rep(NA, length(names)))
  }
  exported <- names %in% ns$exports
  for (pattern in ns$patterns) {
    matched <- tryCatch(
      suppressWarnings(grepl(pattern, names)),
      error = function(e) FALSE
    )
    exported <- exported | matched
  }
  exported
}
