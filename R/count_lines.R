#' Read and classify the lines of one R file
#'
#' @param file Path to the file.
#' @param label Name used in warnings (usually the package-relative path).
#' @return See `count_lines()`.
#' @keywords internal
#' @noRd
analyse_r_file <- function(file, label = file) {
  count_lines(read_r_lines(file), label = label)
}

#' Read the lines of an R source file as UTF-8
#'
#' Files are read as UTF-8. Lines that are not valid UTF-8, as in older
#' packages declaring `Encoding: latin1`, are converted from latin1, so they
#' can be parsed and matched without translation warnings.
#'
#' @param file Path to the file.
#' @return Character vector of lines in UTF-8.
#' @keywords internal
#' @noRd
read_r_lines <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  bad <- !validUTF8(lines)
  if (any(bad)) {
    lines[bad] <- iconv(lines[bad], from = "latin1", to = "UTF-8", sub = "byte")
  }
  lines
}

#' Classify lines of R code using the parser
#'
#' Every line is exactly one of code, comment, roxygen or blank, so those four
#' counts add up to `total`.
#'
#' @param lines Character vector of source lines.
#' @param label Name used in the warning if parsing fails.
#' @return A list with integer counts `total`, `code`, `comment`, `roxygen`,
#'   `blank`, `function_lines` and logical `has_function`.
#' @keywords internal
#' @noRd
count_lines <- function(lines, label = "<text>") {
  n <- length(lines)
  if (n == 0) {
    return(list(
      total = 0L, code = 0L, comment = 0L, roxygen = 0L, blank = 0L,
      function_lines = 0L, has_function = FALSE
    ))
  }

  is_blank <- grepl("^\\s*$", lines)
  is_roxygen_text <- grepl("^\\s*#'", lines)
  pd <- parse_lines(lines, label)

  if (is.null(pd)) {
    # Parse failure: classify by line prefix; function lines unknown.
    is_comment_text <- grepl("^\\s*#", lines)
    blank <- sum(is_blank)
    comment <- sum(is_comment_text & !is_roxygen_text)
    roxygen <- sum(is_roxygen_text)
    return(list(
      total = n,
      code = n - blank - comment - roxygen,
      comment = comment,
      roxygen = roxygen,
      blank = blank,
      function_lines = 0L,
      has_function = any(grepl("\\bfunction\\s*\\(|\\\\\\s*\\(", lines))
    ))
  }

  terminals <- pd[pd$terminal, , drop = FALSE]
  comment_tok <- terminals[terminals$token == "COMMENT", , drop = FALSE]
  code_lines <- code_line_numbers(pd)
  comment_only <- setdiff(unique(comment_tok$line1), code_lines)

  fun_tok <- terminals[terminals$token %in% c("FUNCTION", "'\\\\'"), ,
    drop = FALSE
  ]
  fun_expr <- pd[pd$id %in% fun_tok$parent, , drop = FALSE]
  fun_lines <- intersect(span_lines(fun_expr$line1, fun_expr$line2), code_lines)

  comment <- sum(!is_roxygen_text[comment_only])
  roxygen <- sum(is_roxygen_text[comment_only])
  blank <- sum(is_blank[setdiff(seq_len(n), code_lines)])

  list(
    total = n,
    code = n - comment - roxygen - blank,
    comment = comment,
    roxygen = roxygen,
    blank = blank,
    function_lines = length(fun_lines),
    has_function = nrow(fun_tok) > 0
  )
}

#' Parse lines and return parse data, or `NULL` with a warning on failure
#' @noRd
parse_lines <- function(lines, label) {
  tryCatch(
    {
      exprs <- parse(text = lines, keep.source = TRUE)
      utils::getParseData(exprs, includeText = FALSE)
    },
    error = function(e) {
      reason <- conditionMessage(e)
      cli::cli_warn(c(
        "Could not parse {.file {label}}; its function lines are not counted.",
        "x" = "{reason}"
      ))
      NULL
    }
  )
}

#' Line numbers that contain code (any token other than a comment)
#'
#' A token can span lines (multi-line strings), so its whole range counts.
#' @noRd
code_line_numbers <- function(pd) {
  code_tok <- pd[pd$terminal & pd$token != "COMMENT", , drop = FALSE]
  span_lines(code_tok$line1, code_tok$line2)
}

#' Unique line numbers covered by a set of `line1`-`line2` ranges
#' @noRd
span_lines <- function(line1, line2) {
  if (length(line1) == 0) {
    return(integer())
  }
  unique(unlist(Map(seq.int, line1, line2), use.names = FALSE))
}
