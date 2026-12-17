#' Reshape package statistics to long format
#'
#' Turn a result of [pkg_inspect()] or [pkg_history()] into one row per
#' package and statistic. This is the shape ggplot2 and most other plotting
#' and summary tools expect, and it is what [autoplot()][autoplot.pkginspectr_tbl]
#' uses internally.
#'
#' @param x A result of [pkg_inspect()] or [pkg_history()], or a subset of
#'   its columns. Any data frame with a `package` column and numeric columns
#'   also works.
#' @param metrics Names of the numeric columns to keep, in the order wanted.
#'   `NULL` (the default) keeps all of them.
#'
#' @return A tibble with the identifying columns of `x` (`package`, and
#'   `version` and `date` when present), then `metric` (the column name, a
#'   character) and `value` (a double). Rows follow the rows of `x`, with
#'   metrics in column order (or the order of `metrics`).
#' @export
#'
#' @examples
#' result <- pkg_inspect(pkginspectr_example(), quiet = TRUE)
#' pkg_long(result)
#' pkg_long(result, metrics = c("code_lines", "comment_lines"))
pkg_long <- function(x, metrics = NULL) {
  check_plot_data(x)
  metrics <- plot_metrics(x, metrics)
  id_cols <- intersect(c("package", "version", "date"), names(x))

  rows <- rep(seq_len(nrow(x)), each = length(metrics))
  out <- x[rows, id_cols, drop = FALSE]
  out <- tibble::as_tibble(as.data.frame(out))
  out$metric <- rep(metrics, times = nrow(x))
  out$value <- as.double(unlist(
    lapply(seq_len(nrow(x)), function(i) unlist(x[i, metrics], use.names = FALSE)),
    use.names = FALSE
  ))
  out
}

#' Plot package statistics with ggplot2
#'
#' Draw results of [pkg_inspect()] or [pkg_history()] as a ggplot. This needs
#' the ggplot2 package; load it with `library(ggplot2)` first. For charts in
#' the console without ggplot2, use [pkg_plot()] or `plot()` instead.
#'
#' There are three views:
#'
#' * `type = "metric"` draws one panel per statistic, with a bar for each
#'   package, for comparing packages. This is the default for
#'   [pkg_inspect()] results.
#' * `type = "package"` draws one panel per package. Bars show each
#'   statistic's share of the package total: `n_files` for file counts and
#'   `total_lines` for line counts. Other columns, and `n_dirs`, have no total
#'   and are left out.
#' * `type = "time"` draws one panel per statistic, with the release date on
#'   the x axis and a line for each package. This is the default for
#'   [pkg_history()] results. Releases without a date are left out.
#'
#' The result is an ordinary ggplot object, so you can add themes, labels and
#' scales to it, or save it with `ggplot2::ggsave()`. For a fully custom
#' chart, start from [pkg_long()] instead.
#'
#' @param object A result of [pkg_inspect()] or [pkg_history()], or a subset
#'   of its columns.
#' @param type `"metric"`, `"package"` or `"time"`; see Details. `NULL` (the
#'   default) uses `"time"` when `object` has a `date` column and `"metric"`
#'   otherwise.
#' @param metrics Names of the numeric columns to plot. `NULL` (the default)
#'   plots all of them.
#' @param ... Not used; must be empty.
#'
#' @return A ggplot object.
#' @exportS3Method ggplot2::autoplot
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   library(ggplot2)
#'   result <- pkg_inspect(pkginspectr_example(), quiet = TRUE)
#'
#'   # One panel per statistic
#'   autoplot(result, metrics = c("code_lines", "comment_lines", "n_r_files"))
#'
#'   # Shares of the package totals
#'   autoplot(result, type = "package")
#' }
autoplot.pkginspectr_tbl <- function(object, type = NULL, metrics = NULL, ...) {
  rlang::check_installed("ggplot2", reason = "to use `autoplot()`.")
  rlang::check_dots_empty()
  check_plot_data(object)

  has_date <- "date" %in% names(object) && inherits(object[["date"]], "Date")
  type <- type %||% if (has_date) "time" else "metric"
  type <- rlang::arg_match(type, c("metric", "package", "time"))
  if (type == "time" && !has_date) {
    cli::cli_abort(c(
      "{.code type = \"time\"} needs a {.field date} column.",
      "i" = "Use it with results of {.fn pkg_history}."
    ))
  }

  switch(
    type,
    metric = autoplot_metric(object, metrics),
    package = autoplot_package(object, metrics),
    time = autoplot_time(object, metrics)
  )
}

# Views -------------------------------------------------------------------------

plot_colour <- "#4670D4"

#' One panel per statistic, one bar per package
#' @noRd
autoplot_metric <- function(x, metrics) {
  long <- pkg_long(x, metrics)
  labels <- vapply(seq_len(nrow(x)), package_label, character(1), x = x)
  long$label <- rep(labels, each = nrow(long) / nrow(x))
  long$label <- factor(long$label, levels = rev(unique(labels)))
  long$metric <- factor(long$metric, levels = unique(long$metric))

  ggplot2::ggplot(long, ggplot2::aes(x = .data$value, y = .data$label)) +
    ggplot2::geom_col(fill = plot_colour) +
    ggplot2::facet_wrap(ggplot2::vars(.data$metric), scales = "free_x") +
    ggplot2::scale_x_continuous(labels = format_count) +
    ggplot2::labs(x = NULL, y = NULL, title = plot_title(x, metrics)) +
    ggplot2::theme_minimal()
}

#' One panel per package; bars are shares of n_files or total_lines
#' @noRd
autoplot_package <- function(x, metrics) {
  metrics <- plot_metrics(x, metrics)
  blocks <- plot_blocks(x[c("package", metrics)])
  blocks <- Filter(function(b) !is.null(b$denom), blocks)

  parts <- lapply(blocks, function(block) {
    cols <- setdiff(block$cols, block$no_share)
    if (length(cols) == 0) {
      return(NULL)
    }
    long <- pkg_long(x, cols)
    denom <- rep(x[[block$denom]], each = length(cols))
    long$share <- ifelse(!is.na(denom) & denom > 0, long$value / denom, NA_real_)
    long$block <- paste0(block$label, " (share of ", block$denom, ")")
    long$header <- rep(
      vapply(seq_len(nrow(x)), package_header, character(1), x = x),
      each = length(cols)
    )
    long
  })
  parts <- Filter(Negate(is.null), parts)
  if (length(parts) == 0) {
    cli::cli_abort(
      c(
        "{.code type = \"package\"} needs file counts with {.field n_files} or line counts with {.field total_lines}.",
        "i" = "Use {.code type = \"metric\"} to compare other columns."
      ),
      call = rlang::caller_env()
    )
  }
  long <- vctrs::vec_rbind(!!!unname(parts))
  long$metric <- factor(long$metric, levels = rev(unique(long$metric)))
  long$header <- factor(long$header, levels = unique(long$header))
  long$block <- factor(long$block, levels = unique(long$block))

  ggplot2::ggplot(long, ggplot2::aes(x = .data$share, y = .data$metric)) +
    ggplot2::geom_col(fill = plot_colour) +
    ggplot2::facet_grid(
      rows = ggplot2::vars(.data$block),
      cols = ggplot2::vars(.data$header),
      scales = "free_y",
      space = "free_y"
    ) +
    ggplot2::scale_x_continuous(labels = format_percent) +
    ggplot2::labs(x = NULL, y = NULL, title = plot_title(x, metrics)) +
    ggplot2::theme_minimal()
}

#' One panel per statistic over release dates, one line per package
#' @noRd
autoplot_time <- function(x, metrics) {
  long <- pkg_long(x, metrics)
  missing_date <- is.na(long$date)
  if (any(missing_date)) {
    n <- sum(is.na(x$date))
    cli::cli_inform("Leaving out {n} release{?s} without a date.")
    long <- long[!missing_date, ]
  }
  long$metric <- factor(long$metric, levels = unique(long$metric))
  several <- length(unique(long$package)) > 1

  aes <- if (several) {
    ggplot2::aes(x = .data$date, y = .data$value, colour = .data$package)
  } else {
    ggplot2::aes(x = .data$date, y = .data$value, group = .data$package)
  }
  line <- if (several) ggplot2::geom_line() else ggplot2::geom_line(colour = plot_colour)
  point <- if (several) {
    ggplot2::geom_point(size = 0.8)
  } else {
    ggplot2::geom_point(colour = plot_colour, size = 0.8)
  }

  title <- if (several) {
    "Package history"
  } else {
    paste("Package history of", unique(long$package))
  }

  ggplot2::ggplot(long, aes) +
    line +
    point +
    ggplot2::facet_wrap(ggplot2::vars(.data$metric), scales = "free_y") +
    ggplot2::scale_y_continuous(labels = format_count) +
    ggplot2::labs(x = NULL, y = NULL, colour = NULL, title = title) +
    ggplot2::theme_minimal()
}

# Helpers -----------------------------------------------------------------------

#' Validate `metrics`, or default to all numeric non-identifier columns
#' @noRd
plot_metrics <- function(x, metrics, call = rlang::caller_env()) {
  numeric <- names(x)[vapply(x, is.numeric, logical(1))]
  numeric <- setdiff(numeric, c("package", "version", "date"))
  if (is.null(metrics)) {
    return(numeric)
  }
  if (!is.character(metrics) || length(metrics) == 0 || anyNA(metrics)) {
    cli::cli_abort(
      "{.arg metrics} must be a character vector of column names.",
      call = call
    )
  }
  unknown <- setdiff(metrics, numeric)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "{.arg metrics} must name numeric columns of the data.",
        "x" = "Not found: {.val {unknown}}."
      ),
      call = call
    )
  }
  unique(metrics)
}

#' Chart title from the kinds of column plotted
#' @noRd
plot_title <- function(x, metrics) {
  metrics <- plot_metrics(x, metrics)
  sub("^pkginspectr: ", "", default_plot_title(plot_blocks(x[c("package", metrics)])))
}

format_percent <- function(x) {
  ifelse(is.na(x), NA_character_, paste0(round(100 * x), "%"))
}

format_count <- function(x) {
  out <- format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  out[is.na(x)] <- NA_character_
  out
}
