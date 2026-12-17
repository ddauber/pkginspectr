two_packages <- function() {
  new_pkginspectr_tbl(tibble::tibble(
    package = c("a", "b"),
    version = c("1.0", "2.0"),
    n_files = c(10, 20),
    n_dirs = c(2, 3),
    n_r_files = c(4, 5),
    total_lines = c(100, 400),
    code_lines = c(60, 300),
    score = c(0.5, 0.9)
  ))
}

history_result <- function() {
  new_pkginspectr_tbl(tibble::tibble(
    package = c("a", "a", "b", "b"),
    version = c("1.0", "1.1", "0.1", "0.2"),
    date = as.Date(c("2020-01-01", "2021-01-01", "2020-06-01", NA)),
    code_lines = c(10, 20, 5, 8),
    test_lines = c(1, 2, 3, 4)
  ))
}

# pkg_long ---------------------------------------------------------------------

test_that("pkg_long gives one row per package and metric", {
  long <- pkg_long(two_packages())
  expect_s3_class(long, "tbl_df")
  expect_false(inherits(long, "pkginspectr_tbl"))
  expect_named(long, c("package", "version", "metric", "value"))
  expect_equal(nrow(long), 2 * 6)
  expect_equal(long$metric[1:6], names(two_packages())[3:8])
  expect_equal(long$package, rep(c("a", "b"), each = 6))
  expect_equal(long$value[long$package == "b" & long$metric == "code_lines"], 300)
})

test_that("pkg_long keeps dates and the order of `metrics`", {
  long <- pkg_long(history_result(), metrics = c("test_lines", "code_lines"))
  expect_named(long, c("package", "version", "date", "metric", "value"))
  expect_equal(long$metric[1:2], c("test_lines", "code_lines"))
  expect_s3_class(long$date, "Date")
})

test_that("pkg_long works on real results", {
  x <- example_result()
  long <- pkg_long(x)
  expect_equal(nrow(long), nrow(x) * (ncol(x) - 2))
  expect_type(long$value, "double")
})

test_that("pkg_long validates `metrics`", {
  expect_error(pkg_long(two_packages(), metrics = "nope"), "Not found")
  expect_error(pkg_long(two_packages(), metrics = "version"), "Not found")
  expect_error(pkg_long(two_packages(), metrics = 1), "character vector")
  expect_error(pkg_long(1:3), "must be a data frame")
})

# autoplot ---------------------------------------------------------------------

test_that("autoplot defaults to the metric view for pkg_inspect() results", {
  skip_if_not_installed("ggplot2")
  p <- ggplot2::autoplot(two_packages())
  expect_s3_class(p, "ggplot")
  expect_s3_class(p$layers[[1]]$geom, "GeomCol")
  expect_s3_class(p$facet, "FacetWrap")
  expect_equal(levels(p$data$metric), names(two_packages())[3:8])
  expect_equal(levels(p$data$label), c("b", "a"))
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("autoplot plots only the chosen metrics", {
  skip_if_not_installed("ggplot2")
  p <- ggplot2::autoplot(two_packages(), metrics = c("code_lines", "n_r_files"))
  expect_equal(levels(p$data$metric), c("code_lines", "n_r_files"))
  expect_equal(p$labels$title, "Package summary")
})

test_that("package view shows shares of n_files and total_lines", {
  skip_if_not_installed("ggplot2")
  p <- ggplot2::autoplot(two_packages(), type = "package")
  expect_s3_class(p$facet, "FacetGrid")
  d <- p$data
  expect_false(any(c("n_dirs", "score") %in% d$metric))
  expect_equal(d$share[d$package == "a" & d$metric == "n_r_files"], 0.4)
  expect_equal(d$share[d$package == "b" & d$metric == "code_lines"], 0.75)
  expect_equal(
    levels(d$block),
    c("Files (share of n_files)", "Lines (share of total_lines)")
  )
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("package view needs a total to share against", {
  skip_if_not_installed("ggplot2")
  x <- two_packages()
  expect_error(
    ggplot2::autoplot(x, type = "package", metrics = "score"),
    "type = \"metric\""
  )
})

test_that("autoplot defaults to a time view for pkg_history() results", {
  skip_if_not_installed("ggplot2")
  expect_message(p <- ggplot2::autoplot(history_result()), "1 release without a date")
  expect_s3_class(p$layers[[1]]$geom, "GeomLine")
  expect_s3_class(p$layers[[2]]$geom, "GeomPoint")
  expect_false(anyNA(p$data$date))
  expect_equal(rlang::as_label(p$mapping$colour), "package")
  expect_equal(p$labels$title, "Package history")
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("one package's history gets a single colour and a named title", {
  skip_if_not_installed("ggplot2")
  h <- history_result()
  h <- h[h$package == "a", ]
  p <- ggplot2::autoplot(h)
  expect_null(p$mapping$colour)
  expect_equal(p$labels$title, "Package history of a")
})

test_that("history results can still use the other views", {
  skip_if_not_installed("ggplot2")
  p <- ggplot2::autoplot(history_result(), type = "metric")
  expect_true(all(c("a 1.0", "a 1.1") %in% levels(p$data$label)))
})

test_that("autoplot validates its arguments", {
  skip_if_not_installed("ggplot2")
  expect_error(ggplot2::autoplot(two_packages(), type = "time"), "date")
  expect_error(ggplot2::autoplot(two_packages(), type = "pie"), "must be one of")
  expect_error(ggplot2::autoplot(two_packages(), colour = "red"))
})
