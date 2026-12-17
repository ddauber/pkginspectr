test_that("pkg_inspect returns exact counts for the example package", {
  result <- pkg_inspect(fixture_path(), quiet = TRUE)

  expect_s3_class(result, "pkginspectr_tbl")
  expect_equal(nrow(result), 1)
  expect_equal(result$package, "examplepkg")
  expect_equal(result$version, "1.2.3")

  expect_equal(result$n_files, 9)
  expect_equal(result$n_dirs, 6)
  expect_equal(result$n_r_files, 2)
  expect_equal(result$n_function_r_files, 1)
  expect_equal(result$n_non_function_r_files, 1)
  expect_equal(result$n_test_files, 2)
  expect_equal(result$n_vignettes, 1)
  expect_equal(result$n_docs, 1)
  expect_equal(result$n_data_files, 1)

  expect_equal(result$total_lines, 32)
  expect_equal(result$code_lines, 21)
  expect_equal(result$comment_lines, 2)
  expect_equal(result$roxygen_lines, 4)
  expect_equal(result$blank_lines, 5)
  expect_equal(result$r_lines, 25)
  expect_equal(result$test_lines, 7)
  expect_equal(result$other_lines, 0)
  expect_equal(result$function_lines, 7)
})

test_that("line types and locations each add up to total_lines", {
  pkg <- local_fixture_copy()
  fs::dir_create(fs::path(pkg, "data-raw"))
  writeLines(c("# build data", "x <- 1", ""), fs::path(pkg, "data-raw", "make.R"))

  result <- pkg_inspect(pkg, quiet = TRUE)
  with(result, {
    expect_equal(code_lines + comment_lines + roxygen_lines + blank_lines, total_lines)
    expect_equal(r_lines + test_lines + other_lines, total_lines)
    expect_lte(function_lines, code_lines)
    expect_equal(n_function_r_files + n_non_function_r_files, n_r_files)
  })
  expect_equal(result$other_lines, 3)
})

test_that("pkg_inspect respects .Rbuildignore unless include_ignored = TRUE", {
  pkg <- local_fixture_copy()
  fs::dir_create(fs::path(pkg, c(".git", "docs", "data-raw")))
  fs::file_create(fs::path(pkg, c(".git/HEAD", "docs/index.html", ".Rhistory")))
  writeLines(c("x <- 1", "y <- 2"), fs::path(pkg, "data-raw", "make.R"))
  writeLines(c("^docs$", "^data-raw$"), fs::path(pkg, ".Rbuildignore"))

  default <- pkg_inspect(pkg, quiet = TRUE)
  expect_equal(default$n_files, 9)
  expect_equal(default$n_dirs, 6)
  expect_equal(default$total_lines, 32)

  all <- pkg_inspect(pkg, include_ignored = TRUE, quiet = TRUE)
  expect_equal(all$n_files, 11)
  expect_equal(all$n_dirs, 8)
  expect_equal(all$total_lines, 34)
})

test_that("results do not depend on where the package lives on disk", {
  # Parent folders named like package folders used to misclassify every file.
  pkg <- local_fixture_copy(parent = fs::path("tests", "man", "data"))
  expect_true(grepl("/tests/man/data/", pkg, fixed = TRUE))

  expect_equal(
    pkg_inspect(pkg, quiet = TRUE)[-1],
    pkg_inspect(fixture_path(), quiet = TRUE)[-1]
  )
})

test_that("pkg_inspect analyses several packages at once", {
  result <- pkg_inspect(c(fixture_path(), local_fixture_copy()), quiet = TRUE)
  expect_equal(nrow(result), 2)
  expect_s3_class(result, "pkginspectr_tbl")
})

test_that("pkg_inspect reports progress and when it is done, unless quiet", {
  messages <- cli::ansi_strip(capture_messages(pkg_inspect(fixture_path())))
  messages <- messages[nzchar(trimws(messages))]
  expect_match(messages[1], "Inspecting examplepkg 1.2.3")
  expect_match(messages[length(messages)], "Inspected examplepkg 1.2.3 \\[")
  expect_no_message(pkg_inspect(fixture_path(), quiet = TRUE))
})

test_that("runs over several packages tick off each one and sum up", {
  messages <- cli::ansi_strip(capture_messages(
    pkg_inspect(c(fixture_path(), fixture_path()))
  ))
  ticks <- grep("Inspected examplepkg 1.2.3", messages, value = TRUE)
  expect_length(ticks, 2)
  expect_false(any(grepl("Inspecting", messages)))
  expect_match(messages[length(messages)], "Inspected 2 packages \\[")
})

test_that("failed packages get a cross and count in the summary", {
  expect_warning(
    messages <- cli::ansi_strip(capture_messages(
      pkg_inspect(c(fixture_path(), "local::no/such/folder"))
    )),
    "could not be analysed"
  )
  expect_true(any(grepl("Could not analyse \"local::no/such/folder\"", messages)))
  expect_match(messages[length(messages)], "Inspected 1 of 2 packages")
})

test_that("pkg_inspect errors on unresolvable path", {
  withr::local_options(cli.n_colors = 1)
  expect_error(
    pkg_inspect(tempfile("does_not_exist_")),
    regexp = "Could not resolve path .* no such local folder",
    class = "rlang_error"
  )
  expect_error(pkg_inspect("some/bogus/path", quiet = TRUE))
})

test_that("pkg_inspect errors if path is a file", {
  tmp_file <- withr::local_tempfile()
  writeLines("This is not a directory", tmp_file)
  expect_error(
    pkg_inspect(tmp_file, quiet = TRUE),
    "does not exist|Failed to list files|Could not resolve path"
  )
})

test_that("pkg_inspect errors on unreadable folder", {
  skip_on_os("windows")
  skip_if(Sys.info()[["effective_user"]] == "root", "cannot test as root")

  pkg_path <- withr::local_tempdir()
  Sys.chmod(pkg_path, mode = "000")
  withr::defer(Sys.chmod(pkg_path, mode = "700"))

  expect_error(
    suppressWarnings(pkg_inspect(pkg_path, quiet = TRUE)),
    "Failed to list files in"
  )
})

test_that("pkg_inspect warns and returns 0s when no .R files found", {
  pkg_path <- withr::local_tempdir()
  fs::dir_create(fs::path(pkg_path, c("R", "tests", "data-raw")))
  writeLines(c("Package: empty", "Version: 0.0.1"), fs::path(pkg_path, "DESCRIPTION"))
  expect_warning(result <- pkg_inspect(pkg_path, quiet = TRUE), "No .R files found")
  expect_equal(result$version, "0.0.1")
  expect_true(all(unlist(result[c("n_r_files", "total_lines", "code_lines")]) == 0))
})

test_that("pkg_inspect warns once if there is no DESCRIPTION", {
  path <- withr::local_tempdir()
  fs::dir_create(fs::path(path, "R"))
  writeLines("f <- function() 1", fs::path(path, "R", "f.R"))
  warnings <- character()
  result <- withCallingHandlers(
    pkg_inspect(path, quiet = TRUE),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(grep("No DESCRIPTION", warnings), 1)
  expect_true(is.na(result$version))
})

test_that("pkg_inspect warns on malformed DESCRIPTION file", {
  pkg_path <- withr::local_tempdir()
  fs::dir_create(fs::path(pkg_path, "R"))
  writeLines("f <- function() 1", fs::path(pkg_path, "R", "f.R"))
  writeLines("Package: malformed\nVersion", fs::path(pkg_path, "DESCRIPTION"))
  expect_warning(
    result <- pkg_inspect(pkg_path, quiet = TRUE),
    "Failed to read DESCRIPTION"
  )
  expect_true(is.na(result$version))
})

test_that("pkginspectr_example() points at the bundled package", {
  expect_true(fs::file_exists(fs::path(pkginspectr_example(), "DESCRIPTION")))
})
