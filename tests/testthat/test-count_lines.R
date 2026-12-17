test_that("count_lines detects every way of writing a function", {
  expect_equal(count_lines("f <- function(x) x")$function_lines, 1)
  expect_equal(count_lines(c("f = function(x) {", "x", "}"))$function_lines, 3)
  expect_equal(count_lines(c("f <- \\(x) {", "x", "}"))$function_lines, 3)
  expect_equal(count_lines("lapply(1:3, function(i) i)")$function_lines, 1)
  expect_equal(count_lines("x <- 1")$function_lines, 0)
  expect_false(count_lines("x <- 1")$has_function)
  expect_true(count_lines("lapply(1:3, \\(i) i)")$has_function)
})

test_that("count_lines does not spill past a one-line function", {
  lines <- c("f <- function(x) x", "y <- 1", "z <- 2")
  expect_equal(count_lines(lines)$function_lines, 1)
})

test_that("count_lines counts nested functions once", {
  lines <- c("outer <- function() {", "  inner <- function() 1", "  inner()", "}")
  expect_equal(count_lines(lines)$function_lines, 4)
})

test_that("function_lines only counts code, not comments or blanks inside", {
  lines <- c("f <- function() {", "  # note", "", "  1", "}")
  counts <- count_lines(lines)
  expect_equal(counts$function_lines, 3)
  expect_equal(counts$code, 3)
})

test_that("count_lines is not fooled by braces or # inside strings", {
  lines <- c(
    "f <- function() {",
    "  msg <- \"{ unbalanced\"",
    "}",
    "x <- \"",
    "# inside a string",
    "",
    "#' also inside",
    "\""
  )
  counts <- count_lines(lines)
  expect_equal(counts$function_lines, 3)
  expect_equal(counts$code, 8)
  expect_equal(counts$comment, 0)
  expect_equal(counts$roxygen, 0)
  expect_equal(counts$blank, 0)
})

test_that("count_lines separates code, comments, roxygen and blank lines", {
  lines <- c("#' Title", "", "# note", "x <- 1 # trailing", "   ")
  counts <- count_lines(lines)
  expect_equal(counts$total, 5)
  expect_equal(counts$code, 1)
  expect_equal(counts$roxygen, 1)
  expect_equal(counts$comment, 1)
  expect_equal(counts$blank, 2)
})

test_that("count_lines handles empty and comment-only input", {
  expect_equal(count_lines(character())$total, 0)
  counts <- count_lines(c("# a", "#' b"))
  expect_equal(counts$comment, 1)
  expect_equal(counts$roxygen, 1)
  expect_equal(counts$code, 0)
})

test_that("count_lines warns and falls back when code does not parse", {
  lines <- c("# broken", "f <- function(x) {", "  x +")
  expect_warning(counts <- count_lines(lines, label = "R/broken.R"), "R/broken.R")
  expect_equal(counts$total, 3)
  expect_equal(counts$comment, 1)
  expect_equal(counts$code, 2)
  expect_equal(counts$function_lines, 0)
  expect_true(counts$has_function)
})

test_that("latin1 files are read without warnings", {
  file <- withr::local_tempfile(fileext = ".R")
  # "# Gr\xfc\xdfe" and a function, written as latin1 bytes
  writeBin(c(charToRaw("# Gr"), as.raw(c(0xfc, 0xdf)), charToRaw("e\nf <- function(x) {\n  \"caf"),
             as.raw(0xe9), charToRaw("\"\n}\n")), file)

  lines <- expect_no_warning(read_r_lines(file))
  expect_true(all(validUTF8(lines)))
  expect_equal(lines[[1]], "# Gr\u00fc\u00dfe")

  counts <- expect_no_warning(analyse_r_file(file))
  expect_equal(counts$comment, 1)
  expect_equal(counts$function_lines, 3)
})

test_that("UTF-8 files are read unchanged", {
  file <- withr::local_tempfile(fileext = ".R")
  writeLines(enc2utf8("x <- \"caf\u00e9\""), file, useBytes = TRUE)
  expect_equal(read_r_lines(file), "x <- \"caf\u00e9\"")
})
