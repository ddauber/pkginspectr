# Pretend to be interactive and answer the question with `answer`, recording
# the questions asked in the returned environment.
local_prompt <- function(answer, threshold = 2, env = parent.frame()) {
  log <- new.env()
  log$questions <- character()
  withr::local_options(
    rlang_interactive = TRUE,
    pkginspectr.ask_threshold = threshold,
    .local_envir = env
  )
  testthat::local_mocked_bindings(
    ask_yes_no = function(question) {
      log$questions <- c(log$questions, question)
      answer
    },
    .env = env
  )
  log
}

test_that("confirm_downloads only asks above the threshold", {
  prompt <- local_prompt(answer = FALSE, threshold = 5)
  expect_true(confirm_downloads(5, "packages", ask = TRUE))
  expect_length(prompt$questions, 0)

  expect_error(confirm_downloads(6, "packages", ask = TRUE), class = "pkginspectr_cancelled")
  expect_match(prompt$questions, "download and analyse 6 packages")
})

test_that("confirm_downloads never asks when ask = FALSE or non-interactive", {
  prompt <- local_prompt(answer = FALSE, threshold = 1)
  expect_true(confirm_downloads(100, "packages", ask = FALSE))

  withr::local_options(rlang_interactive = FALSE)
  expect_true(confirm_downloads(100, "packages", ask = TRUE))
  expect_length(prompt$questions, 0)
})

test_that("cancelling or dismissing the question stops the run", {
  local_prompt(answer = NA, threshold = 1)
  expect_error(confirm_downloads(2, "packages", ask = TRUE), "Cancelled")
})

test_that("pkg_inspect asks before many downloads, counting only uncached ones", {
  local_test_cache()
  net <- local_fake_network(local_tarball())
  prompt <- local_prompt(answer = TRUE, threshold = 2)
  specs <- c("owner/a@v1.0.0", "owner/b@v1.0.0", "owner/c@v1.0.0")

  suppressMessages(pkg_inspect(specs, cache = "persistent"))
  expect_length(prompt$questions, 1)
  expect_match(prompt$questions, "3 packages")
  expect_length(net$urls, 3)

  # Everything is cached now, so a rerun does not ask again.
  suppressMessages(pkg_inspect(specs, cache = "persistent"))
  expect_length(prompt$questions, 1)
})

test_that("declining in pkg_inspect downloads nothing", {
  local_test_cache()
  net <- local_fake_network(local_tarball())
  local_prompt(answer = FALSE, threshold = 1)
  expect_error(
    pkg_inspect(c("owner/a", "owner/b"), quiet = TRUE),
    class = "pkginspectr_cancelled"
  )
  expect_length(net$urls, 0)
  expect_no_error(pkg_inspect(c("owner/a", "owner/b"), quiet = TRUE, ask = FALSE))
})

test_that("pkg_history asks about releases, once", {
  local_test_cache()
  local_fake_network(
    local_tarball("desc"),
    cran_db = c(desc = "1.4.3"),
    archive = c("desc_1.2.0.tar.gz", "desc_1.3.0.tar.gz", "desc_1.4.0.tar.gz")
  )
  prompt <- local_prompt(answer = TRUE, threshold = 2)
  pkg_history("desc", n = Inf, quiet = TRUE)
  expect_length(prompt$questions, 1)
  expect_match(prompt$questions, "4 releases of desc")
})

test_that("needs_download ignores local folders and cached releases", {
  root <- local_test_cache()
  expect_false(needs_download(fixture_path(), "session"))
  expect_true(needs_download("cran::desc", "persistent"))
  expect_true(needs_download("cran::desc@1.4.0", "persistent"))
  fs::dir_create(cran_cache_dest("desc", "1.4.0", "persistent"))
  expect_false(needs_download("cran::desc@1.4.0", "persistent"))
  expect_false(needs_download("not a valid spec!", "session"))
  expect_true(needs_download("owner/repo", "none"))
})

test_that("format_duration gives a rough range", {
  expect_equal(format_duration(10), "under a minute")
  expect_equal(format_duration(60), "1-4 minutes")
  expect_equal(format_duration(5000), "1.4-5.6 hours")
})
