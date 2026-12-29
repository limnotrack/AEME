# Regression test: AEME 0.4.2 removed `data("key_naming", ...)` from ~18
# functions, which then only worked once AEME was *attached* (library(AEME)).
# Scripts and PEST/ensemble workers that call `AEME::fun()` without attaching
# failed with "object 'key_naming' not found". These tests run in a fresh R
# process where AEME is loaded but never attached.

test_that("key_naming is available inside the namespace without attaching AEME", {
  skip_on_cran()
  skip_if_not_installed("processx")

  src <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  # An installed package also has DESCRIPTION and R/, but no .R files there.
  # covr runs the tests from inside the installed package, so check for them.
  is_source <- file.exists(file.path(src, "DESCRIPTION")) &&
    length(list.files(file.path(src, "R"), pattern = "\\.[Rr]$")) > 0
  # Under devtools::test() load the source tree; under R CMD check or covr use the
  # installed copy that is being checked.
  load_code <- if (is_source && requireNamespace("pkgload", quietly = TRUE)) {
    sprintf("pkgload::load_all(%s, attach = FALSE, quiet = TRUE)", deparse(src))
  } else {
    "loadNamespace('AEME')"
  }

  script <- paste(
    load_code,
    "stopifnot(!('package:AEME' %in% search()))",
    "stopifnot(exists('key_naming', envir = asNamespace('AEME'), inherits = FALSE))",
    # A function that references `key_naming` directly (no data() call)
    "stopifnot(is.character(AEME::check_aeme_vars('HYD_temp')))",
    sep = "\n"
  )
  script_file <- withr::local_tempfile(fileext = ".R")
  writeLines(script, script_file)

  res <- processx::run(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", script_file),
    error_on_status = FALSE, timeout = 120
  )
  testthat::expect_equal(res$status, 0L, info = res$stderr)
})
