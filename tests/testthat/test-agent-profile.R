make_pdf <- function() {
  f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f); graphics::plot.new(); graphics::text(0.5, 0.5, "County Total"); grDevices::dev.off()
  f
}
one_table <- function(...) list(matrix(c("County", "Total", "Carlow", "12"), 2, byrow = TRUE))

test_that("mx_profile() finds tables through tabulapdf (it silently found none before)", {
  skip_if_not_installed("tabulapdf")
  skip_if_not_installed("pdftools")
  seen <- NULL
  testthat::local_mocked_bindings(
    extract_tables = function(file, pages, method, ...) { seen <<- list(file = file, method = method); one_table() },
    .package = "tabulapdf"
  )
  pdf <- make_pdf()
  p <- mx_profile(pdf, pages = 1L, method = "stream")
  expect_equal(p$pages[[1]]$n_tables, 1L)
  expect_equal(seen$file, pdf)
  expect_equal(seen$method, "stream")
})

test_that("validate_macro() counts tables with the step's own method", {
  skip_if_not_installed("tabulapdf")
  skip_if_not_installed("pdftools")
  seen <- NULL
  testthat::local_mocked_bindings(
    extract_tables = function(file, pages, method, ...) { seen <<- method; one_table() },
    .package = "tabulapdf"
  )
  pdf <- make_pdf()
  ok  <- validate_macro(pdf, list(list(step = "select_table", label = "a", page = 1L,
                                       table_index = 1L, method = "stream")))
  expect_true(ok$valid)
  expect_equal(seen, "stream")
  bad <- validate_macro(pdf, list(list(step = "select_table", label = "a", page = 1L,
                                       table_index = 2L, method = "lattice")))
  expect_false(bad$valid)
  expect_match(paste(bad$errors, collapse = " "), "table_index 2")
})

test_that("validate_macro() does not guess at table counts for non-tabulapdf methods", {
  skip_if_not_installed("pdftools")
  pdf <- make_pdf()
  res <- validate_macro(pdf, list(list(step = "select_table", label = "a", page = 1L,
                                       table_index = 3L, method = "bbox")))
  expect_true(res$valid)
})
