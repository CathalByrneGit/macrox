test_that(".html_table_to_df() flattens a two-level header with colspans", {
  html <- paste0(
    "<table>",
    "<tr><th>County</th><th colspan=\"2\">Beef</th><th>Total</th></tr>",
    "<tr><th></th><th>Male</th><th>Female</th><th></th></tr>",
    "<tr><td>Carlow</td><td>11,554</td><td>10,443</td><td>21,997</td></tr>",
    "<tr><td>Cavan</td><td>30,815</td><td>28,788</td><td>59,603</td></tr>",
    "</table>")
  df <- macrox:::.html_table_to_df(html)
  expect_equal(dim(df), c(2L, 4L))
  expect_equal(names(df), c("County", "Beef.Male", "Beef.Female", "Total"))
  expect_equal(df$Beef.Female, c("10,443", "28,788"))
})

test_that(".html_table_to_df() expands rowspans in body and header", {
  html <- paste0(
    "<table>",
    "<tr><th rowspan=\"2\">Region</th><th>A</th><th>B</th></tr>",
    "<tr><th>x</th><th>y</th></tr>",
    "<tr><td rowspan=\"2\">North</td><td>1</td><td>2</td></tr>",
    "<tr><td>3</td><td>4</td></tr>",
    "</table>")
  df <- macrox:::.html_table_to_df(html)
  expect_equal(names(df), c("Region", "A.x", "B.y"))
  expect_equal(df$Region, c("North", "North"))
  expect_equal(df[[3]], c("2", "4"))
})

test_that(".html_table_to_df() unescapes entities and drops inner tags", {
  html <- "<table><tr><th>Name</th><th>V</th></tr><tr><td>A &amp; B<br/>c</td><td><b>1</b></td></tr></table>"
  df <- macrox:::.html_table_to_df(html)
  expect_equal(df$Name, "A & B c")
  expect_equal(df$V, "1")
})

test_that(".lm_html_tables() finds every table in markdown", {
  md <- "# T\n\n<table>\n<tr><td>a</td></tr>\n</table>\n\ntext\n\n<table><tr><td>b</td></tr></table>"
  expect_length(macrox:::.lm_html_tables(md), 2L)
})

test_that("select_table_local_model() explains how to install when lit is missing", {
  withr::local_options(macrox.lit_path = NULL)
  withr::local_envvar(MACROX_LIT = NA, PATH = "")
  testthat::local_mocked_bindings(.lm_venv_dir = function() tempfile(), .package = "macrox")
  sess <- structure(list(path = "x.pdf"), class = "macrox_session")
  expect_error(select_table_local_model(sess, "t", 1), "setup_local_model")
})

test_that("select_table_local_model() extracts a table end to end", {
  lit <- macrox:::.lm_find_lit()
  skip_if(is.null(lit), "LiteParse (`lit`) is not installed")
  pdf <- testthat::test_path("..", "..", "AIM_Stats_Report_060525.pdf")
  skip_if(!file.exists(pdf), "AIM report not available (source checkout only)")
  sess <- mx_session(pdf)
  expect_no_error(select_table_local_model(sess, "t", 9))
  df <- get_table(sess, "t")
  expect_equal(dim(df), c(27L, 9L))
  expect_equal(df[[1]][1], "Carlow")
  expect_equal(df[[4]][1], "21,997")
})

test_that("detect_tables_quietly(method = 'local_model') filters by min_rows per page", {
  fake <- list(data.frame(a = 1:3), data.frame(a = integer(0)))
  testthat::local_mocked_bindings(
    .lm_page_tables = function(path, page, ocr = "auto") if (page == 2) fake else list(),
    .package = "macrox"
  )
  testthat::local_mocked_bindings(
    pdf_info = function(...) list(pages = 3L), .package = "pdftools"
  )
  out <- detect_tables_quietly("x.pdf", pages = 1:3, method = "local_model", min_rows = 1L)
  expect_named(out, "2")
  expect_length(out[["2"]], 1L)
})

test_that("select_table_local_model() records a replayable step", {
  testthat::local_mocked_bindings(
    .lm_page_tables = function(path, page, ocr = "auto") list(data.frame(a = c("1", "2"))),
    .package = "macrox"
  )
  sess <- make_sess()
  suppressMessages(select_table_local_model(sess, "t", page = 4))
  expect_equal(sess$steps[[length(sess$steps)]]$step, "select_table_local_model")
  expect_equal(sess$steps[[length(sess$steps)]]$page, 4L)
  expect_equal(nrow(sess$tables$t), 2L)
})

test_that("Docling entry points warn once about deprecation", {
  env <- macrox:::.macrox_docling_env
  assign("deprecation_warned", FALSE, envir = env)
  expect_warning(macrox:::.docling_deprecated(), "deprecated")
  expect_no_warning(macrox:::.docling_deprecated())
})
