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

test_that(".lmc_html_tables() finds every table in markdown", {
  md <- "# T\n\n<table>\n<tr><td>a</td></tr>\n</table>\n\ntext\n\n<table><tr><td>b</td></tr></table>"
  expect_length(macrox:::.lmc_html_tables(md), 2L)
})

test_that("select_table_localmodelcpu() explains how to install when lit is missing", {
  withr::local_options(macrox.lit_path = NULL)
  withr::local_envvar(MACROX_LIT = NA, PATH = "")
  testthat::local_mocked_bindings(.lmc_venv_dir = function() tempfile(), .package = "macrox")
  sess <- structure(list(path = "x.pdf"), class = "macrox_session")
  expect_error(select_table_localmodelcpu(sess, "t", 1), "setup_localmodelcpu")
})

test_that("select_table_localmodelcpu() extracts a table end to end", {
  lit <- macrox:::.lmc_find_lit()
  skip_if(is.null(lit), "LiteParse (`lit`) is not installed")
  pdf <- testthat::test_path("..", "..", "AIM_Stats_Report_060525.pdf")
  skip_if(!file.exists(pdf), "AIM report not available (source checkout only)")
  sess <- mx_session(pdf)
  expect_no_error(select_table_localmodelcpu(sess, "t", 9))
  df <- get_table(sess, "t")
  expect_equal(dim(df), c(27L, 9L))
  expect_equal(df[[1]][1], "Carlow")
  expect_equal(df[[4]][1], "21,997")
})
