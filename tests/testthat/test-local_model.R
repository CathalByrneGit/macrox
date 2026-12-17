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
    .lm_page_tables = function(path, page, ocr = "auto", bbox = FALSE, backend = NULL) if (page == 2) fake else list(),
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
    .lm_page_tables = function(path, page, ocr = "auto", bbox = FALSE, backend = NULL) list(data.frame(a = c("1", "2"))),
    .package = "macrox"
  )
  sess <- make_sess()
  suppressMessages(select_table_local_model(sess, "t", page = 4))
  expect_equal(sess$steps[[length(sess$steps)]]$step, "select_table_local_model")
  expect_equal(sess$steps[[length(sess$steps)]]$page, 4L)
  expect_equal(nrow(sess$tables$t), 2L)
})

test_that("replaying a legacy select_table_docling step explains the removal", {
  sess <- make_sess()
  expect_error(
    macrox:::.dispatch_step(sess, list(step = "select_table_docling", label = "t", page = 1)),
    "select_table_local_model"
  )
})

# ---- table positions ------------------------------------------------------

make_words <- function() {
  # a 5-row x 3-col table plus a stray repeat of "11" far away and a page number
  rows <- do.call(rbind, lapply(1:5, function(r) data.frame(
    x = c(100, 200, 300), y = 200 + 15 * r, width = 30, height = 10,
    text = c(paste0("name", r), as.character(10 * r), as.character(100 * r)),
    stringsAsFactors = FALSE)))
  hdr <- data.frame(x = c(100, 200, 300), y = 180, width = 30, height = 10,
                    text = c("County", "Male", "Total"), stringsAsFactors = FALSE)
  stray <- data.frame(x = 20, y = 700, width = 10, height = 10, text = "10",
                      stringsAsFactors = FALSE)
  rbind(hdr, rows, stray)
}

test_that(".lm_table_bbox() boxes the table, adds the header, ignores strays", {
  testthat::local_mocked_bindings(.lm_words = function(path) list(make_words()), .package = "macrox")
  df <- data.frame(County = paste0("name", 1:5), Male = as.character(10 * 1:5),
                   Total = as.character(100 * 1:5))
  bb <- macrox:::.lm_table_bbox(df, "x.pdf", 1L)
  expect_named(bb, c("top", "left", "bottom", "right"))
  expect_lt(bb[["top"]], 181)      # header row included
  expect_equal(bb[["left"]], 98)   # stray at x = 20 ignored
  expect_equal(bb[["right"]], 332)
  expect_lt(bb[["bottom"]], 300)   # stray at y = 700 ignored
})

test_that(".lm_table_bbox() returns NULL without a text layer or enough matches", {
  testthat::local_mocked_bindings(.lm_words = function(path) list(make_words()[0, ]), .package = "macrox")
  expect_null(macrox:::.lm_table_bbox(data.frame(a = "1"), "x.pdf", 1L))
  testthat::local_mocked_bindings(.lm_words = function(path) NULL, .package = "macrox")
  expect_null(macrox:::.lm_table_bbox(data.frame(a = "1"), "x.pdf", 1L))
})

test_that(".scan_boxes() returns only tables that have a position", {
  a <- data.frame(x = 1); attr(a, "mx_bbox") <- c(top = 1, left = 2, bottom = 3, right = 4)
  b <- data.frame(x = 1)
  res <- list("9" = list(a, b), "10" = list(b))
  boxes <- macrox:::.scan_boxes(res, 9L)
  expect_length(boxes, 1L)
  expect_equal(boxes[[1]]$index, 1L)
  expect_length(macrox:::.scan_boxes(res, 10L), 0L)
  expect_length(macrox:::.scan_boxes(NULL, 9L), 0L)
})

test_that(".annotate_page() draws detected boxes without error", {
  skip_if_not_installed("magick")
  skip_if_not_installed("pdftools")
  pdf <- tempfile(fileext = ".pdf"); grDevices::pdf(pdf); graphics::plot.new(); grDevices::dev.off()
  raw <- pdftools::pdf_render_page(pdf, page = 1, dpi = 50, numeric = FALSE)
  img <- macrox:::.annotate_page(raw, NULL, pdf, 1L, 50,
           boxes = list(list(index = 1L, bbox = c(top = 50, left = 50, bottom = 300, right = 400))))
  expect_s3_class(img, "magick-image")
  plain <- macrox:::.annotate_page(raw, NULL, pdf, 1L, 50)
  expect_false(identical(magick::image_data(img), magick::image_data(plain)))
})

# ---- background jobs (the app's whole-document scan) -----------------------

fake_lit <- function(body, exit = 0L) {
  f <- tempfile(fileext = ".sh")
  writeLines(c("#!/bin/sh",
    'while [ $# -gt 0 ]; do if [ "$1" = "-o" ]; then out="$2"; fi; shift; done',
    body, paste("exit", exit)), f)
  Sys.chmod(f, "0755")
  f
}

wait_for_job <- function(job, timeout = 10) {
  t0 <- Sys.time()
  while (!macrox:::.lm_job_done(job) && as.numeric(Sys.time() - t0, units = "secs") < timeout) Sys.sleep(0.05)
}

test_that("a background job returns immediately and yields the parsed table", {
  skip_on_os("windows")
  lit <- fake_lit('printf "<table><tr><th>A</th><th>B</th></tr><tr><td>1</td><td>2</td></tr></table>" > "$out"')
  withr::local_options(macrox.lit_path = lit)
  t0 <- Sys.time()
  job <- macrox:::.lm_start_job("doc with space.pdf", 3L)
  expect_lt(as.numeric(Sys.time() - t0, units = "secs"), 2)
  wait_for_job(job)
  expect_true(macrox:::.lm_job_done(job))
  res <- macrox:::.lm_job_result(job, bbox = FALSE)
  expect_length(res, 1L)
  expect_equal(dim(res[[1]]), c(1L, 2L))
  expect_false(file.exists(job$rc))   # temp files cleaned up
})

test_that("a failing background job reports the exit status", {
  skip_on_os("windows")
  withr::local_options(macrox.lit_path = fake_lit("", exit = 3L))
  job <- macrox:::.lm_start_job("x.pdf", 1L)
  wait_for_job(job)
  expect_error(macrox:::.lm_job_result(job), "exit status 3")
})

# ---- model licence notice -------------------------------------------------

test_that("the licence notice states the revenue/funding limit and competing services", {
  msgs <- testthat::capture_messages(macrox:::.lm_licence_notice())
  txt  <- paste(msgs, collapse = " ")
  expect_match(txt, "not covered by macrox's MIT licence")
  expect_match(txt, "US\\$2M")
  expect_match(txt, "Competing Service")
  expect_match(txt, "not legal advice")
})

test_that("the one-line reminder is shown once per session", {
  cache <- macrox:::.lm_cache
  cache$licence_shown <- NULL
  expect_message(macrox:::.lm_licence_once(), "OCRia-nano")
  expect_no_message(macrox:::.lm_licence_once())
})

test_that("select_table_local_model() shows the reminder on first use", {
  cache <- macrox:::.lm_cache
  cache$licence_shown <- NULL
  testthat::local_mocked_bindings(
    .lm_find_lit = function() NULL, .package = "macrox")
  sess <- make_sess()
  expect_message(
    try(select_table_local_model(sess, "t", 1), silent = TRUE),
    "OCRia-nano")
})

# ---- backends (liteparse / pleias) ------------------------------------------

test_that(".lm_resolve_backend() honours the argument, the option, then what is installed", {
  testthat::local_mocked_bindings(.lm_find_lit = function() NULL, .lm_find_pleias = function() NULL, .package = "macrox")
  withr::local_options(macrox.local_model_backend = NULL)
  expect_equal(macrox:::.lm_resolve_backend(), "liteparse")          # nothing installed
  expect_equal(macrox:::.lm_resolve_backend("pleias"), "pleias")     # explicit wins
  withr::local_options(macrox.local_model_backend = "pleias")
  expect_equal(macrox:::.lm_resolve_backend(), "pleias")             # option
  expect_error(macrox:::.lm_resolve_backend("tesseract"), "should be one of")
})

test_that(".lm_resolve_backend() uses pleias when it is the only one installed", {
  withr::local_options(macrox.local_model_backend = NULL)
  testthat::local_mocked_bindings(.lm_find_lit = function() NULL,
    .lm_find_pleias = function() list(python = "p", model_dir = "d"), .package = "macrox")
  expect_equal(macrox:::.lm_resolve_backend(), "pleias")
  testthat::local_mocked_bindings(.lm_find_lit = function() "lit", .package = "macrox")
  expect_equal(macrox:::.lm_resolve_backend(), "liteparse")          # liteparse first when both
})

test_that("the licence notice differs by backend and pleias shows no reminder", {
  pl <- paste(testthat::capture_messages(macrox:::.lm_licence_notice("pleias")), collapse = " ")
  expect_match(pl, "MIT licensed")
  expect_no_match(pl, "Competing Service")
  lp <- paste(testthat::capture_messages(macrox:::.lm_licence_notice("liteparse")), collapse = " ")
  expect_match(lp, "Competing Service")
  cache <- macrox:::.lm_cache; cache$licence_shown <- NULL
  expect_no_message(macrox:::.lm_licence_once("pleias"))
})

test_that("setup_local_model() rejects an unknown backend", {
  expect_error(setup_local_model("tesseract"), "should be one of")
})

make_fake_pleias <- function(body_extra = "") {
  dir <- tempfile("pleias"); dir.create(file.path(dir, "onnx"), recursive = TRUE)
  dir.create(file.path(dir, "pleias_ocr"))
  writeLines("{}", file.path(dir, "onnx", "manifest.json"))
  py <- tempfile(fileext = ".sh")
  writeLines(c("#!/bin/sh",
    'while [ $# -gt 0 ]; do if [ "$1" = "--out" ]; then out="$2"; fi; shift; done',
    'printf "<table><tr><th>A</th><th>B</th></tr><tr><td>1</td><td>2</td></tr></table>" > "$out"',
    'printf "100\\t200\\t500\\t600\\n" > "$out.bbox.tsv"', body_extra), py)
  Sys.chmod(py, "0755")
  list(python = py, dir = dir)
}

make_a4_pdf <- function() {
  f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f, width = 8.27, height = 11.69); graphics::plot.new(); grDevices::dev.off()
  f
}

test_that(".lm_find_pleias() needs both the interpreter and the model folder", {
  fake <- make_fake_pleias()
  withr::local_options(macrox.pleias_python = NULL, macrox.pleias_model_dir = NULL)
  withr::local_envvar(MACROX_PLEIAS_PYTHON = NA, MACROX_PLEIAS_DIR = NA)
  testthat::local_mocked_bindings(.lm_data_dir = function() tempfile("empty"), .package = "macrox")
  expect_null(macrox:::.lm_find_pleias())
  withr::local_options(macrox.pleias_python = fake$python)
  expect_null(macrox:::.lm_find_pleias())                 # no model folder yet
  withr::local_options(macrox.pleias_model_dir = fake$dir)
  found <- macrox:::.lm_find_pleias()
  expect_equal(found$python, fake$python)
  expect_equal(found$model_dir, fake$dir)
})

test_that("the pleias backend returns parsed tables, using the model's box without a text layer", {
  skip_on_os("windows")
  skip_if_not_installed("pdftools")
  fake <- make_fake_pleias(); pdf <- make_a4_pdf()
  withr::local_options(macrox.pleias_python = fake$python, macrox.pleias_model_dir = fake$dir)
  testthat::local_mocked_bindings(.lm_render_page = function(path, page, dpi = 200L) tempfile(fileext = ".png"), .package = "macrox")
  tb <- macrox:::.lm_page_tables(pdf, 1L, bbox = TRUE, backend = "pleias")
  expect_length(tb, 1L)
  expect_equal(dim(tb[[1]]), c(1L, 2L))
  bb <- attr(tb[[1]], "mx_bbox")
  size <- pdftools::pdf_pagesize(pdf)[1, ]
  expect_equal(unname(bb[["left"]]),   100 / 1000 * size$width  - 2, tolerance = 1e-6)
  expect_equal(unname(bb[["top"]]),    200 / 1000 * size$height - 2, tolerance = 1e-6)
  expect_equal(unname(bb[["right"]]),  500 / 1000 * size$width  + 2, tolerance = 1e-6)
  expect_equal(unname(bb[["bottom"]]), 600 / 1000 * size$height + 2, tolerance = 1e-6)
})

test_that("a missing pleias install points at setup_local_model('pleias')", {
  testthat::local_mocked_bindings(.lm_find_pleias = function() NULL, .package = "macrox")
  expect_error(macrox:::.lm_page_tables("x.pdf", 1L, backend = "pleias"), "setup_local_model")
})

test_that(".lm_pleias_boxes() skips malformed lines and handles a missing file", {
  skip_if_not_installed("pdftools")
  pdf <- make_a4_pdf()
  expect_equal(macrox:::.lm_pleias_boxes(tempfile(), pdf, 1L), list())
  f <- tempfile(); writeLines(c("0\t0\t1000\t1000", "bad line"), f)
  boxes <- macrox:::.lm_pleias_boxes(f, pdf, 1L)
  expect_length(boxes, 2L)
  expect_null(boxes[[2]])
})

test_that("a background pleias job returns the same tables and cleans up", {
  skip_on_os("windows")
  skip_if_not_installed("pdftools")
  fake <- make_fake_pleias(); pdf <- make_a4_pdf()
  withr::local_options(macrox.pleias_python = fake$python, macrox.pleias_model_dir = fake$dir)
  img <- tempfile(fileext = ".png"); writeLines("x", img)
  testthat::local_mocked_bindings(.lm_render_page = function(path, page, dpi = 200L) img, .package = "macrox")
  job <- macrox:::.lm_start_job(pdf, 1L, backend = "pleias")
  expect_equal(job$backend, "pleias")
  wait_for_job(job)
  res <- macrox:::.lm_job_result(job, bbox = TRUE)
  expect_equal(dim(res[[1]]), c(1L, 2L))
  expect_false(file.exists(job$rc)); expect_false(file.exists(img))
})

test_that("a failing pleias job names Pleias-OCR in the error", {
  skip_on_os("windows")
  skip_if_not_installed("pdftools")
  fake <- make_fake_pleias("exit 4"); pdf <- make_a4_pdf()
  withr::local_options(macrox.pleias_python = fake$python, macrox.pleias_model_dir = fake$dir)
  testthat::local_mocked_bindings(.lm_render_page = function(path, page, dpi = 200L) tempfile(), .package = "macrox")
  job <- macrox:::.lm_start_job(pdf, 1L, backend = "pleias")
  wait_for_job(job)
  expect_error(macrox:::.lm_job_result(job), "Pleias-OCR failed")
})

test_that("the backend is recorded in the step and used on replay and in detect", {
  seen <- character(0)
  testthat::local_mocked_bindings(
    .lm_page_tables = function(path, page, ocr = "auto", bbox = FALSE, backend = NULL) {
      seen <<- c(seen, backend %||% "NULL"); list(data.frame(a = "1"))
    }, .package = "macrox")
  sess <- make_sess()
  suppressMessages(select_table_local_model(sess, "t", 2, backend = "pleias"))
  expect_equal(sess$steps[[length(sess$steps)]]$backend, "pleias")
  suppressMessages(macrox:::.dispatch_step(sess, list(step = "select_table_local_model", label = "u",
                                                     page = 2L, backend = "pleias")))
  testthat::local_mocked_bindings(pdf_info = function(...) list(pages = 2L), .package = "pdftools")
  detect_tables_quietly("x.pdf", pages = 1L, method = "local_model", backend = "pleias")
  expect_equal(seen, c("pleias", "pleias", "pleias"))
})

# ---- checking Pleias numbers against the text layer --------------------------

words_df <- function(txt) {
  n <- length(txt)
  data.frame(x = rep(1, n), y = seq_len(n), width = rep(10, n), height = rep(10, n),
             text = as.character(txt), stringsAsFactors = FALSE)
}

test_that(".lm_check_numbers() removes an OCR-added minus sign the PDF text does not have", {
  testthat::local_mocked_bindings(
    .lm_words = function(path) list(words_df(c("Mayo", "3.2%", "75,887", "-5"))), .package = "macrox")
  df  <- data.frame(county = c("Mayo", "Cork"), share = c("-3.2%", "-5"), n = c("75,887", "9,999"),
                    stringsAsFactors = FALSE)
  out <- macrox:::.lm_check_numbers(df, "x.pdf", 1L)
  expect_equal(out$share, c("3.2%", "-5"))        # -5 really is in the PDF, so it stays
  expect_equal(out$n, c("75,887", "9,999"))
  chk <- attr(out, "mx_checks")
  expect_equal(chk$fixed, 1L)
  expect_equal(chk$unmatched, 1L)                  # 9,999 is not in the text
})

test_that(".lm_check_numbers() leaves tables alone when there is no text layer", {
  testthat::local_mocked_bindings(.lm_words = function(path) list(words_df(character(0))), .package = "macrox")
  df <- data.frame(a = c("-3.2%", "5"), stringsAsFactors = FALSE)
  out <- macrox:::.lm_check_numbers(df, "x.pdf", 1L)
  expect_equal(out$a, c("-3.2%", "5"))
  expect_null(attr(out, "mx_checks"))
  testthat::local_mocked_bindings(.lm_words = function(path) NULL, .package = "macrox")
  expect_equal(macrox:::.lm_check_numbers(df, "x.pdf", 1L)$a, c("-3.2%", "5"))
})

test_that("the report says what was corrected and what could not be matched", {
  df <- data.frame(a = "1"); attr(df, "mx_checks") <- list(fixed = 2L, unmatched = 3L)
  msg <- paste(testthat::capture_messages(macrox:::.lm_report_checks(df)), collapse = " ")
  expect_match(msg, "Corrected 2 cells")
  expect_match(msg, "3 numbers")
  expect_no_message(macrox:::.lm_report_checks(data.frame(a = "1")))
})

test_that("pleias tables are checked, and select_table_local_model() drops the check attribute", {
  skip_on_os("windows"); skip_if_not_installed("pdftools")
  fake <- make_fake_pleias(); pdf <- make_a4_pdf()
  # make the fake model return a minus-signed number that the (mocked) text layer lacks
  writeLines(c("#!/bin/sh",
    'while [ $# -gt 0 ]; do if [ "$1" = "--out" ]; then out="$2"; fi; shift; done',
    'printf "<table><tr><th>A</th><th>B</th></tr><tr><td>x</td><td>-3.2%%</td></tr></table>" > "$out"'), fake$python)
  withr::local_options(macrox.pleias_python = fake$python, macrox.pleias_model_dir = fake$dir)
  testthat::local_mocked_bindings(
    .lm_render_page = function(path, page, dpi = 200L) tempfile(fileext = ".png"),
    .lm_words = function(path) list(words_df(c("x", "3.2%"))), .package = "macrox")
  sess <- make_sess()
  suppressMessages(select_table_local_model(sess, "t", 1, backend = "pleias"))
  expect_equal(sess$tables$t$B, "3.2%")
  expect_null(attr(sess$tables$t, "mx_checks"))
})
