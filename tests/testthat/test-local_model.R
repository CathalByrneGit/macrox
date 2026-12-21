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

test_that("legacy steps migrate to the only local backend", {
  local_mocked_bindings(.lm_page_tables = function(path, page, ocr, backend) {
    expect_identical(backend, "ocrformulas")
    list(data.frame(x = "123"))
  }, .package = "macrox")
  for (old in c("liteparse", "pleias")) {
    sess <- make_sess()
    step <- list(step = "select_table_local_model", label = "legacy", page = 1L, backend = old)
    expect_warning(macrox:::.dispatch_step(sess, step), "retired")
    expect_equal(sess$tables$legacy$x, "123")
  }
  expect_error(setup_local_model("other"), "Unknown local backend")
})

test_that("spanning headers and wrapped cells produce a rectangular table", {
  lines <- data.frame(text = c("Item","Sales","Units","Value","Steel","bracket","1","2"),
    row = c(1,1,2,2,3,3,3,3), column = c(1,2,2,3,1,1,2,3),
    row_span = c(2,rep(1,7)), column_span = c(1,2,rep(1,6)),
    header = rep(c(TRUE,FALSE), each=4))
  t <- macrox:::.lm_grid(lines)
  expect_named(t, c("Item","Sales.Units","Sales.Value"))
  expect_identical(t$Item, "Steel bracket")
})

test_that("scan fallback rescales model boxes and honours OCR off", {
  skip_if_not_installed("pdftools")
  calls <- character()
  local_mocked_bindings(pdf_pagesize = function(path) data.frame(width=100,height=200),
                        .package="pdftools")
  local_mocked_bindings(.lm_ready = function() TRUE,
    .lm_words = function(path) list(data.frame()),
    .lm_read = function(input, model, ...) {
      calls <<- c(calls,model)
      tab <- data.frame(text=c("Header","9"),x0=10,x1=90,y0=c(60,90),y1=c(90,120),
                        row=1:2,column=1,row_span=1,column_span=1,header=c(TRUE,FALSE))
      list(pages=list(list(lines=tab,width=200,height=600,tables=list(tab))))
    },.package="macrox")
  expect_length(macrox:::.lm_page_tables("scan",1,ocr="off"),0)
  expect_length(calls,0)
  t <- macrox:::.lm_page_tables("scan",1,bbox=TRUE)[[1]]
  expect_identical(calls,c("ppocr-v5-english","pleias-tables"))
  expect_identical(t$Header,"9")
  expect_equal(attr(t,"mx_bbox"),c(top=20,left=5,bottom=40,right=45))
})

test_that("AIM table survives an offline YAML round trip", {
  skip_if_not_installed("ocrformulas","0.1.3")
  skip_if_not_installed("pdftools")
  skip_if_not(tryCatch(macrox:::.lm_ready(), error=function(e) FALSE))
  pdf <- test_path("..","..","AIM_Stats_Report_060525.pdf")
  skip_if_not(file.exists(pdf))
  sess <- mx_session(pdf)
  select_table_local_model(sess,"cattle",9,ocr="off")
  df <- sess$tables$cattle
  expect_equal(dim(df),c(27L,9L))
  expect_equal(df[[4]][1],"21,997")
  dir <- tempfile()
  dir.create(dir)
  save_macro(sess,"aim",path=dir)
  expect_identical(load_macro("aim",path=dir)[[1]]$backend,"ocrformulas")
  expect_identical(mx_replay(pdf,"aim",macro_path=dir)$cattle,df)
})
