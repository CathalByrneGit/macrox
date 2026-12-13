test_that("rename_columns() renames correctly", {
  df   <- data.frame(Month = 1:3, Total = 4:6, stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  rename_columns(sess, "tbl", c(Month = "month", Total = "total"))
  expect_equal(names(sess$tables$tbl), c("month", "total"))
})

test_that("rename_columns() warns on missing column", {
  df   <- data.frame(A = 1:3, stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  expect_warning(
    rename_columns(sess, "tbl", c(ZZZ = "zzz")),
    "not found"
  )
  # Original column untouched
  expect_equal(names(sess$tables$tbl), "A")
})

test_that(".cast_col() strips commas before numeric conversion", {
  result <- macrox:::.cast_col(c("1,234", "5,678"), "integer")
  expect_equal(result, c(1234L, 5678L))
})

test_that(".cast_col() handles date format strings", {
  result <- macrox:::.cast_col("31/12/2024", "date:%d/%m/%Y")
  expect_s3_class(result, "Date")
  expect_equal(format(result, "%Y-%m-%d"), "2024-12-31")
})

test_that(".cast_col() handles numeric type", {
  result <- macrox:::.cast_col(c("1.5", "2.7"), "numeric")
  expect_equal(result, c(1.5, 2.7))
})

test_that("filter_rows() removes correct rows", {
  df   <- data.frame(
    month = c("Jan", "Feb", "Total"),
    n     = c(10L, 20L, 30L),
    stringsAsFactors = FALSE
  )
  sess <- make_sess(df = df)
  filter_rows(sess, "tbl", "month == 'Total'")
  expect_equal(nrow(sess$tables$tbl), 2L)
  expect_false("Total" %in% sess$tables$tbl$month)
})

test_that("preview_all() runs without error on session with tables", {
  df   <- data.frame(x = 1:3, y = c(1.1, 2.2, 3.3), stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  expect_no_error(preview_all(sess))
})

test_that("cast_types() records step", {
  df   <- data.frame(val = c("1,000", "2,000"), stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  cast_types(sess, "tbl", c(val = "integer"))
  expect_length(sess$steps, 1L)
  expect_equal(sess$steps[[1]]$step, "cast_types")
})

# ── Column casing — all engines preserve original case ──────────────────────

test_that("rename_columns() finds original-case column names from bbox extraction", {
  # bbox now preserves case (make.names, no tolower)
  df   <- data.frame(Month = 1:3, Male.Count = 4:6, stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  rename_columns(sess, "tbl", c(Month = "month", Male.Count = "male_count"))
  expect_equal(names(sess$tables$tbl), c("month", "male_count"))
})

test_that(".flatten_headers() preserves case", {
  df <- data.frame(
    V1 = c("Calves Born", "Male",  "10", "20"),
    V2 = c("Calves Born", "Female","15", "25"),
    stringsAsFactors = FALSE
  )
  result <- macrox:::.flatten_headers(df, header_rows = 2)
  # Should NOT be lowercased
  expect_true(any(grepl("Calves", names(result))))
})

# ── .build_filter_expr() — GUI filter expression builder ─────────────────── #

test_that(".build_filter_expr() builds == expression with string value", {
  expr <- macrox:::.build_filter_expr("month", "==", "Total")
  expect_equal(expr, "`month` == 'Total'")
})

test_that(".build_filter_expr() builds == expression with numeric value", {
  expr <- macrox:::.build_filter_expr("total", "==", "0")
  expect_equal(expr, "`total` == 0")
})

test_that(".build_filter_expr() builds != expression", {
  expr <- macrox:::.build_filter_expr("status", "!=", "Active")
  expect_equal(expr, "`status` != 'Active'")
})

test_that(".build_filter_expr() builds grepl expression", {
  expr <- macrox:::.build_filter_expr("month", "grepl", "Total")
  expect_match(expr, "grepl\\('Total'")
  expect_match(expr, "ignore.case = TRUE")
})

test_that(".build_filter_expr() builds !grepl expression", {
  expr <- macrox:::.build_filter_expr("month", "!grepl", "Total")
  expect_match(expr, "^!grepl")
})

test_that(".build_filter_expr() builds is.na expression (no value needed)", {
  expr <- macrox:::.build_filter_expr("value", "is.na", "")
  expect_equal(expr, "is.na(`value`)")
})

test_that(".build_filter_expr() builds !is.na expression", {
  expr <- macrox:::.build_filter_expr("value", "!is.na", "")
  expect_equal(expr, "!is.na(`value`)")
})

test_that(".build_filter_expr() handles column names with spaces via backticks", {
  expr <- macrox:::.build_filter_expr("Breed of Dam", "==", "Friesian")
  expect_match(expr, "`Breed of Dam`")
})

test_that(".build_filter_expr() result evaluates correctly on a data frame", {
  df   <- data.frame(month = c("Jan", "Feb", "Total"), n = 1:3,
                     stringsAsFactors = FALSE)
  expr <- macrox:::.build_filter_expr("month", "==", "Total")
  mask <- eval(parse(text = expr), envir = df)
  expect_equal(sum(mask), 1L)
  expect_equal(which(mask), 3L)
})

# ── add_column() ─────────────────────────────────────────────────────────── #

test_that("add_column() adds a scalar column to the table", {
  sess <- make_sess()
  add_column(sess, "tbl", "year", "2024L")
  expect_true("year" %in% names(sess$tables$tbl))
  expect_true(all(sess$tables$tbl$year == 2024L))
})

test_that("add_column() evaluates vector expression against the data frame", {
  df   <- data.frame(a = 1:3, b = 4:6, stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  add_column(sess, "tbl", "sum_ab", "a + b")
  expect_equal(sess$tables$tbl$sum_ab, c(5L, 7L, 9L))
})

test_that("add_column() records the step", {
  sess <- make_sess()
  add_column(sess, "tbl", "flag", "TRUE")
  expect_equal(length(sess$steps), 1L)
  expect_equal(sess$steps[[1]]$step, "add_column")
  expect_equal(sess$steps[[1]]$name, "flag")
})

test_that("add_column() errors on bad expression", {
  sess <- make_sess()
  expect_error(add_column(sess, "tbl", "bad", "nonexistent_col + 1"),
               regexp = NULL)
})

# ── stack_tables() ────────────────────────────────────────────────────────── #

test_that("stack_tables() row-binds tables with matching schemas", {
  df1  <- data.frame(a = 1:2, b = 3:4, stringsAsFactors = FALSE)
  df2  <- data.frame(a = 5:6, b = 7:8, stringsAsFactors = FALSE)
  sess <- new.env(parent = emptyenv())
  sess$path   <- "dummy.pdf"
  sess$tables <- list(t1 = df1, t2 = df2)
  sess$steps  <- list()
  class(sess) <- "macrox_session"

  stack_tables(sess, "combined", c("t1", "t2"))
  combined <- sess$tables[["combined"]]
  expect_equal(nrow(combined), 4L)
  expect_equal(names(combined), c("a", "b"))
  expect_equal(combined$a, c(1L, 2L, 5L, 6L))
})

test_that("stack_tables() pads missing columns with NA", {
  df1  <- data.frame(a = 1:2, b = 3:4, stringsAsFactors = FALSE)
  df2  <- data.frame(a = 5:6, c = 9:10, stringsAsFactors = FALSE)
  sess <- new.env(parent = emptyenv())
  sess$path   <- "dummy.pdf"
  sess$tables <- list(t1 = df1, t2 = df2)
  sess$steps  <- list()
  class(sess) <- "macrox_session"

  stack_tables(sess, "combined", c("t1", "t2"))
  combined <- sess$tables[["combined"]]
  expect_equal(nrow(combined), 4L)
  expect_true(all(c("a", "b", "c") %in% names(combined)))
  expect_true(any(is.na(combined$c[1:2])))   # t1 has no c col
})

test_that("stack_tables() explains a column type clash", {
  sess <- make_sess(data.frame(a = 1:2), "t1")
  sess$tables$t2 <- data.frame(a = c("x", "y"), stringsAsFactors = FALSE)
  expect_error(stack_tables(sess, "out", c("t1", "t2")), "cast_types")
})

test_that("stack_tables() records the step", {
  df   <- data.frame(x = 1, stringsAsFactors = FALSE)
  sess <- new.env(parent = emptyenv())
  sess$path   <- "dummy.pdf"
  sess$tables <- list(t1 = df, t2 = df)
  sess$steps  <- list()
  class(sess) <- "macrox_session"

  stack_tables(sess, "out", c("t1", "t2"))
  expect_equal(sess$steps[[1]]$step, "stack_tables")
  expect_equal(unlist(sess$steps[[1]]$tables), c("t1", "t2"))
})

# ── merge_tables() ────────────────────────────────────────────────────────── #

test_that("merge_tables() performs an inner join on by column", {
  left  <- data.frame(id = 1:3, val = c("a","b","c"), stringsAsFactors = FALSE)
  right <- data.frame(id = 2:4, score = c(10,20,30),  stringsAsFactors = FALSE)
  sess  <- new.env(parent = emptyenv())
  sess$path   <- "dummy.pdf"
  sess$tables <- list(left = left, right = right)
  sess$steps  <- list()
  class(sess) <- "macrox_session"

  merge_tables(sess, "merged", left = "left", right = "right", by = "id")
  merged <- sess$tables[["merged"]]
  expect_equal(nrow(merged), 2L)   # inner join on ids 2 and 3
  expect_true(all(c("id","val","score") %in% names(merged)))
})

test_that("merge_tables() supports left, right and full joins and keeps left order", {
  left  <- data.frame(id = c(3, 1, 2, 4), v = letters[1:4], stringsAsFactors = FALSE)
  right <- data.frame(id = c(1, 2, 5), w = c("x", "y", "z"), stringsAsFactors = FALSE)
  sess  <- make_sess(left, "l")
  sess$tables$r <- right
  suppressMessages(merge_tables(sess, "lj", "l", "r", by = "id", type = "left"))
  expect_equal(sess$tables$lj$id, c(3, 1, 2, 4))          # left order, not sorted
  expect_equal(sess$tables$lj$w, c(NA, "x", "y", NA))
  suppressMessages(merge_tables(sess, "rj", "l", "r", by = "id", type = "right"))
  expect_setequal(sess$tables$rj$id, c(1, 2, 5))
  suppressMessages(merge_tables(sess, "fj", "l", "r", by = "id", type = "full"))
  expect_setequal(sess$tables$fj$id, c(1, 2, 3, 4, 5))
  expect_error(merge_tables(sess, "x", "l", "r", by = "id", type = "outer"), "arg")
})

test_that("merge_tables() joins on differently named columns", {
  sess <- make_sess(data.frame(id = 1:2, v = c("a", "b")), "l")
  sess$tables$r <- data.frame(key = 2:3, w = c("y", "z"))
  suppressMessages(merge_tables(sess, "m", "l", "r", by = c(id = "key")))
  expect_equal(sess$tables$m$v, "b")
})

test_that("merge_tables() records step with by and type arguments", {
  df   <- data.frame(x = 1:2, stringsAsFactors = FALSE)
  sess <- new.env(parent = emptyenv())
  sess$path   <- "dummy.pdf"
  sess$tables <- list(a = df, b = df)
  sess$steps  <- list()
  class(sess) <- "macrox_session"

  merge_tables(sess, "out", left = "a", right = "b", by = "x", type = "left")
  s <- sess$steps[[1]]
  expect_equal(s$step, "merge_tables")
  expect_equal(unlist(s$by), "x")
  expect_equal(s$type, "left")
})

# ── fill_down() ───────────────────────────────────────────────────────────── #

test_that("fill_down() propagates values into blank cells below", {
  df   <- data.frame(
    group = c("A", "", "", "B", ""),
    value = 1:5,
    stringsAsFactors = FALSE
  )
  sess <- make_sess(df = df)
  fill_down(sess, "tbl", cols = "group")
  expect_equal(sess$tables$tbl$group, c("A", "A", "A", "B", "B"))
})

test_that("fill_down() handles NA cells the same as blank strings", {
  df   <- data.frame(
    region = c("North", NA, NA, "South", NA),
    stringsAsFactors = FALSE
  )
  sess <- make_sess(df = df)
  fill_down(sess, "tbl", cols = "region")
  expect_equal(sess$tables$tbl$region, c("North", "North", "North", "South", "South"))
})

test_that("fill_down() with cols = NULL fills all columns", {
  df   <- data.frame(a = c("x", "", ""), b = c("1", "", ""), stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  fill_down(sess, "tbl")
  expect_equal(sess$tables$tbl$a, c("x", "x", "x"))
  expect_equal(sess$tables$tbl$b, c("1", "1", "1"))
})

test_that("fill_down() leading NA stays NA (nothing to propagate from)", {
  df   <- data.frame(x = c(NA_character_, "val"), stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  fill_down(sess, "tbl", cols = "x")
  expect_true(is.na(sess$tables$tbl$x[[1]]))
  expect_equal(sess$tables$tbl$x[[2]], "val")
})

test_that("fill_down() warns on missing column names", {
  sess <- make_sess()
  expect_warning(fill_down(sess, "tbl", cols = c("month", "NOPE")), "not found")
})

test_that("fill_down() records the step", {
  sess <- make_sess()
  fill_down(sess, "tbl", cols = "month")
  expect_equal(sess$steps[[1]]$step, "fill_down")
  expect_equal(unlist(sess$steps[[1]]$cols), "month")
})

# ── clean_numbers() ───────────────────────────────────────────────────────── #

test_that("clean_numbers() strips commas and converts to numeric", {
  df   <- data.frame(val = c("1,234", "5,678"), stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  clean_numbers(sess, "tbl", cols = "val")
  expect_type(sess$tables$tbl$val, "double")
  expect_equal(sess$tables$tbl$val, c(1234, 5678))
})

test_that("clean_numbers() strips currency symbols", {
  df   <- data.frame(price = c("£100", "$200", "€300"), stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  clean_numbers(sess, "tbl", cols = "price")
  expect_equal(sess$tables$tbl$price, c(100, 200, 300))
})

test_that("clean_numbers() converts parenthetical negatives", {
  df   <- data.frame(v = c("(50)", "100"), stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  clean_numbers(sess, "tbl", cols = "v")
  expect_equal(sess$tables$tbl$v, c(-50, 100))
})

test_that("clean_numbers() maps sentinel strings to NA", {
  df   <- data.frame(v = c("-", "n/a", "100", "—"), stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  clean_numbers(sess, "tbl", cols = "v")
  expect_equal(sum(is.na(sess$tables$tbl$v)), 3L)
  expect_equal(sess$tables$tbl$v[3], 100)
})

test_that("clean_numbers() leaves string when not fully numeric", {
  df   <- data.frame(v = c("12", "N/A*", "5"), stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  clean_numbers(sess, "tbl", cols = "v", convert = TRUE)
  expect_type(sess$tables$tbl$v, "character")
})

test_that("clean_numbers() skips already-numeric columns when cols = NULL", {
  df   <- data.frame(num = 1:3, txt = c("£1", "£2", "£3"), stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  clean_numbers(sess, "tbl")
  expect_type(sess$tables$tbl$num, "integer")
  expect_type(sess$tables$tbl$txt, "double")
})

test_that("clean_numbers() records the step", {
  df   <- data.frame(x = c("1,000"), stringsAsFactors = FALSE)
  sess <- make_sess(df = df)
  clean_numbers(sess, "tbl", cols = "x")
  expect_equal(sess$steps[[1]]$step, "clean_numbers")
  expect_equal(unlist(sess$steps[[1]]$cols), "x")
})

# ── suggest_schema() ──────────────────────────────────────────────────────── #

test_that(".guess_col_type() detects integer", {
  expect_equal(macrox:::.guess_col_type(c("1", "2", "3")), "integer")
})

test_that(".guess_col_type() detects numeric (decimal)", {
  expect_equal(macrox:::.guess_col_type(c("1.5", "2.7")), "numeric")
})

test_that(".guess_col_type() detects integer after stripping thousands commas", {
  expect_equal(macrox:::.guess_col_type(c("1,234", "5,678")), "integer")
})

test_that(".guess_col_type() detects date %d/%m/%Y", {
  expect_equal(macrox:::.guess_col_type(c("01/01/2024", "31/12/2024")),
               "date:%d/%m/%Y")
})

test_that(".guess_col_type() returns character for mixed text", {
  expect_equal(macrox:::.guess_col_type(c("Jan", "Feb", "Mar")), "character")
})

test_that(".guess_col_type() returns character for empty input", {
  expect_equal(macrox:::.guess_col_type(character(0)), "character")
})

test_that("suggest_schema() returns named character vector", {
  df   <- data.frame(
    month = month.abb[1:3],
    count = c("10", "20", "30"),
    stringsAsFactors = FALSE
  )
  sess   <- make_sess(df = df)
  schema <- suggest_schema(sess, "tbl")
  expect_type(schema, "character")
  expect_named(schema)
  expect_equal(schema[["month"]], "character")
  expect_equal(schema[["count"]], "integer")
})

# ── filter_rows(): NA in the condition ────────────────────────────────────── #

test_that("filter_rows() keeps rows whose condition is NA, with their values intact", {
  df   <- data.frame(x = c(1, NA, 3), y = c("a", "b", "c"), stringsAsFactors = FALSE)
  sess <- make_sess(df, "t")
  suppressMessages(filter_rows(sess, "t", "x > 1"))
  out <- sess$tables$t
  expect_equal(out$y, c("a", "b"))        # row 3 removed; the NA row is not blanked
  expect_equal(out$x, c(1, NA))
})

test_that("filter_rows() reports unparseable and failing expressions", {
  sess <- make_sess(data.frame(x = 1), "t")
  expect_error(filter_rows(sess, "t", "x >"), "parse")
  expect_error(filter_rows(sess, "t", "nope > 1"), "failed")
})

test_that("add_column() explains a length mismatch", {
  sess <- make_sess(data.frame(x = 1:4), "t")
  expect_error(add_column(sess, "t", "w", "1:3"), "size 4 or 1")
})

test_that("fill_down() treats whitespace-only text as blank", {
  sess <- make_sess(data.frame(g = c("A", "", "  ", "B", NA), stringsAsFactors = FALSE), "t")
  suppressMessages(fill_down(sess, "t", "g"))
  expect_equal(sess$tables$t$g, c("A", "A", "A", "B", "B"))
})
