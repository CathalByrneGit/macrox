# --------------------------------------------------------------------------- #
#  rename_columns()                                                             #
# --------------------------------------------------------------------------- #

#' Rename columns in an extracted table
#'
#' @param sess A `macrox_session` object.
#' @param table Character label of the target table.
#' @param mapping Named character vector: `c(OldName = "new_name", ...)`.
#' @return `sess` invisibly (step is recorded).
#' @export
rename_columns <- function(sess, table, mapping) {
  df      <- get_table(sess, table)
  present <- names(mapping) %in% names(df)

  if (!all(present)) {
    missing_cols <- names(mapping)[!present]
    cli::cli_warn(c(
      "!" = "Some columns not found in {.val {table}} and were skipped.",
      "i" = "Missing: {.val {missing_cols}}"
    ))
    mapping <- mapping[present]
  }

  if (length(mapping) > 0L) {
    # dplyr::rename() reads new = old; macrox mappings are old = new
    df <- dplyr::rename(df, dplyr::any_of(stats::setNames(names(mapping), unname(mapping))))
    set_table(sess, table, df)
  }

  record_step(sess, list(
    step    = "rename_columns",
    table   = table,
    mapping = as.list(mapping)
  ))

  cli::cli_inform(c("v" = "Renamed {length(mapping)} column{?s} in {.val {table}}"))
  invisible(sess)
}


# --------------------------------------------------------------------------- #
#  cast_types()                                                                 #
# --------------------------------------------------------------------------- #

#' Cast column types in an extracted table
#'
#' @param sess A `macrox_session` object.
#' @param table Character label of the target table.
#' @param types Named character vector: `c(col = "integer")`. Supported types:
#'   `"numeric"`, `"integer"`, `"character"`, `"date:<fmt>"` e.g.
#'   `"date:%d/%m/%Y"`.
#' @return `sess` invisibly (step is recorded).
#' @export
cast_types <- function(sess, table, types) {
  df <- get_table(sess, table)

  for (col in names(types)) {
    if (!(col %in% names(df))) {
      cli::cli_warn("Column {.val {col}} not found in {.val {table}}, skipped.")
      next
    }
    result <- tryCatch(
      .cast_col(df[[col]], types[[col]]),
      error = function(e) {
        cli::cli_warn("Failed to cast {.val {col}} as {.val {types[[col]]}}: {conditionMessage(e)}")
        df[[col]]
      }
    )
    df[[col]] <- result
  }

  set_table(sess, table, df)

  record_step(sess, list(
    step  = "cast_types",
    table = table,
    types = as.list(types)
  ))

  cli::cli_inform(c("v" = "Cast {length(types)} column type{?s} in {.val {table}}"))
  invisible(sess)
}

.cast_col <- function(x, type_spec) {
  clean <- function(v) gsub("[,\\s ]", "", as.character(v))

  if (grepl("^date:", type_spec)) {
    fmt <- sub("^date:", "", type_spec)
    return(as.Date(as.character(x), format = fmt))
  }

  switch(type_spec,
    numeric   = suppressWarnings(as.numeric(clean(x))),
    integer   = suppressWarnings(as.integer(clean(x))),
    character = as.character(x),
    cli::cli_abort("Unknown type spec: {.val {type_spec}}")
  )
}


# --------------------------------------------------------------------------- #
#  filter_rows()                                                                #
# --------------------------------------------------------------------------- #

#' Remove rows matching an expression
#'
#' @param sess A `macrox_session` object.
#' @param table Character label of the target table.
#' @param exclude_where Character string expression evaluated against the data
#'   frame columns. Rows where the expression is `TRUE` are removed.
#' @return `sess` invisibly (step is recorded).
#' @export
filter_rows <- function(sess, table, exclude_where) {
  df   <- get_table(sess, table)
  cond <- .user_expr(exclude_where)
  n0   <- nrow(df)

  # `coalesce(cond, FALSE)`: a row whose condition is NA is kept, not dropped
  df <- tryCatch(
    dplyr::filter(df, !dplyr::coalesce(!!cond, FALSE)),
    error = function(e) {
      msg <- .msg_of(e)
      cli::cli_abort("Expression {.code {exclude_where}} failed: {msg}")
    }
  )
  rownames(df) <- NULL
  set_table(sess, table, df)

  record_step(sess, list(
    step          = "filter_rows",
    table         = table,
    exclude_where = exclude_where
  ))

  n_removed <- n0 - nrow(df)
  cli::cli_inform(c("v" = "Removed {n_removed} row{?s} from {.val {table}}"))
  invisible(sess)
}

# dplyr wraps the useful part of an error in its `parent`.
.msg_of <- function(e) conditionMessage(if (!is.null(e$parent)) e$parent else e)

# Parse an expression string from a macro into a quosure that sees the table's
# columns (data masking) and, like the old eval(), the global environment.
.user_expr <- function(code) {
  expr <- tryCatch(
    rlang::parse_expr(code),
    error = function(e) cli::cli_abort(
      "Could not parse {.code {code}}: {conditionMessage(e)}"
    )
  )
  rlang::new_quosure(expr, rlang::global_env())
}


# --------------------------------------------------------------------------- #
#  preview() / preview_all()                                                    #
# --------------------------------------------------------------------------- #

#' Preview one extracted table
#'
#' @param sess A `macrox_session` object.
#' @param table Character label of the table to preview.
#' @param n Number of rows to show (default 6).
#' @return `sess` invisibly. # not recorded
#' @export
preview <- function(sess, table, n = 6) {
  df <- get_table(sess, table)
  cli::cli_h3("Table: {table}  [{nrow(df)} x {ncol(df)}]")
  cat("Cols:", paste(names(df), collapse = ", "), "\n")
  print(utils::head(df, n))
  invisible(sess)
}


#' Preview all extracted tables with numeric totals
#'
#' @param sess A `macrox_session` object.
#' @param n Number of rows to show per table (default 6).
#' @return `sess` invisibly. # not recorded
#' @export
preview_all <- function(sess, n = 6) {
  n_tables <- length(sess$tables)
  n_steps  <- length(sess$steps)
  n_flags  <- sum(vapply(sess$steps, function(s) isTRUE(s$.flagged), logical(1)))

  cli::cli_inform("Session summary: {n_tables} table{?s}, {n_steps} step{?s}, {n_flags} flag{?s}")

  if (n_tables == 0) {
    cli::cli_inform("No tables extracted yet.")
    return(invisible(sess))
  }

  for (lbl in names(sess$tables)) {
    df      <- sess$tables[[lbl]]
    flagged <- any(vapply(sess$steps, function(s) {
      isTRUE(s$.flagged) && (s$label %||% s$table %||% "") == lbl
    }, logical(1)))

    flag_str <- if (flagged) " \u26a0 FLAGGED" else ""
    cli::cli_rule(left = paste0("Table: ", lbl, "  [", nrow(df), " x ", ncol(df), "]", flag_str))
    cli::cli_inform("Cols: {.val {names(df)}}")

    num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
    if (length(num_cols) > 0) {
      totals <- vapply(num_cols, function(col) {
        s <- sum(df[[col]], na.rm = TRUE)
        formatC(s, format = "f", digits = 0, big.mark = ",")
      }, character(1))
      tot_str <- paste(paste0(num_cols, ": ", totals), collapse = "  |  ")
      cli::cli_inform("Totals: {tot_str}")
    }

    print(utils::head(df, n))
    cat("\n")
  }

  if (n_flags == 0) {
    cli::cli_inform(c("v" = "All tables look clean. Ready to {.fn save_macro}."))
  } else {
    cli::cli_warn(c(
      "!" = "Review {n_flags} flagged step{?s} before saving.",
      "i" = "Run {.fn show_steps} to inspect."
    ))
  }

  invisible(sess)
}


# --------------------------------------------------------------------------- #
#  add_column()                                                                #
# --------------------------------------------------------------------------- #

#' Add a derived column to an extracted table
#'
#' @param sess A `macrox_session` object.
#' @param table Character label of the target table.
#' @param name Name of the new column.
#' @param expr R expression (as a string) evaluated against the data frame,
#'   e.g. `"male_count + female_count"` or `"2024L"`.
#' @return `sess` invisibly (step is recorded).
#' @export
add_column <- function(sess, table, name, expr) {
  df <- get_table(sess, table)
  q  <- .user_expr(expr)
  df <- tryCatch(
    dplyr::mutate(df, !!!stats::setNames(list(q), name)),
    error = function(e) {
      msg <- .msg_of(e)
      cli::cli_abort("Expression {.code {expr}} failed: {msg}")
    }
  )
  set_table(sess, table, df)
  record_step(sess, list(step = "add_column", table = table,
                          name = name, expr = expr))
  cli::cli_inform(c("v" = "Added column {.val {name}} to {.val {table}}"))
  invisible(sess)
}


# --------------------------------------------------------------------------- #
#  stack_tables()                                                              #
# --------------------------------------------------------------------------- #

#' Row-bind multiple extracted tables into one
#'
#' Useful after batch replay to combine monthly or regional tables. Wraps
#' [dplyr::bind_rows()]: columns are matched by name and any a table lacks are
#' filled with `NA`. Columns with the same name must have compatible types, so
#' use [cast_types()] first if one table read a column as text.
#'
#' @param sess A `macrox_session` object.
#' @param label Label for the combined output table.
#' @param tables Character vector of existing table labels to stack.
#' @return `sess` invisibly (step is recorded).
#' @export
stack_tables <- function(sess, label, tables) {
  dfs <- lapply(tables, function(l) get_table(sess, l))

  combined <- tryCatch(
    dplyr::bind_rows(dfs),
    error = function(e) {
      msg <- .msg_of(e)
      cli::cli_abort(c(
        "Could not stack the tables: {msg}",
        "i" = "Use {.fn cast_types} to give the clashing column the same type in every table."
      ))
    }
  )
  combined <- as.data.frame(combined)
  rownames(combined) <- NULL
  set_table(sess, label, combined)
  record_step(sess, list(step = "stack_tables", label = label, tables = tables))
  cli::cli_inform(c(
    "v" = "Stacked {length(tables)} table{?s} into {.val {label}}: {nrow(combined)} rows"
  ))
  invisible(sess)
}


# --------------------------------------------------------------------------- #
#  merge_tables()                                                              #
# --------------------------------------------------------------------------- #

#' Join two extracted tables
#'
#' Wraps the `dplyr` joins and records the step so it replays automatically.
#' Rows keep the order of `left`; columns present in both tables that are not
#' in `by` get `.x` and `.y` suffixes.
#'
#' @param sess A `macrox_session` object.
#' @param label Label for the merged output table.
#' @param left Label of the left table.
#' @param right Label of the right table.
#' @param by Character vector of column names to join on. Use a named vector,
#'   `c(left_col = "right_col")`, when the names differ.
#' @param type `"inner"` (default), `"left"`, `"right"` or `"full"`.
#' @return `sess` invisibly (step is recorded).
#' @export
merge_tables <- function(sess, label, left, right, by,
                         type = c("inner", "left", "right", "full")) {
  type     <- match.arg(type)
  df_left  <- get_table(sess, left)
  df_right <- get_table(sess, right)
  join <- switch(type,
    inner = dplyr::inner_join, left = dplyr::left_join,
    right = dplyr::right_join, full = dplyr::full_join)
  combined <- as.data.frame(join(df_left, df_right, by = by))
  rownames(combined) <- NULL
  set_table(sess, label, combined)
  record_step(sess, list(step = "merge_tables", label = label,
                          left = left, right = right, by = by, type = type))
  cli::cli_inform(c(
    "v" = "Joined {.val {left}} + {.val {right}} ({type}) into {.val {label}}: {nrow(combined)} rows"
  ))
  invisible(sess)
}


# --------------------------------------------------------------------------- #
#  fill_down()                                                                 #
# --------------------------------------------------------------------------- #

#' Forward-fill blank or NA cells in specified columns
#'
#' Fills each blank or `NA` cell downward from the last non-blank value, using
#' [tidyr::fill()]. Whitespace-only text counts as blank.
#' Useful when merged header cells in government PDFs leave empty values in
#' rows below the merged cell boundary.
#'
#' @param sess A `macrox_session` object.
#' @param table Character label of the target table.
#' @param cols Character vector of column names to fill. `NULL` (default) fills
#'   all columns.
#' @return `sess` invisibly (step is recorded).
#' @export
fill_down <- function(sess, table, cols = NULL) {
  df          <- get_table(sess, table)
  target_cols <- if (is.null(cols)) names(df) else intersect(cols, names(df))

  if (!is.null(cols)) {
    missing_cols <- setdiff(cols, names(df))
    if (length(missing_cols) > 0) {
      cli::cli_warn(c(
        "!" = "Some columns not found in {.val {table}} and were skipped.",
        "i" = "Missing: {.val {missing_cols}}"
      ))
    }
  }

  # tidyr::fill() fills NA only, so turn blank text into NA first
  for (col in target_cols) {
    x <- df[[col]]
    if (is.character(x)) x[!is.na(x) & trimws(x) == ""] <- NA_character_
    df[[col]] <- x
  }
  df <- as.data.frame(tidyr::fill(df, dplyr::all_of(target_cols), .direction = "down"))

  set_table(sess, table, df)
  record_step(sess, list(step = "fill_down", table = table, cols = target_cols))
  cli::cli_inform(c("v" = "Forward-filled {length(target_cols)} column{?s} in {.val {table}}"))
  invisible(sess)
}


# --------------------------------------------------------------------------- #
#  clean_numbers()                                                             #
# --------------------------------------------------------------------------- #

#' Clean and parse numeric strings in table columns
#'
#' Strips thousands separators, currency symbols, and parenthetical negatives;
#' maps sentinel strings to `NA`; optionally coerces columns to numeric.
#'
#' @param sess A `macrox_session` object.
#' @param table Character label of the target table.
#' @param cols Character vector of column names to process. `NULL` (default)
#'   targets all non-numeric columns.
#' @param currency Character vector of currency symbols to strip.
#' @param na_strings Strings that should become `NA` (case-insensitive after
#'   whitespace trimming).
#' @param negative_parens If `TRUE` (default), converts `(123)` to `-123`.
#' @param convert If `TRUE` (default), coerces a column to `numeric` when all
#'   non-NA values parse successfully.
#' @return `sess` invisibly (step is recorded).
#' @export
clean_numbers <- function(sess, table, cols = NULL,
                           currency        = c("\u00a3", "$", "\u20ac", "\u00a5"),
                           na_strings      = c("-", "\u2014", "n/a", "na", ""),
                           negative_parens = TRUE,
                           convert         = TRUE) {
  df   <- get_table(sess, table)
  cols <- .clean_numbers_cols(df, cols, paste0("table ", dQuote(table, FALSE)))
  res  <- .clean_numbers_apply(df, cols, currency, na_strings,
                               negative_parens, convert)
  df          <- res$df
  n_converted <- res$n_converted

  set_table(sess, table, df)
  record_step(sess, list(
    step            = "clean_numbers",
    table           = table,
    cols            = cols,
    currency        = currency,
    na_strings      = na_strings,
    negative_parens = negative_parens,
    convert         = convert
  ))

  conv_note <- if (isTRUE(convert) && n_converted > 0) {
    paste0(", ", n_converted, " coerced to numeric")
  } else ""
  cli::cli_inform(c("v" = "Cleaned {length(cols)} column{?s} in {.val {table}}{conv_note}"))
  invisible(sess)
}

.clean_numbers_cols <- function(df, cols, where) {
  if (is.null(cols)) {
    return(names(df)[!vapply(df, is.numeric, logical(1))])
  }
  missing_cols <- setdiff(cols, names(df))
  if (length(missing_cols) > 0) {
    cli::cli_warn(c(
      "!" = "Some columns not found in {where} and were skipped.",
      "i" = "Missing: {.val {missing_cols}}"
    ))
    cols <- intersect(cols, names(df))
  }
  cols
}

.clean_numbers_apply <- function(df, cols, currency, na_strings,
                                 negative_parens, convert) {
  n_converted <- 0L
  for (col in cols) {
    cleaned <- .clean_num_col(df[[col]], currency, na_strings, negative_parens)
    if (isTRUE(convert)) {
      num        <- suppressWarnings(as.numeric(cleaned))
      all_parsed <- !anyNA(num[!is.na(cleaned)])
      if (all_parsed) {
        df[[col]] <- num
        n_converted <- n_converted + 1L
      } else {
        df[[col]] <- cleaned
      }
    } else {
      df[[col]] <- cleaned
    }
  }
  list(df = df, n_converted = n_converted)
}

#' Clean and parse numeric strings in a data frame
#'
#' The data-frame counterpart of [clean_numbers()]: it takes a data frame and
#' returns a data frame, with no session and no recorded step. Use it when the
#' table is already in hand, for example inside a script or a pipeline.
#'
#' @inheritParams clean_numbers
#' @param df A data frame.
#' @return `df` with the selected columns cleaned.
#' @export
clean_numbers_df <- function(df, cols = NULL,
                             currency        = c("\u00a3", "$", "\u20ac", "\u00a5"),
                             na_strings      = c("-", "\u2014", "n/a", "na", ""),
                             negative_parens = TRUE,
                             convert         = TRUE) {
  cols <- .clean_numbers_cols(df, cols, "the data")
  .clean_numbers_apply(df, cols, currency, na_strings,
                       negative_parens, convert)$df
}

.clean_num_col <- function(x, currency, na_strings, negative_parens) {
  x <- as.character(x)
  x[trimws(tolower(x)) %in% tolower(na_strings)] <- NA
  for (sym in currency) x <- gsub(sym, "", x, fixed = TRUE)
  x <- gsub(",", "", x, fixed = TRUE)
  if (isTRUE(negative_parens)) x <- sub("^\\s*\\((.+)\\)\\s*$", "-\\1", x)
  trimws(x)
}


# --------------------------------------------------------------------------- #
#  split_column()                                                              #
# --------------------------------------------------------------------------- #

# Split `col` into the columns named in `into` with tidyr::separate(). The cell
# text is trimmed first so leading whitespace does not create an empty piece;
# short cells are padded with NA and long ones truncated. The new columns take
# the place of the original (which is kept, unchanged, when `keep = TRUE`).
.split_column_df <- function(df, col, into, sep = "\\s+", keep = FALSE) {
  if (!(col %in% names(df)))
    cli::cli_abort("Column {.val {col}} not found.")
  if (length(into) < 2L)
    cli::cli_abort("{.arg into} must name at least 2 columns.")

  tmp <- df
  tmp[[col]] <- trimws(as.character(df[[col]]))
  out <- tidyr::separate(tmp, dplyr::all_of(col), into = into, sep = sep,
                         remove = !isTRUE(keep), fill = "right", extra = "drop")
  if (isTRUE(keep)) out[[col]] <- df[[col]]
  out <- as.data.frame(out)
  rownames(out) <- NULL
  out
}

#' Split one column into several by a separator
#'
#' Splits each cell in `col` on `sep` (a regex) and stores the resulting
#' pieces in new columns named by `into` (with [tidyr::separate()]).  The original column is removed
#' unless `keep = TRUE`.  Cells with fewer pieces than `length(into)` are
#' padded with `NA`; cells with more are truncated.
#'
#' @param sess A `macrox_session` object.
#' @param table Character label of the target table.
#' @param col Name of the column to split.
#' @param into Character vector of names for the new columns.
#' @param sep Regex separator (default `"\\s+"` — one or more whitespace chars).
#' @param keep If `TRUE`, keep the original column alongside the new ones.
#' @return `sess` invisibly (step is recorded).
#' @export
split_column <- function(sess, table, col, into, sep = "\\s+", keep = FALSE) {
  df     <- get_table(sess, table)
  df_new <- .split_column_df(df, col, into, sep, keep)
  n      <- length(into)

  set_table(sess, table, df_new)
  record_step(sess, list(
    step  = "split_column",
    table = table,
    col   = col,
    into  = as.list(into),
    sep   = sep,
    keep  = isTRUE(keep)
  ))
  cli::cli_inform(c("v" = "Split {.val {col}} into {n} column{?s} in {.val {table}}"))
  invisible(sess)
}


# --------------------------------------------------------------------------- #
#  suggest_schema()                                                            #
# --------------------------------------------------------------------------- #

#' Suggest column types for an extracted table
#'
#' Inspects values in each column and returns a named character vector of type
#' specs compatible with [cast_types()]. Useful as a starting point before
#' calling `cast_types()` or providing a schema to `select_table_llm()`.
#'
#' @param sess A `macrox_session` object.
#' @param label Character label of the table to inspect.
#' @return Named character vector of type specs (invisibly).
#' @export
suggest_schema <- function(sess, label) {
  df     <- get_table(sess, label)
  schema <- vapply(df, .guess_col_type, character(1))
  w      <- max(nchar(names(schema)), 0L)

  cli::cli_h3("Suggested schema for {.val {label}}")
  for (col in names(schema)) {
    cli::cli_bullets(c("*" = paste0(
      formatC(col, width = w, flag = "-"), "  ->  ", schema[[col]]
    )))
  }
  cli::cli_inform(c(
    "i" = "Pass to {.fn cast_types}: {.code cast_types(sess, \"{label}\", c(...))}"
  ))
  invisible(schema)
}

.guess_col_type <- function(x) {
  x_str <- as.character(x)
  x_str <- x_str[!is.na(x_str) & trimws(x_str) != ""]
  if (length(x_str) == 0L) return("character")

  x_clean <- gsub(",", "", x_str, fixed = TRUE)

  x_int <- suppressWarnings(as.integer(x_clean))
  if (!anyNA(x_int) && all(as.character(x_int) == x_clean)) return("integer")

  x_num <- suppressWarnings(as.numeric(x_clean))
  if (!anyNA(x_num)) return("numeric")

  date_fmts <- c(
    "%d/%m/%Y", "%m/%d/%Y", "%Y-%m-%d",
    "%d-%m-%Y", "%d %B %Y", "%B %Y", "%b %Y"
  )
  for (fmt in date_fmts) {
    d <- suppressWarnings(as.Date(x_str, format = fmt))
    if (!anyNA(d)) return(paste0("date:", fmt))
  }

  "character"
}
