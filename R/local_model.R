# --------------------------------------------------------------------------- #
#  local_model extraction engine                                             #
#                                                                              #
#  Runs a small learned table-structure model (LiteParse + OCRia-nano, ONNX,   #
#  CPU only, ~60 MB) as a subprocess and parses its HTML tables. Born-digital  #
#  pages use the PDF text layer; scans and images fall back to OCR.            #
#                                                                              #
#  No reticulate: the `lit` command from `pip install liteparse` is called     #
#  with system2(). Python is needed to install and launch it, nothing else.    #
# --------------------------------------------------------------------------- #


# --------------------------------------------------------------------------- #
#  Public API                                                                  #
# --------------------------------------------------------------------------- #

#' Install the local_model engine
#'
#' Creates a private Python virtual environment, installs the `liteparse`
#' package into it with pip, and downloads the small OCRia-nano model package
#' (about 60 MB). Run once. The engine is then found automatically by
#' [select_table_local_model()].
#'
#' To use an existing install instead, put `lit` on your `PATH`, or set
#' `options(macrox.lit_path = "/path/to/lit")` or the `MACROX_LIT`
#' environment variable.
#'
#' @param python Python interpreter used to create the environment
#'   (default `"python3"`).
#' @param pip_options Extra pip flags, e.g.
#'   `c("--index-url", "https://pypi.internal.corp/simple")`.
#' @param pull_model Download the `ocria-nano` model package (default `TRUE`).
#'   Without it LiteParse falls back to Tesseract, which is much weaker on
#'   tables.
#' @return The path to the `lit` executable, invisibly.
#' @export
setup_local_model <- function(python = "python3",
                                pip_options = character(0),
                                pull_model = TRUE) {
  venv <- .lm_venv_dir()
  if (!dir.exists(venv)) {
    cli::cli_inform(c("i" = "Creating Python environment in {.path {venv}}..."))
    dir.create(dirname(venv), recursive = TRUE, showWarnings = FALSE)
    .lm_run(python, c("-m", "venv", venv), "Creating the Python environment")
  }

  pip <- file.path(venv, "bin", "pip")
  cli::cli_inform(c("i" = "Installing {.pkg liteparse}..."))
  .lm_run(pip, c("install", "--quiet", "liteparse", pip_options),
           "Installing liteparse")

  lit <- .lm_find_lit()
  if (is.null(lit)) cli::cli_abort("liteparse installed but `lit` was not found in {.path {venv}}.")

  if (isTRUE(pull_model)) {
    cli::cli_inform(c("i" = "Downloading the ocria-nano model (about 60 MB)..."))
    .lm_run(lit, c("models", "pull", "ocria-nano"), "Downloading ocria-nano")
  }

  cli::cli_inform(c("v" = "local_model is ready ({.path {lit}})."))
  invisible(lit)
}


#' Extract a table with the local_model engine
#'
#' Parses one PDF page with LiteParse and its learned table-structure model,
#' running on CPU. Unlike `bbox`, the model predicts the cell grid, so
#' multi-level (spanning) headers and closely spaced numeric columns stay
#' separate. Born-digital pages are read from the PDF text layer; scanned
#' pages use OCR.
#'
#' Multi-level headers are flattened by joining levels with `"."`, e.g.
#' `Calves born to Beef Bull.Male`.
#'
#' Requires [setup_local_model()] (or `lit` on your `PATH`).
#'
#' @param sess A `macrox_session` object.
#' @param label Character label for the extracted table.
#' @param page Page number (integer).
#' @param table_index Which table to use when several are found on the page
#'   (default 1).
#' @param ocr `"auto"` (default) lets LiteParse OCR pages with no text layer;
#'   `"off"` never OCRs.
#' @return `sess` invisibly (step is recorded).
#' @export
select_table_local_model <- function(sess, label, page, table_index = 1L,
                                    ocr = c("auto", "off")) {
  ocr  <- match.arg(ocr)
  tbls <- .lm_page_tables(sess$path, page, ocr)
  n <- length(tbls)
  if (n == 0L) {
    cli::cli_abort(c(
      "local_model found no tables on page {page}.",
      "i" = "Check the page, or try {.code ocr = \"auto\"} for scanned pages."
    ))
  }
  idx <- min(as.integer(table_index), n)
  if (n > 1L) {
    cli::cli_inform(c(
      "i" = "{n} tables detected on page {page}; using table {idx}. Set {.arg table_index} to pick another."
    ))
  }

  df <- tbls[[idx]]
  if (nrow(df) == 0L) cli::cli_abort("local_model returned an empty table.")

  set_table(sess, label, df)
  record_step(sess, list(
    step        = "select_table_local_model",
    label       = label,
    page        = as.integer(page),
    table_index = as.integer(idx),
    ocr         = ocr
  ))
  cli::cli_inform(c(
    "v" = "Table {.val {label}} extracted via local_model: {nrow(df)} \u00d7 {ncol(df)}"
  ))
  invisible(sess)
}


# --------------------------------------------------------------------------- #
#  Internal helpers                                                            #
# --------------------------------------------------------------------------- #

# Run LiteParse on one page and return a list of data frames (one per table).
.lm_page_tables <- function(path, page, ocr = "auto") {
  lit <- .lm_find_lit()
  if (is.null(lit)) {
    cli::cli_abort(c(
      "Could not find the {.code lit} command.",
      "i" = "Run {.fn setup_local_model} once, or put {.code lit} on your PATH."
    ))
  }
  out <- tempfile(fileext = ".md")
  on.exit(unlink(out), add = TRUE)
  args <- c("parse", shQuote(path), "--target-pages", as.integer(page),
            "--format", "markdown", "-o", shQuote(out), "-q")
  if (identical(ocr, "off")) args <- c(args, "--no-ocr")
  .lm_run(lit, args, paste0("LiteParse on page ", page))
  md <- paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  lapply(.lm_html_tables(md), .html_table_to_df)
}

.lm_venv_dir <- function() {
  file.path(tools::R_user_dir("macrox", "data"), "local-model-venv")
}

.lm_find_lit <- function() {
  cands <- c(
    getOption("macrox.lit_path"),
    Sys.getenv("MACROX_LIT", unset = NA),
    file.path(.lm_venv_dir(), "bin", "lit"),
    file.path(.lm_venv_dir(), "Scripts", "lit.exe"),
    unname(Sys.which("lit"))
  )
  cands <- cands[!is.na(cands) & nzchar(cands)]
  hit <- cands[file.exists(cands)]
  if (length(hit)) hit[[1]] else NULL
}

.lm_run <- function(cmd, args, what) {
  res <- suppressWarnings(system2(cmd, args, stdout = TRUE, stderr = TRUE))
  status <- attr(res, "status") %||% 0L
  if (!identical(as.integer(status), 0L)) {
    cli::cli_abort(c(
      "{what} failed (exit status {status}).",
      "i" = paste(utils::tail(res, 5), collapse = "\n")
    ))
  }
  invisible(res)
}

# All <table>...</table> blocks in a LiteParse markdown string.
.lm_html_tables <- function(md) {
  m <- gregexpr("(?s)<table.*?</table>", md, perl = TRUE)
  regmatches(md, m)[[1]]
}

.html_unescape <- function(x) {
  x <- gsub("<br\\s*/?>", " ", x, perl = TRUE)
  x <- gsub("<[^>]+>", "", x)
  x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&#39;", "'", x, fixed = TRUE)
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  trimws(gsub("\\s+", " ", x))
}

# Convert one HTML table (with rowspan/colspan) to a data frame. Leading rows
# made only of <th> cells are header rows; their levels are joined with ".".
.html_table_to_df <- function(html, sep = ".") {
  rows <- regmatches(html, gregexpr("(?s)<tr[^>]*>.*?</tr>", html, perl = TRUE))[[1]]
  if (!length(rows)) return(data.frame())

  # Place every cell on an occupancy grid so rowspans/colspans expand.
  placed <- list()                       # each: r, c, text
  occupied <- new.env(parent = emptyenv())
  key <- function(r, c) paste(r, c)
  is_hdr <- logical(length(rows))
  max_c <- 0L

  attr_int <- function(attrs, name) {
    m <- regmatches(attrs, regexec(paste0(name, '="?(\\d+)"?'), attrs))[[1]]
    if (length(m) == 2L) max(1L, as.integer(m[2])) else 1L
  }

  for (r in seq_along(rows)) {
    cells <- regmatches(rows[r], gregexpr("(?s)<t[hd][^>]*>.*?</t[hd]>", rows[r], perl = TRUE))[[1]]
    is_hdr[r] <- length(cells) > 0L && all(startsWith(cells, "<th"))
    c_pos <- 1L
    for (cell in cells) {
      while (!is.null(occupied[[key(r, c_pos)]])) c_pos <- c_pos + 1L
      attrs <- sub("^<t[hd]([^>]*)>.*$", "\\1", cell, perl = TRUE)
      cs <- attr_int(attrs, "colspan")
      rs <- attr_int(attrs, "rowspan")
      txt <- .html_unescape(sub("(?s)^<t[hd][^>]*>(.*)</t[hd]>$", "\\1", cell, perl = TRUE))
      for (dr in seq_len(rs) - 1L) for (dc in seq_len(cs) - 1L) {
        assign(key(r + dr, c_pos + dc), TRUE, envir = occupied)
        placed[[length(placed) + 1L]] <- list(r = r + dr, c = c_pos + dc, text = txt)
      }
      max_c <- max(max_c, c_pos + cs - 1L)
      c_pos <- c_pos + cs
    }
  }

  n_r <- max(vapply(placed, `[[`, integer(1), "r"), length(rows))
  mat <- matrix("", nrow = n_r, ncol = max_c)
  for (p in placed) mat[p$r, p$c] <- p$text

  # leading <th>-only rows are the header block
  n_hdr <- 0L
  while (n_hdr < length(is_hdr) && is_hdr[n_hdr + 1L]) n_hdr <- n_hdr + 1L
  if (n_hdr == 0L || n_hdr >= nrow(mat)) n_hdr <- 1L

  hdr <- vapply(seq_len(max_c), function(j) {
    parts <- mat[seq_len(n_hdr), j]
    paste(unique(parts[nzchar(parts)]), collapse = sep)
  }, character(1))
  empty <- !nzchar(hdr)
  hdr[empty] <- paste0("col", seq_len(max_c))[empty]

  df <- as.data.frame(mat[-seq_len(n_hdr), , drop = FALSE], stringsAsFactors = FALSE)
  names(df) <- make.names(hdr, unique = TRUE)
  rownames(df) <- NULL
  df
}
