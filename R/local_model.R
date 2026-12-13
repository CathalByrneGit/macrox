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
#' @section Model licence:
#' The code that runs the model (LiteParse) is Apache-2.0, but the OCRia-nano
#' model it downloads is **not** covered by macrox's MIT licence. It is
#' licensed by LlamaIndex under the "OCRia-nano-1 Model License", a modified
#' Open RAIL-M. In summary, you may not use it:
#'
#' * for any purpose if you, your employer or an entity you are affiliated with
#'   had more than US$2 million gross revenue in the prior year, or has raised
#'   more than US$2 million in funding, **unless** your use is personal or for
#'   "Research Purposes" (non-commercial research, teaching and study;
#'   evaluating or benchmarking the model; or internal research that does not
#'   put the model or its output into a product, service or business workflow);
#' * to provide, or as part of, a "Competing Service" (document parsing, OCR or
#'   table extraction that competes with LlamaIndex's products), whatever your
#'   size, except for research.
#'
#' A port of the licensed code to another language is a derivative that must
#' carry the same licence. macrox does not bundle the model: it is downloaded
#' from LlamaIndex, and a copy of the licence is saved next to it (in the
#' `liteparse/models/ocria-nano` folder of LiteParse's cache). This is a
#' summary, not legal advice: read the licence, and contact LlamaIndex
#' (<https://www.llamaindex.ai/contact>) about commercial use. Without the
#' model, LiteParse falls back to Tesseract, which is weaker on tables.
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
    .lm_licence_notice()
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
#' @section Model licence:
#' The OCRia-nano model this engine downloads has its own licence, which limits
#' use by organisations above US$2 million in revenue or funding and in
#' competing services (research and personal use excepted). See the
#' "Model licence" section of [setup_local_model()] before relying on it.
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

# The model's licence limits who may use it. Shown in full when it is
# downloaded, and as a one-line reminder the first time it is used in a session.
.lm_licence_notice <- function() {
  cli::cli_inform(c(
    "!" = "The OCRia-nano model is not covered by macrox's MIT licence.",
    "i" = "LlamaIndex licenses it (a modified Open RAIL-M) with these limits:",
    "*" = "No use if you, your employer or an affiliated entity had more than US$2M gross revenue last year or has raised more than US$2M, unless it is personal or for research (non-commercial research and study, benchmarking, or internal R&D outside any product, service or business workflow).",
    "*" = "No use in or as part of a \"Competing Service\" (document parsing, OCR or table extraction that competes with LlamaIndex), whatever your size, except for research.",
    "i" = "A copy of the licence is saved with the model. Read it, and contact {.url https://www.llamaindex.ai/contact} about commercial use. This is a summary, not legal advice."
  ))
  invisible(NULL)
}

.lm_licence_once <- function() {
  if (!isTRUE(.lm_cache$licence_shown)) {
    .lm_cache$licence_shown <- TRUE
    cli::cli_inform(c(
      "i" = "local_model uses LlamaIndex's OCRia-nano model under its own licence, which limits use by larger organisations and in competing services. See {.run ?setup_local_model}."
    ))
  }
  invisible(NULL)
}

# Run LiteParse on one page and return a list of data frames (one per table).
.lm_page_tables <- function(path, page, ocr = "auto", bbox = FALSE) {
  .lm_licence_once()
  lit <- .lm_find_lit()
  if (is.null(lit)) {
    cli::cli_abort(c(
      "Could not find the {.code lit} command.",
      "i" = "Run {.fn setup_local_model} once, or put {.code lit} on your PATH."
    ))
  }
  out <- tempfile(fileext = ".md")
  on.exit(unlink(out), add = TRUE)
  .lm_run(lit, .lm_args(path, page, out, ocr), paste0("LiteParse on page ", page))
  .lm_tables_from_md(out, path, page, bbox)
}

.lm_args <- function(path, page, out, ocr = "auto") {
  args <- c("parse", shQuote(path), "--target-pages", as.integer(page),
            "--format", "markdown", "-o", shQuote(out), "-q")
  if (identical(ocr, "off")) args <- c(args, "--no-ocr")
  args
}

# Read the markdown LiteParse wrote and turn its HTML tables into data frames.
.lm_tables_from_md <- function(out, path, page, bbox = FALSE) {
  md <- paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  tbls <- lapply(.lm_html_tables(md), .html_table_to_df)
  if (isTRUE(bbox)) {
    tbls <- lapply(tbls, function(df) {
      attr(df, "mx_bbox") <- .lm_table_bbox(df, path, page)
      df
    })
  }
  tbls
}

# Background jobs, used by the app's "Scan whole document" so R is never
# blocked while LiteParse runs. A job is a `lit parse` process started with
# wait = FALSE; a small shell wrapper writes its exit status to a file that
# is polled. Needs `sh`, so not available on Windows (the app falls back to
# one blocking page at a time there).
.lm_async_ok <- function() .Platform$OS.type != "windows" && nzchar(Sys.which("sh"))

.lm_start_job <- function(path, page, ocr = "auto") {
  lit <- .lm_find_lit()
  if (is.null(lit)) cli::cli_abort("Could not find the {.code lit} command.")
  out <- tempfile(fileext = ".md")
  rc  <- paste0(out, ".rc")
  script <- tempfile(fileext = ".sh")
  writeLines(c(
    paste(c(shQuote(lit), .lm_args(path, page, out, ocr)), collapse = " "),
    paste("echo $? >", shQuote(rc))
  ), script)
  system2("sh", shQuote(script), wait = FALSE, stdout = FALSE, stderr = FALSE)
  list(path = path, page = as.integer(page), out = out, rc = rc, script = script)
}

.lm_job_done <- function(job) file.exists(job$rc)

# Tables for a finished job (with positions); removes its temp files.
.lm_job_result <- function(job, bbox = TRUE) {
  on.exit(unlink(c(job$out, job$rc, job$script)), add = TRUE)
  status <- suppressWarnings(as.integer(readLines(job$rc, warn = FALSE)[1]))
  if (!identical(status, 0L)) {
    cli::cli_abort("LiteParse failed on page {job$page} (exit status {status}).")
  }
  .lm_tables_from_md(job$out, job$path, job$page, bbox)
}

# Word positions per PDF, cached for the session so scanning a whole
# document parses the text layer once. Cleared when the file's mtime changes.
.lm_cache <- new.env(parent = emptyenv())

.lm_words <- function(path) {
  key   <- paste(normalizePath(path, mustWork = FALSE), file.mtime(path))
  if (!identical(.lm_cache$key, key)) {
    .lm_cache$words <- tryCatch(pdftools::pdf_data(path), error = function(e) NULL)
    .lm_cache$key   <- key
  }
  .lm_cache$words
}

# Approximate position of a detected table on its page, in PDF points
# (origin top-left, same convention as `area`). It is the box around the
# text-layer words whose text equals a cell of the table, with outliers
# trimmed and the header words above them added. Returns NULL for pages with
# no text layer (scans) or when too few cells can be matched, in which case
# no overlay is shown.
.lm_table_bbox <- function(df, path, page) {
  pages <- .lm_words(path)
  if (is.null(pages) || page > length(pages)) return(NULL)
  w <- pages[[page]]
  if (!is.data.frame(w) || nrow(w) == 0L) return(NULL)

  cells <- unique(trimws(unlist(df, use.names = FALSE)))
  cells <- cells[nzchar(cells)]
  hit <- w[w$text %in% cells, , drop = FALSE]
  if (nrow(hit) < 4L) return(NULL)

  trim <- function(v) {
    q <- stats::quantile(v, c(0.25, 0.75), names = FALSE)
    iqr <- diff(q)
    v >= q[1] - 1.5 * iqr & v <= q[2] + 1.5 * iqr
  }
  # table rows are lines with several matched cells; isolated matches
  # (page numbers, chart labels, a number repeated in the prose) are dropped
  line <- round(hit$y / 2)
  hit  <- hit[stats::ave(line, line, FUN = length) >= 3L, , drop = FALSE]
  if (nrow(hit) < 4L) return(NULL)
  hit  <- hit[trim(hit$y + hit$height / 2), , drop = FALSE]
  if (nrow(hit) < 4L) return(NULL)

  left   <- min(hit$x);              right  <- max(hit$x + hit$width)
  top    <- min(hit$y);              bottom <- max(hit$y + hit$height)

  # header words sit just above the first matched row
  htok <- unique(unlist(strsplit(names(df), "[. ]+")))
  htok <- htok[nzchar(htok)]
  hdr  <- w[w$text %in% htok & w$y < top & w$y > top - 90 &
              w$x + w$width >= left - 5 & w$x <= right + 5, , drop = FALSE]
  if (nrow(hdr) > 0L) top <- min(top, hdr$y)

  c(top = top - 2, left = left - 2, bottom = bottom + 2, right = right + 2)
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
