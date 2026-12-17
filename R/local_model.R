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

#' Install a local_model backend
#'
#' `local_model` reads tables with a small ONNX model on CPU. It has two
#' backends, which you can install side by side:
#'
#' * `"liteparse"`: LiteParse with LlamaIndex's OCRia-nano model (about 60 MB).
#'   Born-digital pages are read from the PDF text layer; scans use OCR.
#' * `"pleias"`: Pleias-OCR (about 115 MB of ONNX models, MIT licensed). It
#'   reads a picture of the page, so it works on scans and photos too, and it
#'   returns table positions even without a text layer.
#'
#' Each backend gets its own private Python virtual environment, created and
#' filled with pip. Run once per backend. [select_table_local_model()] and
#' [detect_tables()] then find them automatically and use `liteparse` when both
#' are installed, unless you pass `backend` or set
#' `options(macrox.local_model_backend = "pleias")`.
#'
#' To use an existing LiteParse install instead, put `lit` on your `PATH`, or
#' set `options(macrox.lit_path = "/path/to/lit")` or the `MACROX_LIT`
#' environment variable. For Pleias, `options(macrox.pleias_python = ...)` and
#' `options(macrox.pleias_model_dir = ...)` (or the `MACROX_PLEIAS_PYTHON` and
#' `MACROX_PLEIAS_DIR` environment variables) point at your own Python and
#' model folder.
#'
#' @section Licences differ by backend:
#' **Pleias-OCR** (code and weights) is MIT licensed. Its Python package is
#' downloaded from the model's Hugging Face repository, pinned to a fixed
#' revision, and runs on your machine; read the repository before using it
#' where that matters. Because it reads a picture, it can misread a number: on
#' our test page it returned `-3.2%` for `3.2%`. When the PDF has a text layer,
#' macrox checks each number against it, corrects a minus sign that is not in
#' the text, and reports any other number that is not. Scans have no text layer
#' to check against, so check signs and totals yourself.
#'
#' **LiteParse** is Apache-2.0, but the OCRia-nano model it downloads is **not**
#' covered by macrox's MIT licence. It is licensed by LlamaIndex under the
#' "OCRia-nano-1 Model License", a modified Open RAIL-M. In summary, you may
#' not use it:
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
#' carry the same licence. macrox does not bundle either model: they are
#' downloaded from their authors, and the terms are shown at setup. For
#' LiteParse a copy of the licence is saved next to the model (in the
#' `liteparse/models/ocria-nano` folder of LiteParse's cache). This is a
#' summary, not legal advice: read the licence, and contact LlamaIndex
#' (<https://www.llamaindex.ai/contact>) about commercial use. Without the
#' model, LiteParse falls back to Tesseract, which is weaker on tables.
#'
#' @param backend `"liteparse"` (default) or `"pleias"`.
#' @param python Python interpreter used to create the environment
#'   (default `"python3"`).
#' @param pip_options Extra pip flags, e.g.
#'   `c("--index-url", "https://pypi.internal.corp/simple")`.
#' @param pull_model LiteParse only: download the `ocria-nano` model package
#'   (default `TRUE`). Without it LiteParse falls back to Tesseract, which is
#'   much weaker on tables.
#' @param revision Pleias only: the Hugging Face revision (commit) of
#'   `PleIAs/Pleias-OCR` to download. The default is the one macrox was tested
#'   with.
#' @return The path to the `lit` executable (liteparse) or the model folder
#'   (pleias), invisibly.
#' @export
setup_local_model <- function(backend = c("liteparse", "pleias"),
                              python = "python3",
                              pip_options = character(0),
                              pull_model = TRUE,
                              revision = .lm_pleias_revision) {
  backend <- match.arg(backend)
  if (backend == "pleias") {
    return(invisible(.lm_setup_pleias(python, pip_options, revision)))
  }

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
    .lm_licence_notice("liteparse")
    cli::cli_inform(c("i" = "Downloading the ocria-nano model (about 60 MB)..."))
    .lm_run(lit, c("models", "pull", "ocria-nano"), "Downloading ocria-nano")
  }

  cli::cli_inform(c("v" = "local_model (liteparse) is ready ({.path {lit}})."))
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
#' @param ocr LiteParse only: `"auto"` (default) lets it OCR pages with no
#'   text layer; `"off"` never OCRs. Pleias-OCR always reads a picture of the
#'   page.
#' @param backend `"liteparse"` or `"pleias"`. `NULL` (default) uses
#'   `options(macrox.local_model_backend)` if set, otherwise whichever is
#'   installed (`liteparse` first). The backend is recorded in the macro step,
#'   so a replay uses the same one.
#' @return `sess` invisibly (step is recorded).
#' @export
select_table_local_model <- function(sess, label, page, table_index = 1L,
                                    ocr = c("auto", "off"), backend = NULL) {
  ocr     <- match.arg(ocr)
  backend <- .lm_resolve_backend(backend)
  tbls    <- .lm_page_tables(sess$path, page, ocr, backend = backend)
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
  .lm_report_checks(df)
  attr(df, "mx_checks") <- NULL

  set_table(sess, label, df)
  record_step(sess, list(
    step        = "select_table_local_model",
    label       = label,
    page        = as.integer(page),
    table_index = as.integer(idx),
    ocr         = ocr,
    backend     = backend
  ))
  cli::cli_inform(c(
    "v" = "Table {.val {label}} extracted via local_model ({backend}): {nrow(df)} \u00d7 {ncol(df)}"
  ))
  invisible(sess)
}


# --------------------------------------------------------------------------- #
#  Internal helpers                                                            #
# --------------------------------------------------------------------------- #

# Backends. The default is liteparse for continuity; pass `backend`, or set
# options(macrox.local_model_backend), to choose.
.lm_backends <- c("liteparse", "pleias")

.lm_resolve_backend <- function(backend = NULL) {
  b <- backend %||% getOption("macrox.local_model_backend")
  if (!is.null(b)) return(match.arg(b, .lm_backends))
  if (!is.null(.lm_find_lit())) return("liteparse")
  if (!is.null(.lm_find_pleias())) return("pleias")
  "liteparse"
}

.lm_backend_ready <- function(backend) {
  if (identical(backend, "pleias")) !is.null(.lm_find_pleias()) else !is.null(.lm_find_lit())
}

.lm_setup_hint <- function(backend) {
  sprintf("Run macrox::setup_local_model(\"%s\") once.", backend)
}

# The OCRia-nano model's licence limits who may use it. Shown in full when it
# is downloaded, and as a one-line reminder the first time it is used in a
# session. Pleias-OCR is MIT licensed and needs no such notice.
.lm_licence_notice <- function(backend = "liteparse") {
  if (identical(backend, "pleias")) {
    cli::cli_inform(c(
      "i" = "Pleias-OCR is MIT licensed (code and weights).",
      "i" = "Its Python package is downloaded from the Hugging Face repository and runs on your machine; macrox pins a fixed revision."
    ))
    return(invisible(NULL))
  }
  cli::cli_inform(c(
    "!" = "The OCRia-nano model is not covered by macrox's MIT licence.",
    "i" = "LlamaIndex licenses it (a modified Open RAIL-M) with these limits:",
    "*" = "No use if you, your employer or an affiliated entity had more than US$2M gross revenue last year or has raised more than US$2M, unless it is personal or for research (non-commercial research and study, benchmarking, or internal R&D outside any product, service or business workflow).",
    "*" = "No use in or as part of a \"Competing Service\" (document parsing, OCR or table extraction that competes with LlamaIndex), whatever your size, except for research.",
    "i" = "A copy of the licence is saved with the model. Read it, and contact {.url https://www.llamaindex.ai/contact} about commercial use. This is a summary, not legal advice."
  ))
  invisible(NULL)
}

.lm_licence_once <- function(backend = "liteparse") {
  if (identical(backend, "pleias")) return(invisible(NULL))
  if (!isTRUE(.lm_cache$licence_shown)) {
    .lm_cache$licence_shown <- TRUE
    cli::cli_inform(c(
      "i" = "local_model (liteparse) uses LlamaIndex's OCRia-nano model under its own licence, which limits use by larger organisations and in competing services. See {.run ?setup_local_model}."
    ))
  }
  invisible(NULL)
}

# Run LiteParse on one page and return a list of data frames (one per table).
.lm_page_tables <- function(path, page, ocr = "auto", bbox = FALSE, backend = NULL) {
  backend <- .lm_resolve_backend(backend)
  .lm_licence_once(backend)
  if (identical(backend, "pleias")) return(.lm_pleias_page(path, page, bbox))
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

# HTML tables in a markdown file, as data frames.
.lm_md_tables <- function(out) {
  md <- paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  lapply(.lm_html_tables(md), .html_table_to_df)
}

# Read the markdown LiteParse wrote and turn its HTML tables into data frames,
# with positions taken from the PDF text layer.
.lm_tables_from_md <- function(out, path, page, bbox = FALSE) {
  tbls <- .lm_md_tables(out)
  if (isTRUE(bbox)) {
    tbls <- lapply(tbls, function(df) {
      attr(df, "mx_bbox") <- .lm_table_bbox(df, path, page)
      df
    })
  }
  tbls
}

# --------------------------------------------------------------------------- #
#  Pleias-OCR backend                                                         #
#                                                                             #
#  inst/python/pleias_run.py runs the ONNX models on a picture of the page and #
#  writes Markdown (tables as HTML) plus one bounding-box line per table. R    #
#  renders the page, calls the script, and parses the result like LiteParse's. #
# --------------------------------------------------------------------------- #

# Hugging Face revision of PleIAs/Pleias-OCR that macrox was tested with. The
# repository ships the Python package that is run, so it is pinned.
.lm_pleias_revision <- "c156e83be3c54dd39a61e2645a4c7bdc9a6da2c3"

.lm_data_dir <- function() tools::R_user_dir("macrox", "data")
.lm_pleias_venv_dir <- function() file.path(.lm_data_dir(), "pleias-venv")
.lm_pleias_default_model_dir <- function() file.path(.lm_data_dir(), "pleias-ocr")

# Python interpreter and model folder for Pleias-OCR, or NULL if either is
# missing.
.lm_find_pleias <- function() {
  venv <- .lm_pleias_venv_dir()
  py <- c(getOption("macrox.pleias_python"),
          Sys.getenv("MACROX_PLEIAS_PYTHON", unset = NA),
          file.path(venv, "bin", "python"),
          file.path(venv, "Scripts", "python.exe"))
  py <- py[!is.na(py) & nzchar(py)]
  py <- py[file.exists(py)]
  dirs <- c(getOption("macrox.pleias_model_dir"),
            Sys.getenv("MACROX_PLEIAS_DIR", unset = NA),
            .lm_pleias_default_model_dir())
  dirs <- dirs[!is.na(dirs) & nzchar(dirs)]
  dirs <- dirs[file.exists(file.path(dirs, "onnx", "manifest.json")) &
                 dir.exists(file.path(dirs, "pleias_ocr"))]
  if (length(py) == 0L || length(dirs) == 0L) return(NULL)
  list(python = py[[1L]], model_dir = dirs[[1L]])
}

.lm_pleias_script <- function() system.file("python", "pleias_run.py", package = "macrox")

# Threads for one Pleias process; a share of the total when several run at once.
.lm_pleias_threads <- function(parallel = 1L) {
  max(1L, as.integer(getOption("macrox.pleias_threads", 4L)) %/% as.integer(parallel))
}

# Picture of one PDF page for the model.
.lm_render_page <- function(path, page, dpi = 200L) {
  # `filenames` is a sprintf template taking the page number and the format
  files <- pdftools::pdf_convert(path, pages = page, format = "png", dpi = dpi,
                                 filenames = paste0(tempfile("mxpage"), "-%d.%s"),
                                 verbose = FALSE)
  files[[1L]]
}

.lm_pleias_args <- function(inst, image, out, threads) {
  c(shQuote(.lm_pleias_script()), "--model-dir", shQuote(inst$model_dir),
    "--image", shQuote(image), "--out", shQuote(out), "--threads", as.integer(threads))
}

.lm_pleias_missing <- function() {
  cli::cli_abort(c(
    "Pleias-OCR is not installed.",
    "i" = "Run {.code macrox::setup_local_model(\"pleias\")} once, or use {.code backend = \"liteparse\"}."
  ), call = NULL)
}

# Run Pleias-OCR on one page and return a list of data frames (one per table).
.lm_pleias_page <- function(path, page, bbox = FALSE) {
  inst <- .lm_find_pleias()
  if (is.null(inst)) .lm_pleias_missing()
  img <- .lm_render_page(path, page)
  out <- tempfile(fileext = ".md")
  on.exit(unlink(c(img, out, paste0(out, ".bbox.tsv"))), add = TRUE)
  .lm_run(inst$python, .lm_pleias_args(inst, img, out, .lm_pleias_threads(1L)),
          paste0("Pleias-OCR on page ", page))
  .lm_tables_from_pleias(out, path, page, bbox)
}

# Table positions Pleias reported, as c(top, left, bottom, right) in PDF points
# (origin top-left). The file has one "x1 y1 x2 y2" line per table on a 0-1000
# grid, in reading order.
.lm_pleias_boxes <- function(file, path, page) {
  if (!file.exists(file)) return(list())
  lines <- readLines(file, warn = FALSE)
  lines <- lines[nzchar(trimws(lines))]
  size <- tryCatch(as.numeric(pdftools::pdf_pagesize(path)[page, c("width", "height")]),
                   error = function(e) NULL)
  if (length(lines) == 0L || is.null(size) || anyNA(size)) return(list())
  lapply(lines, function(l) {
    v <- suppressWarnings(as.numeric(strsplit(l, "\t", fixed = TRUE)[[1L]]))
    if (length(v) < 4L || anyNA(v[1:4])) return(NULL)
    c(top    = v[2L] / 1000 * size[2L] - 2, left   = v[1L] / 1000 * size[1L] - 2,
      bottom = v[4L] / 1000 * size[2L] + 2, right  = v[3L] / 1000 * size[1L] + 2)
  })
}

# Tables from the Markdown Pleias wrote. Positions come from the PDF text layer
# when it matches the table (that box hugs the table), and otherwise from the
# model's own table boxes, which also cover pages with no text layer but can
# run wider than the table.
.lm_tables_from_pleias <- function(out, path, page, bbox = FALSE) {
  tbls <- lapply(.lm_md_tables(out), .lm_check_numbers, path = path, page = page)
  if (isTRUE(bbox)) {
    boxes  <- .lm_pleias_boxes(paste0(out, ".bbox.tsv"), path, page)
    paired <- length(boxes) == length(tbls) && !any(vapply(boxes, is.null, NA))
    for (j in seq_along(tbls)) {
      bb <- .lm_table_bbox(tbls[[j]], path, page)
      if (is.null(bb) && paired) bb <- boxes[[j]]
      attr(tbls[[j]], "mx_bbox") <- bb
    }
  }
  tbls
}

# Pleias reads a picture, so a number can be misread (we saw "3.2%" come back as
# "-3.2%"). When the page has a text layer, that text is the truth: a cell with a
# leading minus that is not in the text, but whose unsigned form is, is corrected.
# Any other number that does not appear in the text is counted, so the caller
# can say that it may be an OCR error. Pages with no text layer are left alone.
# The counts are kept in the "mx_checks" attribute.
.lm_check_numbers <- function(df, path, page) {
  words <- .lm_words(path)
  w <- if (!is.null(words) && page <= length(words)) words[[page]] else NULL
  if (!is.data.frame(w) || nrow(w) == 0L || ncol(df) == 0L) return(df)
  tokens  <- unique(w$text)
  numeric <- "^-?[0-9][0-9,.]*%?$"
  fixed <- 0L; unmatched <- 0L
  for (j in seq_along(df)) {
    x <- df[[j]]
    if (!is.character(x)) next
    cell <- trimws(x)
    is_num <- !is.na(cell) & grepl(numeric, cell)
    bad    <- is_num & !(cell %in% tokens)
    flip   <- bad & startsWith(cell, "-") & sub("^-", "", cell) %in% tokens
    if (any(flip)) {
      x[flip] <- sub("^-", "", cell[flip])
      fixed   <- fixed + sum(flip)
      bad[flip] <- FALSE
    }
    unmatched <- unmatched + sum(bad)
    df[[j]] <- x
  }
  attr(df, "mx_checks") <- list(fixed = fixed, unmatched = unmatched)
  df
}

# Tell the user what .lm_check_numbers() found for a table.
.lm_report_checks <- function(df) {
  chk <- attr(df, "mx_checks")
  if (is.null(chk)) return(invisible(NULL))
  if (chk$fixed > 0L) {
    cli::cli_inform(c("i" = "Corrected {chk$fixed} cell{?s} where OCR had added a minus sign that is not in the PDF text."))
  }
  if (chk$unmatched > 0L) {
    cli::cli_inform(c("!" = "{chk$unmatched} number{?s} in this table do not appear in the PDF's text layer and may be OCR errors. Check them against the page."))
  }
  invisible(NULL)
}

.lm_setup_pleias <- function(python, pip_options, revision) {
  venv <- .lm_pleias_venv_dir()
  if (!dir.exists(venv)) {
    cli::cli_inform(c("i" = "Creating Python environment in {.path {venv}}..."))
    dir.create(dirname(venv), recursive = TRUE, showWarnings = FALSE)
    .lm_run(python, c("-m", "venv", venv), "Creating the Python environment")
  }
  py  <- if (file.exists(file.path(venv, "bin", "python"))) file.path(venv, "bin", "python") else file.path(venv, "Scripts", "python.exe")
  cli::cli_inform(c("i" = "Installing onnxruntime and friends..."))
  .lm_run(py, c("-m", "pip", "install", "--quiet", "onnxruntime", "numpy", "pillow",
                "opencv-python-headless", "huggingface-hub", pip_options),
          "Installing the Pleias-OCR dependencies")

  .lm_licence_notice("pleias")
  model_dir <- .lm_pleias_default_model_dir()
  cli::cli_inform(c("i" = "Downloading Pleias-OCR (about 115 MB) at revision {.val {substr(revision, 1, 8)}}..."))
  dl <- tempfile(fileext = ".py")
  on.exit(unlink(dl), add = TRUE)
  writeLines(c(
    "import sys",
    "from huggingface_hub import snapshot_download",
    "snapshot_download('PleIAs/Pleias-OCR', revision=sys.argv[1],",
    "                  allow_patterns=['pleias_ocr/*', 'pleias_ocr/**/*', 'onnx/*'],",
    "                  local_dir=sys.argv[2])"
  ), dl)
  dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)
  .lm_run(py, c(shQuote(dl), revision, shQuote(model_dir)), "Downloading Pleias-OCR")

  inst <- .lm_find_pleias()
  if (is.null(inst)) {
    cli::cli_abort("Pleias-OCR was downloaded but could not be found in {.path {model_dir}}.")
  }
  cli::cli_inform(c("v" = "local_model (pleias) is ready ({.path {model_dir}})."))
  model_dir
}


# Background jobs, used by the app's "Scan whole document" so R is never
# blocked while LiteParse runs. A job is a `lit parse` process started with
# wait = FALSE; a small shell wrapper writes its exit status to a file that
# is polled. Needs `sh`, so not available on Windows (the app falls back to
# one blocking page at a time there).
.lm_async_ok <- function() .Platform$OS.type != "windows" && nzchar(Sys.which("sh"))

.lm_start_job <- function(path, page, ocr = "auto", backend = NULL, parallel = 3L) {
  backend <- .lm_resolve_backend(backend)
  image <- NULL
  if (identical(backend, "pleias")) {
    inst <- .lm_find_pleias()
    if (is.null(inst)) .lm_pleias_missing()
    image <- .lm_render_page(path, page)
  } else {
    lit <- .lm_find_lit()
    if (is.null(lit)) cli::cli_abort("Could not find the {.code lit} command.")
  }
  out <- tempfile(fileext = ".md")
  rc  <- paste0(out, ".rc")
  script <- tempfile(fileext = ".sh")
  cmd <- if (identical(backend, "pleias")) {
    paste(c(shQuote(inst$python),
            .lm_pleias_args(inst, image, out, .lm_pleias_threads(parallel))), collapse = " ")
  } else {
    paste(c(shQuote(lit), .lm_args(path, page, out, ocr)), collapse = " ")
  }
  writeLines(c(cmd, paste("echo $? >", shQuote(rc))), script)
  system2("sh", shQuote(script), wait = FALSE, stdout = FALSE, stderr = FALSE)
  list(path = path, page = as.integer(page), out = out, rc = rc, script = script,
       backend = backend, image = image)
}

.lm_job_done <- function(job) file.exists(job$rc)

# Tables for a finished job (with positions); removes its temp files.
.lm_job_result <- function(job, bbox = TRUE) {
  on.exit(unlink(c(job$out, job$rc, job$script, job$image,
                   paste0(job$out, ".bbox.tsv"))), add = TRUE)
  backend <- job$backend %||% "liteparse"
  status  <- suppressWarnings(as.integer(readLines(job$rc, warn = FALSE)[1]))
  if (!identical(status, 0L)) {
    cli::cli_abort("{if (backend == 'pleias') 'Pleias-OCR' else 'LiteParse'} failed on page {job$page} (exit status {status}).")
  }
  if (identical(backend, "pleias")) {
    .lm_tables_from_pleias(job$out, job$path, job$page, bbox)
  } else {
    .lm_tables_from_md(job$out, job$path, job$page, bbox)
  }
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
