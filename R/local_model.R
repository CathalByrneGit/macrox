#' Set up offline local table extraction in R
#'
#' Install ocrformulas from CathalByrneGit/ocrformulas, then run this once.
#' Installs CPU ONNX Runtime if needed and caches the checksummed Pleias
#' table model and English PaddleOCR detector and recogniser.
#' @param backend The only backend is "ocrformulas". Old "pleias" and
#'   "liteparse" values migrate with a warning.
#' @return Named list of cached artifact paths, invisibly.
#' @export
setup_local_model <- function(backend = "ocrformulas") {
  .lm_resolve_backend(backend)
  .lm_require()
  if (!onnxr::onnx_is_loaded()) onnxr::onnx_install(cuda = FALSE)
  if (!onnxr::onnx_is_loaded()) cli::cli_abort("ONNX Runtime could not be loaded. Restart R and retry.")
  models <- c("pleias-tables", "ppocr-v5-english")
  invisible(lapply(setNames(models, models), ocrformulas::ocr_install))
}

.lm_resolve_backend <- function(backend = NULL) {
  if (identical(backend, "pleias") || identical(backend, "liteparse")) {
    cli::cli_warn("The {backend} backend was retired. Using ocrformulas in R. Check the table index, headers and values before saving.")
  } else if (!is.null(backend) && !identical(backend, "ocrformulas")) {
    cli::cli_abort("Unknown local backend. Use {.val ocrformulas}.")
  }
  "ocrformulas"
}

.lm_require <- function() {
  if (!requireNamespace("ocrformulas", quietly = TRUE) ||
      utils::packageVersion("ocrformulas") < "0.1.3") {
    cli::cli_abort("Install {.code remotes::install_github('CathalByrneGit/ocrformulas')} and run {.code macrox::setup_local_model()}.")
  }
  if (!requireNamespace("pdftools", quietly = TRUE))
    cli::cli_abort("Install pdftools for local PDF extraction.")
}

.lm_ready <- function() {
  .lm_require()
  if (!onnxr::onnx_is_loaded())
    cli::cli_abort("Run {.code macrox::setup_local_model()} to install ONNX Runtime.")
  tryCatch(ocrformulas::ocr_install("pleias-tables", offline = TRUE),
           error = function(e) cli::cli_abort("Run {.code macrox::setup_local_model()} to cache the local models.", parent = e))
  invisible(TRUE)
}

# Turn positioned lines into a rectangular character table. A wrapped cell
# may contain several lines. Propagate spans before flattening header tiers.
.lm_grid <- function(lines) {
  nr <- max(lines$row + lines$row_span - 1L)
  nc <- max(lines$column + lines$column_span - 1L)
  grid <- matrix("", nr, nc)
  header <- logical(nr)
  for (i in seq_len(nrow(lines))) {
    rows <- lines$row[i] + seq_len(lines$row_span[i]) - 1L
    cols <- lines$column[i] + seq_len(lines$column_span[i]) - 1L
    grid[rows, cols] <- trimws(paste(grid[rows, cols], lines$text[i]))
    if (lines$header[i]) header[rows] <- TRUE
  }
  nh <- match(FALSE, header, nomatch = nr + 1L) - 1L
  if (nh == 0L || nh >= nr) nh <- 1L
  # A wide parent heading may have only its anchor column labelled.
  if (nh > 1L) for (r in seq_len(nh - 1L)) {
    for (j in seq_len(nc)[-1L]) {
      if (!nzchar(grid[r,j]) && nzchar(grid[r+1L,j]))
        grid[r,j] <- grid[r,j-1L]
    }
  }
  labels <- vapply(seq_len(nc), function(j) {
    parts <- unique(grid[seq_len(nh), j])
    if (!any(nzchar(parts))) return(paste0("col", j))
    paste(parts[nzchar(parts)], collapse = ".")
  }, character(1))
  df <- as.data.frame(grid[-seq_len(nh), , drop = FALSE], stringsAsFactors = FALSE)
  names(df) <- make.names(labels, unique = TRUE)
  df
}

.lm_read <- function(...) ocrformulas::ocr_read(..., offline = TRUE)

.lm_page_tables <- function(path, page, ocr = "auto", bbox = FALSE, backend = NULL) {
  .lm_resolve_backend(backend)
  .lm_ready()
  size <- pdftools::pdf_pagesize(path)
  if (length(page) != 1L || !page %in% seq_len(nrow(size))) cli::cli_abort("Invalid PDF page.")
  size <- size[page, ]
  words <- .lm_words(path)[[page]]
  tables <- list()
  if (is.data.frame(words) && nrow(words) > 0L) {
    doc <- .lm_read(path, model = "pleias-tables", pages = page)
    tables <- doc$pages[[1L]]$tables
  }
  scanned <- !length(tables) && ocr == "auto"
  sx <- sy <- 1
  if (scanned) {
    scan <- .lm_read(path, model = "ppocr-v5-english", pages = page)$pages[[1L]]
    if (!nrow(scan$lines)) return(list())
    layout <- .lm_read(scan$lines, model = "pleias-tables",
                       width = scan$width, height = scan$height)
    tables <- layout$pages[[1L]]$tables
    sx <- size$width / scan$width
    sy <- size$height / scan$height
  }
  lapply(tables, function(lines) {
    df <- .lm_grid(lines)
    if (scanned) df <- .lm_check_numbers(df, path, page)
    if (bbox) attr(df, "mx_bbox") <- c(top = min(lines$y0)*sy, left = min(lines$x0)*sx,
                                       bottom = max(lines$y1)*sy, right = max(lines$x1)*sx)
    df
  })
}

#' Extract a table locally with ocrformulas
#'
#' Use [setup_local_model()] once before offline extraction.
#' @param sess A macrox session.
#' @param label Table label.
#' @param page One-based PDF page.
#' @param table_index One-based table index.
#' @param ocr "auto" uses English PaddleOCR when embedded text yields no
#'   tables. "off" reads embedded text only.
#' @param backend NULL or "ocrformulas". Legacy backend names migrate with a warning.
#' @return The session invisibly, with a recorded step.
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
