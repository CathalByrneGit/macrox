#' View a recorded step's location in the PDF
#'
#' Renders the PDF page for a `select_table`, `select_table_llm` or `select_table_local_model` step and
#' opens it in the RStudio Viewer or system browser. If the step used a
#' bounding box, the selected area is highlighted in blue. Requires `magick`
#' for annotations (Suggests).
#'
#' @param sess A `macrox_session` object.
#' @param step Integer step index. Defaults to the most recent step with a
#'   page location (`select_table`, `select_table_llm` or `select_table_local_model`).
#' @param dpi Render resolution (default 150).
#' @return The bounding box area (named numeric vector or NULL), invisibly.
#' @export
view_in_pdf <- function(sess, step = NULL, dpi = 150) {
  steps <- sess$steps
  page_steps <- c("select_table", "select_table_llm", "select_table_local_model")

  if (is.null(step)) {
    # Find last step with a page location
    idx <- rev(which(vapply(steps, function(s) s$step %in% page_steps, logical(1))))
    if (length(idx) == 0) {
      cli::cli_abort("No {.val select_table}, {.val select_table_llm} or {.val select_table_local_model} steps recorded yet.")
    }
    step <- idx[[1]]
  }

  if (step < 1 || step > length(steps)) {
    cli::cli_abort("Step index {step} out of range (1\u2013{length(steps)}).")
  }

  s <- steps[[step]]
  if (!s$step %in% page_steps) {
    cli::cli_abort(
      "Step [{step}] is {.val {s$step}}, not {.val select_table}, {.val select_table_llm} or {.val select_table_local_model}. Only these steps have a page location."
    )
  }

  page     <- s$page
  area     <- s$area
  page_raw <- tryCatch(
    pdftools::pdf_render_page(sess$path, page = page, dpi = dpi, numeric = FALSE),
    error = function(e) cli::cli_abort("Failed to render page {page}: {conditionMessage(e)}")
  )

  img <- .annotate_page(page_raw, area, sess$path, page, dpi)

  tmp_html <- .save_viewer_html(img, step, s)

  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    rstudioapi::viewer(tmp_html)
  } else {
    utils::browseURL(tmp_html)
  }

  area_str <- if (!is.null(area)) {
    paste0("area=[", paste(round(area), collapse = ","), "]")
  } else {
    "no bounding box"
  }
  cli::cli_inform(c("i" = "Step [{step}]: {.val {s$label}} | page {page} | {area_str}"))

  invisible(area)
}


#' Interactively select a table area
#'
#' Opens a click-and-drag gadget (via `tabulapdf::locate_areas`) to capture
#' bounding box coordinates. Returns a named `c(top, left, bottom, right)`
#' vector suitable for passing directly to [select_table()].
#'
#' @param sess A `macrox_session` object.
#' @param page Page number to display (default 1).
#' @return Named numeric vector `c(top, left, bottom, right)`, invisibly.
#' @export
locate_area <- function(sess, page = 1) {
  cli::cli_inform(c(
    "i" = "Opening interactive area selector for page {page}\u2026",
    "i" = "Click and drag over the table, then click Done."
  ))

  result <- tryCatch(
    tabulapdf::locate_areas(sess$path, pages = page),
    error = function(e) cli::cli_abort("locate_areas failed: {conditionMessage(e)}")
  )

  area <- unlist(result[[1]])
  names(area) <- c("top", "left", "bottom", "right")

  cli::cli_inform(c(
    "v" = "Area captured: top={round(area['top'])}, left={round(area['left'])}, bottom={round(area['bottom'])}, right={round(area['right'])}",
    "i" = "Use with: {.code select_table(sess, label = '...', page = {page}, area = c({round(area['top'])}, {round(area['left'])}, {round(area['bottom'])}, {round(area['right'])}))}"
  ))

  invisible(area)
}


# --------------------------------------------------------------------------- #
#  .annotate_page() — internal                                                 #
# --------------------------------------------------------------------------- #

.annotate_page <- function(page_raw, area, pdf_path, page, dpi, boxes = NULL) {
  if (!requireNamespace("magick", quietly = TRUE)) {
    cli::cli_warn("Install {.pkg magick} for bounding box highlights.")
    # Return raw bytes as-is
    return(page_raw)
  }

  img <- magick::image_read(page_raw)

  if (!is.null(area) || length(boxes) > 0L) {
    # Get page dimensions in PDF points
    pg_size <- tryCatch(
      pdftools::pdf_pagesize(pdf_path)[page, ],
      error = function(e) NULL
    )

    if (!is.null(pg_size)) {
      info      <- magick::image_info(img)
      img_w     <- info$width
      img_h     <- info$height
      pts_w     <- pg_size$width
      pts_h     <- pg_size$height

      sx <- img_w / pts_w
      sy <- img_h / pts_h

      img <- magick::image_draw(img)

      # Detected tables: dashed amber boxes numbered like the result cards.
      # Each box is list(index, bbox = c(top, left, bottom, right)) in points.
      for (b in boxes) {
        bb <- b$bbox
        # white halo under the dashed amber line keeps it visible on any colour
        graphics::rect(bb[["left"]] * sx, bb[["top"]] * sy,
                       bb[["right"]] * sx, bb[["bottom"]] * sy,
                       border = "#ffffff", col = "#c47c0012", lwd = 8)
        graphics::rect(bb[["left"]] * sx, bb[["top"]] * sy,
                       bb[["right"]] * sx, bb[["bottom"]] * sy,
                       border = "#b45309", col = NA, lwd = 4, lty = 2)
        graphics::rect(bb[["left"]] * sx - 4, bb[["top"]] * sy - 34,
                       bb[["left"]] * sx + 40, bb[["top"]] * sy - 2,
                       border = "#ffffff", col = "#b45309", lwd = 2)
        graphics::text(bb[["left"]] * sx + 18, bb[["top"]] * sy - 18,
                       labels = b$index, col = "white", cex = 2.2, font = 2)
      }

      if (!is.null(area)) {
        # area = c(top, left, bottom, right) in pts, origin top-left
        graphics::rect(area[["left"]] * sx, area[["top"]] * sy,
                       area[["right"]] * sx, area[["bottom"]] * sy,
                       border = "#0ea5e9", col = "#0ea5e920", lwd = 2)
      }
      grDevices::dev.off()
    }
  }

  img
}


# --------------------------------------------------------------------------- #
#  .save_viewer_html() — internal                                              #
# --------------------------------------------------------------------------- #

.save_viewer_html <- function(img, step_idx, step_def) {
  # Save both files into the SAME temp directory and reference the image
  # with a relative src="page.png". RStudio Viewer sandboxes absolute
  # filesystem paths in <img src>, so an absolute path produces a blank image.
  tmp_dir  <- tempfile()
  dir.create(tmp_dir, showWarnings = FALSE)
  tmp_png  <- file.path(tmp_dir, "page.png")
  tmp_html <- file.path(tmp_dir, "view.html")

  if (inherits(img, "magick-image")) {
    magick::image_write(img, path = tmp_png, format = "png")
  } else {
    writeBin(img, tmp_png)
  }

  area <- step_def$area
  area_str <- if (!is.null(area)) {
    paste0("top=", round(area[["top"]]),
           " left=", round(area[["left"]]),
           " bottom=", round(area[["bottom"]]),
           " right=", round(area[["right"]]))
  } else {
    "no bounding box"
  }

  method_str <- step_def$method %||% "lattice"
  label_str  <- step_def$label  %||% "?"
  page_str   <- step_def$page   %||% "?"

  html <- paste0(
    '<!DOCTYPE html><html><head>',
    '<meta charset="UTF-8">',
    '<style>',
    'body{margin:0;padding:0;background:#1e1e2e;font-family:monospace;color:#cdd6f4;}',
    '.header{background:#313244;padding:8px 12px;font-size:13px;border-bottom:1px solid #45475a;}',
    '.header span{margin-right:16px;}',
    'img{max-width:100%;display:block;}',
    '</style></head><body>',
    '<div class="header">',
    '<span><b>Step [', step_idx, ']</b></span>',
    '<span>Label: <b>', label_str, '</b></span>',
    '<span>Page: <b>', page_str, '</b></span>',
    '<span>Method: <b>', method_str, '</b></span>',
    '<span>Area: <b>', area_str, '</b></span>',
    '</div>',
    '<img src="page.png" />',
    '</body></html>'
  )

  writeLines(html, tmp_html)
  tmp_html
}
