# --------------------------------------------------------------------------- #
#  GLiNER2 backend for select_item()                                          #
#                                                                              #
#  GLiNER2 is a 205–340M parameter local NLP model that extracts structured   #
#  fields from text without any API call.  It runs on CPU. The GLiNER2.5     #
#  family (74M, 194M and 287M) uses the same calls and is loaded the same way.#
# --------------------------------------------------------------------------- #

.macrox_gliner_env <- new.env(parent = emptyenv())

# Model choices offered in the app and documented for `gliner_model`.
.gliner_models <- c(
  "Base (205M)"              = "fastino/gliner2-base-v1",
  "Large (340M)"             = "fastino/gliner2-large-v1",
  "2.5 Small (74M, fastest)" = "fastino/gliner2.5-small-v1",
  "2.5 Base (194M)"          = "fastino/gliner2.5-base-v1",
  "2.5 Multilingual (287M)"  = "fastino/gliner2.5-multi-v1"
)


#' Install GLiNER2 in the macrox Python environment
#'
#' Installs the `gliner2` Python package and pre-loads the requested model so
#' it is ready for [select_item()] calls with `backend = "gliner"`.
#'
#' @param model Pre-trained model identifier (HuggingFace repo).  Defaults to
#'   the 205M base model `"fastino/gliner2-base-v1"`.  The 340M large variant
#'   is `"fastino/gliner2-large-v1"`.  The GLiNER2.5 family, which has no
#'   span-length limit, is `"fastino/gliner2.5-small-v1"` (74M, about 3.5x
#'   faster than base on CPU in our test), `"fastino/gliner2.5-base-v1"` (194M)
#'   and `"fastino/gliner2.5-multi-v1"` (287M, multilingual).  GLiNER2.5 needs
#'   `gliner2` 2.2.0 or newer, which this function installs.
#' @param envname Python virtual environment name (default `"r-macrox"`).
#' @param pip_options Additional pip install options (character vector).
#' @return `NULL` invisibly.
#' @export
setup_gliner <- function(model       = "fastino/gliner2-base-v1",
                          envname     = "r-macrox",
                          pip_options = character(0)) {
  if (!requireNamespace("reticulate", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg reticulate} is required.",
      "i" = "Install with: {.code install.packages('reticulate')}"
    ))
  }
  cli::cli_inform(c("i" = "Installing GLiNER2 \u2014 this downloads ~500MB on first run..."))
  reticulate::py_install(
    "gliner2[local]>=2.2.0",
    envname     = envname,
    pip         = TRUE,
    pip_options = pip_options
  )
  cli::cli_inform(c("i" = "Loading model {.val {model}}..."))
  .ensure_gliner(model)
  cli::cli_inform(c("v" = "GLiNER2 ready ({.val {model}})."))
  invisible(NULL)
}


#' Unload the GLiNER2 model from memory
#'
#' @return `NULL` invisibly.
#' @export
close_gliner <- function() {
  if (!is.null(.macrox_gliner_env$py)) {
    tryCatch(
      .macrox_gliner_env$py$gliner_clear(),
      error = function(e) invisible(NULL)
    )
  }
  .macrox_gliner_env$py    <- NULL
  .macrox_gliner_env$model <- NULL
  cli::cli_inform(c("v" = "GLiNER2 model unloaded."))
  invisible(NULL)
}


# Internal: source Python helpers and ensure the right model is loaded.
.ensure_gliner <- function(model = "fastino/gliner2-base-v1") {
  if (!requireNamespace("reticulate", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg reticulate} is required for the GLiNER backend.",
      "i" = "Install with: {.code install.packages('reticulate')}"
    ))
  }

  if (is.null(.macrox_gliner_env$py)) {
    if (!reticulate::py_available(initialize = FALSE) && reticulate::virtualenv_exists("r-macrox"))
      reticulate::use_virtualenv("r-macrox", required = FALSE)
    py_file <- system.file("python", "gliner_helpers.py", package = "macrox")
    if (!nzchar(py_file)) {
      cli::cli_abort("GLiNER helper not found \u2014 try reinstalling macrox.")
    }
    reticulate::source_python(py_file)
    .macrox_gliner_env$py <- reticulate::import_main()
  }

  current <- tryCatch(
    .macrox_gliner_env$py$gliner_loaded_model(),
    error = function(e) NULL
  )

  if (!identical(current, model)) {
    cli::cli_inform(c("i" = "Loading GLiNER2 model {.val {model}}..."))
    .macrox_gliner_env$py$gliner_setup(model)
    .macrox_gliner_env$model <- model
  }

  invisible(.macrox_gliner_env$py)
}
