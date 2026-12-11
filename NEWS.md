# macrox (development version)

## New

* New `local_model` extraction engine: `select_table_local_model()` and
  `setup_local_model()`. It runs LiteParse with the OCRia-nano table-structure
  model (about 60 MB, CPU only) as a subprocess, so spanning headers and tightly
  spaced numeric columns stay separate. It reads the PDF text layer for
  born-digital pages and uses OCR for scans and images. No reticulate needed.
  Install with `setup_local_model()`, or put the `lit` command on your `PATH`
  (or set `options(macrox.lit_path = ...)` / `MACROX_LIT`).
* `detect_tables()`, `detect_tables_quietly()`, `test_extraction()`, the Shiny
  app (Extract panel and the module's new "Local model" tab) support
  `method = "local_model"`.
* Macros record and replay `select_table_local_model` steps.

## Removed

* The Docling engine is removed: `select_table_docling()`, `setup_docling()`
  and `close_docling()`, and `method = "docling"` in `detect_tables()` and the
  app. `local_model` matched Docling's accuracy on our test table at about 14x
  the speed and about 1/30 of the install size. Replaying a macro that still
  has a `select_table_docling` step now stops with a message; change the step
  name to `select_table_local_model` in the YAML, or re-record the step.
