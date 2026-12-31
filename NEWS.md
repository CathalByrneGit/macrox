# macrox 0.1.1

* Local table extraction now uses ocrformulas exclusively. Install the R
  dependencies and rerun setup_local_model() once. Legacy backend names
  warn and migrate on replay. Review table indices and headers.
* Document scans run one page at a time in R.
* GLiNER is removed. The `gliner` backend of `select_item()` is gone, along with
  `setup_gliner()`, `close_gliner()`, `select_items_batch()`, `select_struct()`,
  `struct_to_df()` and the app's Struct tab and Batch (GLiNER) dialog.
  `select_item()` now uses an LLM only, and its `backend`, `gliner_model` and
  `all_matches` arguments are gone. `reticulate` is no longer a suggested
  package, so macrox no longer needs Python at all. A macro that has a GLiNER
  step stops on replay with a message saying so; delete `backend: gliner` from
  `select_item` steps to run them with the LLM, and remove `select_struct` and
  `struct_to_df` steps.

# macrox 0.1.0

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

## Pleias-OCR backend for local_model

`local_model` now has two backends: `"liteparse"` (as before) and `"pleias"`,
which runs Pleias-OCR (MIT licensed, ONNX, CPU, about 115 MB) on a picture of the
page. It reads scans and photos, and returns table positions even without a text
layer. `setup_local_model("pleias")` creates a private Python environment,
installs `onnxruntime` and friends, and downloads the model from Hugging Face at
a pinned revision. `select_table_local_model()`, `detect_tables()`,
`detect_tables_quietly()` and `test_extraction()` take `backend`, the macro step
records it, and the Shiny app has a Backend menu. With no `backend`, macrox uses
`options(macrox.local_model_backend)`, otherwise whichever is installed
(`liteparse` first when both are). Licences differ: each backend shows its own
terms at setup. Because Pleias reads a picture it can misread numbers (it
returned `-3.2%` for `3.2%`); when the PDF has a text layer, each number is
checked against it, a spurious minus sign is corrected, and any other number
not in the text is reported. On eight further pages of our test report Pleias
found tables on all eight where LiteParse found them on four, with about 0.5%
of cells wrong.

## Licence notice for local_model

The OCRia-nano model that `local_model` downloads is not under macrox's MIT
licence. Its licence limits use by organisations above US$2 million in revenue
or funding and in competing document-parsing services (personal and research
use excepted). `setup_local_model()` now prints these terms before downloading
the model, the first use in each session shows a one-line reminder, and the
help page, README, vignettes and app say the same. macrox does not bundle the
model.

## Shiny app

* Replay, Batch and Diff are combined into one **Run macro** tab (One PDF,
  Many PDFs, Compare) with a single shared macro picker.
* The Extract tab shows only the options that apply to the chosen method. With
  `local_model` it extracts from the visible page and reuses tables that were
  already detected instead of running the model again.
* A successful extraction shows a **View in Tables** button, and a drawn
  selection can be removed with an **x** button.
* Fixed: file browsers opened twice from one click.
* Fixed: the macro file picker listed no `.yml` files.
* Fixed: the extraction spinners stayed on screen after finishing.
* Fixed: Copy on the Tables tab raised an error and ended the session.
* Fixed: Undo reverted a table but left the transform in the recorded macro.
* Fixed: a failed replay jumped to the Tables tab, hiding the error.
* Fixed: the sidebar's Extract Tables button did nothing.
* Extract tab with `local_model`: tables are detected on each page you visit
  (cached per page) and shown as cards, with numbered dashed boxes drawn on the
  page image for born-digital pages. **Use** sends a table to the Index tab and
  **Area** copies its position into the Box tab.
* "Scan whole document" runs LiteParse as background processes (three at a time)
  with a progress bar, a Cancel link and clickable page chips for the pages that
  have tables. The app stays responsive while it runs. On Windows it falls back
  to one blocking page at a time.
* Fixed: the whole Extract panel re-rendered on every page change, resetting the
  method, label and other inputs to their defaults. They now persist.
* The extraction preview scrolls with a sticky header instead of paging.

## Post-extraction steps now use dplyr and tidyr

`dplyr` and `tidyr` are now imports. Each cleaning step still records itself in
the macro, but the operation is the tidyverse verb instead of hand-written code:
`rename_columns()` (`dplyr::rename`), `add_column()` (`dplyr::mutate`),
`filter_rows()` (`dplyr::filter`), `fill_down()` (`tidyr::fill`),
`split_column()` (`tidyr::separate`), `stack_tables()` (`dplyr::bind_rows`) and
`merge_tables()` (the `dplyr` joins). Behaviour changes:

* Fixed: `filter_rows()` turned a row whose condition was `NA` into a row of
  `NA`s, losing its other values. Such rows are now kept intact.
* `stack_tables()` no longer has `.fill`; missing columns are always filled with
  `NA`. Columns of clashing types now give an error that points at
  `cast_types()` instead of being silently coerced.
* `merge_tables()` replaces `all`, `all.x` and `all.y` with
  `type = c("inner", "left", "right", "full")`, and rows keep the order of the
  left table instead of being sorted by the key. `by` may be a named vector,
  `c(left_col = "right_col")`.
* `split_column()` keeps empty pieces (so `"1,,3"` splits into `1`, `""`, `3`
  instead of shifting `3` left), trims leading whitespace, and keeps the names
  you give in `into` instead of passing them through `make.names()`.
* `split_column_df()` is removed (use `split_column()` or `tidyr::separate()`).
  `clean_numbers_df()` stays.
* Expression errors from `add_column()` / `filter_rows()` now come from `dplyr`
  (for example "`w` must be size 4 or 1, not 3").

## Fixes

* `print()` of a `diff_replay()` result showed a raw list for anyone using the
  installed package, because the `print.macrox_diff` method was not registered.
* `mx_profile()` reported no tables on every page whenever tabulapdf was
  installed: it called `tabulapdf::extract_tables()` with `method = ...` (invalid
  there) and an undefined `file`, and the resulting error was swallowed.
* `validate_macro()` had the same `method = ...` problem, so it reported a false
  "table_index N but only 0 table(s)" for steps without an area. It now counts
  tables with each step's own `lattice`/`stream` method, and skips the count for
  other methods or when tabulapdf is not installed.
* The Shiny server functions no longer rely on shiny being attached.

## Removed

* The Docling engine is removed: `select_table_docling()`, `setup_docling()`
  and `close_docling()`, and `method = "docling"` in `detect_tables()` and the
  app. `local_model` matched Docling's accuracy on our test table at about 14x
  the speed and about 1/30 of the install size. Replaying a macro that still
  has a `select_table_docling` step now stops with a message; change the step
  name to `select_table_local_model` in the YAML, or re-record the step.
