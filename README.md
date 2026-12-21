# macrox

> Record and replay PDF table extraction workflows — like an Excel macro for PDFs.

**Documentation:** <https://cathalbyrnegit.github.io/macrox/>

You open a PDF, pull out the tables you need, clean them up — and the package silently records every step. Save the recording as a YAML macro. Next time the same report lands, one line replays everything and hands you clean data frames.

Works with any domain: government statistics, financial reports, health data, planning documents. No domain logic is baked in.

---

## Installation

```r
remotes::install_github("cathalbyrnegit/macrox")

# Recommended
install.packages(c("magick", "ellmer", "validate", "shinyAce", "shinyFiles"))
```

**Local table extraction in R** uses ONNX Runtime directly. No Python or Go setup is needed.

```r
install.packages("pdftools")
remotes::install_github("CathalByrneGit/ocrformulas")
macrox::setup_local_model()
```

GLiNER2 field extraction is separate and still requires Python if explicitly selected.

---

## Quick start

```r
library(macrox)

sess <- mx_session("report_2024.pdf")

sess |> detect_tables(pages = 1:20)

area <- sess |> locate_area(page = 8)
sess |> select_table("monthly", page = 8, area = area, method = "bbox")
sess |> rename_columns("monthly", c(Month = "month", Total = "total"))
sess |> cast_types("monthly", c(total = "integer"))
sess |> filter_rows("monthly", exclude_where = "month == 'Total'")

sess |> save_macro("my_report")

# Next year — one line
mx_replay("report_2025.pdf", macro = "my_report")
```

---

## Usage modes

| Mode | How |
|---|---|
| **Standalone app** | `mx_app()` — full GUI, no code needed |
| **Script API** | Build interactively, save as YAML macro, replay automatically |
| **Shiny module** | `macrox_ui()` / `macrox_server()` — embed in any existing app |

---

## Five extraction engines

| Engine | Best for |
|---|---|
| `bbox` | Messy PDFs, charts on same page, no Java needed |
| `lattice` / `stream` | Clean PDFs with grid lines or aligned columns (needs Java) |
| `local_model` | Offline R extraction with Pleias table structure and English PaddleOCR fallback for scans |
| `llm` | Multi-level headers, irregular layouts, any provider via ellmer |


Older macros specifying `pleias` or `liteparse` use the R reader with a warning. Check table indices and headers before re-saving. No model files are downloaded during replay.

---

## Learn more

| Vignette | Topics covered |
|---|---|
| [Getting Started](https://cathalbyrnegit.github.io/macrox/doc/macrox.html) | Full script workflow: extract → clean → validate → save → replay |
| [The Shiny App](https://cathalbyrnegit.github.io/macrox/doc/shiny-app.html) | Point-and-click extraction with screenshots: extract, clean, split columns, export a macro |
| [Extraction Methods](https://cathalbyrnegit.github.io/macrox/doc/extraction-methods.html) | bbox tuning, lattice/stream, local_model, multi-page tables, method selection guide |
| [LLM Integration](https://cathalbyrnegit.github.io/macrox/doc/llm-integration.html) | Provider setup, schemas, global config, items, GLiNER2 |
| [Macros & Testing](https://cathalbyrnegit.github.io/macrox/doc/macros-and-testing.html) | Parameterised macros, batch replay, diff, CI snapshot testing |

