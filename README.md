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

**Optional Python backends** (LiteParse for ML table structure, GLiNER2 for local NLP):

```r
setup_local_model()  # LiteParse + OCRia-nano, ~60 MB, one-time setup
setup_gliner()    # ~500 MB model, one-time setup
```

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
| `local_model` | Spanning headers and tightly spaced columns; small CPU-only ML model (about 60 MB, about 1.5 s/page). The app can detect and outline tables on each page and scan a whole document in the background |
| `llm` | Multi-level headers, irregular layouts, any provider via ellmer |


**`local_model` licence.** It runs LiteParse (Apache-2.0) with LlamaIndex's OCRia-nano model, which is not under macrox's MIT licence. The model's licence (a modified Open RAIL-M) does not allow use by anyone whose employer or affiliated entity had more than US$2 million in revenue last year or has raised more than US$2 million, unless the use is personal or for research, and it does not allow use in a competing document-parsing service at any size. macrox does not bundle the model; `setup_local_model()` downloads it and shows the terms. Read the licence (`?setup_local_model`) and contact [LlamaIndex](https://www.llamaindex.ai/contact) about commercial use. This is a summary, not legal advice.

---

## Learn more

| Vignette | Topics covered |
|---|---|
| [Getting Started](https://cathalbyrnegit.github.io/macrox/doc/macrox.html) | Full script workflow: extract → clean → validate → save → replay |
| [The Shiny App](https://cathalbyrnegit.github.io/macrox/doc/shiny-app.html) | Point-and-click extraction with screenshots: extract, clean, split columns, export a macro |
| [Extraction Methods](https://cathalbyrnegit.github.io/macrox/doc/extraction-methods.html) | bbox tuning, lattice/stream, local_model, multi-page tables, method selection guide |
| [LLM Integration](https://cathalbyrnegit.github.io/macrox/doc/llm-integration.html) | Provider setup, schemas, global config, items, GLiNER2 |
| [Macros & Testing](https://cathalbyrnegit.github.io/macrox/doc/macros-and-testing.html) | Parameterised macros, batch replay, diff, CI snapshot testing |

