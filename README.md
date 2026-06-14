# Data Wrangling Studio

> An interactive **R Shiny** app that turns data cleaning, exploration, and visualization into a no-code, point-and-click workflow — with a full **undo / redo history** over every step.

![R](https://img.shields.io/badge/R-4.5-276DC3?logo=r&logoColor=white)
![Shiny](https://img.shields.io/badge/Shiny-App-1881C2?logo=rstudio&logoColor=white)
![License: MIT](https://img.shields.io/badge/License-MIT-green.svg)

Upload a CSV (or pull one from a URL, or pick a built-in dataset), then reshape it
through a guided sidebar: select and rename columns, build calculated columns from
formulas, filter and de-duplicate, flag or drop outliers, sort, summarize by group,
and chart the result — all without writing a line of code. Every transformation is
pushed onto a history stack, so any operation can be undone, redone, or reset.

## Demo

▶ **[Watch the 5-minute video walkthrough](https://youtu.be/DVKbkJ-hrOg)**

<!-- Screenshots: drop PNGs into the screenshots/ folder with these names to populate the gallery. -->
| Data Health check | Interactive wrangling |
| :---: | :---: |
| ![Data health dashboard](screenshots/health.png) | ![Data preview and filtering](screenshots/preview.png) |
| **Built-in visualizations** | **Outlier analysis** |
| ![Visualization tab](screenshots/visualize.png) | ![Outlier analysis](screenshots/outliers.png) |

## Features

| Stage | What you can do |
| :-- | :-- |
| **Import** | Upload a CSV, import from a URL, or load a built-in dataset (`mtcars`, `iris`, `airquality`, …). Configurable header and delimiter. |
| **Column ops** | Select a subset of columns, rename them, and create calculated columns from formulas (e.g. `weight / height^2`). |
| **Filter & clean** | Numeric range sliders, categorical multi-select, IQR-based outlier detection (flag or remove), drop-NA, and de-duplication. |
| **Sort** | Ascending / descending on any column. |
| **Visualize** | 8 chart types — histogram, density, box, violin, scatter, bar, line, and a correlation heatmap — with optional color grouping. |
| **Summarize** | Grouped summary statistics (mean, median, sum, count, sd, min, max) with an auto-generated chart. |
| **History** | Undo, redo, and reset across the entire chain of transformations. |
| **Export** | Download the wrangled dataset as a timestamped CSV. |

The app is organized into five tabs — **Data Health**, **Data Preview**, **Visualization**,
**Summary**, and **Outlier Analysis** — that update live as you wrangle.

## Engineering highlights

- **Undo/redo state machine.** A history stack of data snapshots with a moving
  pointer lets the user step backward and forward through every transformation.
  Making a new edit after an undo correctly truncates the now-orphaned "future"
  states, just like a real editor.
- **Fully data-driven UI.** Controls are generated with `renderUI` from the
  *current* data — numeric vs. categorical columns are detected at runtime, so the
  app works on any dataset the user brings, not a hard-coded schema.
- **Graceful failure.** File reads, URL imports, and user-supplied formula
  expressions are wrapped in `tryCatch` and surfaced as non-blocking notifications
  instead of crashing the session.
- **Single source of truth for "original" data.** The Data Health tab and the
  "show original" preview read the first snapshot in the history stack, so they
  stay correct no matter which import path (file / URL / example) was used.

## Tech stack

`R` · `Shiny` · `dplyr` · `tidyr` · `ggplot2` · `DT` · `shinythemes` · `shinyjs`

## Running it locally

You need R (≥ 4.0). Install the dependencies once:

```r
install.packages(c("shiny", "DT", "dplyr", "ggplot2", "tidyr",
                   "tibble", "shinythemes", "shinyjs"))
```

Then launch the app from this directory:

```r
shiny::runApp()
```

or open `app.R` in RStudio and click **Run App**.

## Project structure

```
data-wrangling-studio/
├── app.R          # the entire Shiny application (UI + server)
├── screenshots/   # images used in this README
├── LICENSE
└── README.md
```

## Author

**Ruijie Ma** — built as a from-scratch capstone project to explore reactive
programming and interactive data tooling in R.
