# CLAUDE.md

## Project Overview

Perusall Writing Analysis Dashboard — an R Shiny web application that analyzes student writing complexity and progression over time using Perusall annotation CSV exports. It automatically anonymizes student data and provides readability metrics, statistical tests, and interactive visualizations.

## Architecture

**Single-file Shiny app** (`app.R`, ~808 lines) containing:
- **Lines 1-7**: Package imports
- **Lines 10-25**: `anonymize_students()` — maps Student IDs to anonymous identifiers, removes names
- **Lines 28-76**: `calculate_readability()` — computes Flesch-Kincaid Grade Level, Reading Ease, avg word/sentence length
- **Lines 78-267**: `ui` — shinydashboard UI definition (4 tabs: Upload, Overview, Student Analysis, Statistical Tests)
- **Lines 269-806**: `server()` — reactive data pipeline and 20+ output renderers
- **Line 808**: `shinyApp(ui, server)`

**Reactive data flow:**
```
CSV upload → perusall_data (anonymize) → analyzed_data (readability) → filtered_data (filters/exclusions) → outputs
```

## Running the App

```r
# Install dependencies (one-time)
install.packages(c("shiny", "shinydashboard", "tidyverse", "DT", "plotly", "lubridate", "digest"))

# Run
shiny::runApp("app.R")
```

Requires R >= 4.0.0.

## Dependencies

| Package | Purpose |
|---------|---------|
| shiny | Web application framework |
| shinydashboard | Dashboard layout/theming |
| tidyverse | Data manipulation (dplyr, ggplot2, stringr, purrr) |
| DT | Interactive DataTables |
| plotly | Interactive visualizations |
| lubridate | Date/time parsing |
| digest | Cryptographic hashing (imported but not actively used) |

## Testing

There is no test suite. The project has no `tests/` directory, no test framework, and no CI/CD configuration.

When making changes, manually verify by:
1. Running `shiny::runApp("app.R")` to confirm the app launches without errors
2. Uploading a CSV with the expected columns to test the data pipeline
3. Checking that all 4 tabs render correctly

## Expected Input Data Format

CSV files from Perusall with these required columns:
- `Student.ID`, `First.name`, `Last.name`, `Document`, `Comment.text`, `Word.count`, `Created`, `Score`
- Optional: `Last.edited`

Timestamps must be parseable by `lubridate::ymd_hms()`.

## Code Conventions

- **Naming**: Functions use `snake_case` (e.g., `anonymize_students`, `calculate_readability`)
- **Data columns**: Use dot-separated names matching Perusall CSV format (e.g., `Student.ID`, `Comment.text`, `Word.count`)
- **Computed columns**: Use `snake_case` (e.g., `grade_level`, `reading_ease`, `annotation_order`)
- **Shiny inputs/outputs**: Follow standard Shiny `input$name` / `output$name` conventions
- **Visualization**: plotly for interactive plots, ggplot2 for static/statistical plots
- **Error handling**: `req()` for reactive guards, `tryCatch` for computation errors
- **Privacy**: All data anonymization happens immediately on upload before any processing

## Key Implementation Details

- Data lives only in session memory (no persistence, no database)
- Anonymization is non-reversible within the app — original IDs are dropped
- Readability calculation uses a simplified syllable counter (not a full NLP approach)
- The `digest` package is imported but not currently used in any function
- `Course` and `Assignment` columns are both set to the `Document` field value (line 301-302)
- Progress bars are shown during readability calculation (line 315-319)

## Common Modification Points

- **Adding new readability metrics**: Extend `calculate_readability()` (lines 28-76) and add corresponding columns in `analyzed_data` reactive (lines 310-333)
- **Adding new visualizations**: Add `renderPlotly`/`renderPlot` in server and matching `plotlyOutput`/`plotOutput` in the UI tab items
- **Changing anonymization logic**: Modify `anonymize_students()` (lines 10-25)
- **Adding new sidebar filters**: Add inputs in `dashboardSidebar` (lines 81-116) and filter logic in `filtered_data` reactive (lines 351-381)
- **Adding new tabs**: Add `menuItem` in sidebar, add `tabItem` in `dashboardBody`
