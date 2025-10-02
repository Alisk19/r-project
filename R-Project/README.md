# Student Performance Analysis — R Shiny

Run a Shiny dashboard equivalent of the Python Streamlit app with enhanced features.

## Quick Start
1. Install R (and optionally RStudio)
2. Install packages:
   ```r
   source("requirements.R")
   ```
3. Launch the app:
   ```r
   shiny::runApp(".")
   ```
4. Upload a CSV/Excel file or try `data/sample_student_data.csv`.

## Features
- File upload (CSV/Excel), data validation/cleaning
- Pass/Fail analysis with threshold
- Subject-wise statistics (mean/min/max/sd)
- Top performers (configurable N)
- Grade distribution (A–F)
- Weak students identification
- Correlation heatmap
- Trend analysis
- Interactive tables (DT) and plots (plotly)
- Exports: Excel (openxlsx) and HTML report (rmarkdown)

## Project Structure
- `app.R`: Main Shiny app (UI/server)
- `global.R`: Packages, globals, helpers
- `analysis_module.R`: Data processing functions
- `visualization_module.R`: Plot helpers
- `report_module.R`: Export helpers
- `www/`: CSS/JS assets
- `data/`: Sample dataset

## Deployment
- shinyapps.io: Use `rsconnect` from RStudio to deploy
- Docker: Create a Dockerfile with rocker/shiny base and copy this project
- RStudio Connect: Push as an R content bundle

## Notes
- Large datasets (10k+ rows) supported via data.table and caching
- Ensure Excel files are not macro-enabled


