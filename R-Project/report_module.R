## report_module.R — export utilities (rmarkdown/openxlsx)

#' Write analysis tables to an Excel workbook
export_excel <- function(path, sheets_named_list) {
  wb <- openxlsx::createWorkbook()
  for (nm in names(sheets_named_list)) {
    openxlsx::addWorksheet(wb, nm)
    openxlsx::writeData(wb, nm, sheets_named_list[[nm]])
  }
  openxlsx::saveWorkbook(wb, file = path, overwrite = TRUE)
  invisible(path)
}

#' Render a simple rmarkdown report with embedded tables and plots
#' @param rmd_out output HTML/PDF path
#' @param data_list list of objects available to Rmd (tables, paths to images)
export_report <- function(rmd_out, data_list) {
  tmprmd <- tempfile(fileext = ".Rmd")
  rmd <- c(
    "---",
    "title: 'Student Performance Report'",
    "output: html_document",
    "params:",
    "  has_plots: true",
    "---",
    "\n",
    "## Summary",
    "\n",
    "```{r, echo=FALSE}",
    "library(flextable)",
    "if (!is.null(params$stats)) flextable::flextable(params$stats)",
    "```",
    "\n",
    "## Top Performers",
    "\n",
    "```{r, echo=FALSE}",
    "if (!is.null(params$top)) flextable::flextable(params$top)",
    "```",
    "\n",
    "## Grade Distribution",
    "\n",
    "```{r, echo=FALSE}",
    "if (!is.null(params$grades)) flextable::flextable(params$grades)",
    "```"
  )
  writeLines(rmd, tmprmd)
  rmarkdown::render(tmprmd, output_file = rmd_out, params = data_list, quiet = TRUE, envir = new.env())
  invisible(rmd_out)
}

report_api <- list(
  export_excel = export_excel,
  export_report = export_report
)


