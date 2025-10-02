## app.R — main Shiny app
source("global.R", local = TRUE)
source("analysis_module.R", local = TRUE)
source("visualization_module.R", local = TRUE)
source("report_module.R", local = TRUE)

ui <- shiny::fluidPage(
  shiny::tags$head(
    shiny::tags$link(rel = "stylesheet", type = "text/css", href = paste0("styles.css?v=", as.numeric(Sys.time()))),
    shiny::tags$script(src = "script.js")
  ),
  shiny::uiOutput("themed_container")
)

server <- function(input, output, session) {
  theme_reactive <- shiny::reactiveVal(FALSE)

  # Data upload and cleaning
  sample_requested <- shiny::reactiveVal(FALSE)
  shiny::observeEvent(input$load_sample, { sample_requested(TRUE) })
  raw_df <- shiny::reactive({
    if (isTRUE(sample_requested())) {
      path <- file.path("data", "sample_student_data.csv")
      return(with_progress("Loading sample data...", load_and_clean_data(path)))
    }
    inFile <- input$file
    if (is.null(inFile)) return(NULL)
    with_progress("Reading data...", load_and_clean_data(inFile$datapath))
  })

  subject_choices <- shiny::reactive({ detect_subject_columns(raw_df()) })

  output$subject_selector <- shiny::renderUI({
    shiny::req(raw_df())
    shinyWidgets::pickerInput("subjects", "Subjects", choices = subject_choices(), multiple = TRUE, options = list(`actions-box` = TRUE))
  })

  # Roll selector for comparison
  output$roll_selector <- shiny::renderUI({
    df <- raw_df(); if (is.null(df)) return(NULL)
    # broaden detection of student identifier column
    roll_col <- grep("(roll|reg|admi|enrol|id|student|sid)$|^(roll|reg|admi|enrol|id|student|sid)", names(df), ignore.case = TRUE, value = TRUE)
    if (length(roll_col) == 0) {
      # fallback: first non-numeric column
      non_num <- names(df)[!vapply(df, is.numeric, logical(1))]
      if (length(non_num) == 0) return(NULL)
      roll_col <- non_num[1]
    } else {
      roll_col <- roll_col[1]
    }
    shinyWidgets::pickerInput("rolls", "Compare Rolls", choices = unique(df[[roll_col]]), multiple = TRUE)
  })

  analyzed <- shiny::reactive({
    df <- raw_df(); subs <- input$subjects; thr <- input$threshold
    if (is.null(df) || is.null(subs) || length(subs) == 0) return(NULL)
    calculate_pass_fail(df, subs, thr)
  })

  # Overview
  output$pass_fail_plot <- plotly::renderPlotly({ viz_pass_fail_pie(shiny::req(analyzed())) })
  output$stats_table <- DT::renderDataTable({
    df <- shiny::req(raw_df()); subs <- shiny::req(input$subjects)
    DT::datatable(subject_statistics(df, subs), options = list(pageLength = 10), rownames = FALSE)
  })

  # Distribution
  grades_df <- shiny::reactive({
    df <- shiny::req(raw_df()); subs <- shiny::req(input$subjects)
    grade_distribution(df, subs)
  })
  output$grade_plot <- plotly::renderPlotly({ viz_grade_distribution(shiny::req(grades_df())) })
  output$grades_table <- DT::renderDataTable({ DT::datatable(shiny::req(grades_df()), options = list(pageLength = 10), rownames = FALSE) })

  # Top performers
  output$top_table <- DT::renderDataTable({
    df <- shiny::req(raw_df()); subs <- shiny::req(input$subjects)
    DT::datatable(top_performers(df, subs, input$top_n), options = list(pageLength = 10), rownames = FALSE)
  })

  # Comparison
  output$compare_plot <- plotly::renderPlotly({
    df <- raw_df()
    subs <- input$subjects
    rolls <- input$rolls
    
    if (is.null(df) || is.null(subs) || length(subs) == 0 || is.null(rolls) || length(rolls) == 0) {
      return(plotly::plot_ly() %>% plotly::add_annotations(
        text = "Please select subjects and students to compare",
        x = 0.5, y = 0.5, showarrow = FALSE, font = list(size = 16)
      ))
    }
    
    viz_student_comparison(df, rolls, subs)
  })

  # Correlation
  # removed correlation output per request

  # Trend
  # removed trend controls and plot per request

  # Data table
  output$data_table <- DT::renderDataTable({ DT::datatable(shiny::req(raw_df()), options = list(scrollX = TRUE, pageLength = 20)) })

  # Streamlit parity charts
  # histogram removed per request
  output$bar_plot <- plotly::renderPlotly({
    df <- shiny::req(raw_df()); subs <- shiny::req(input$subjects)
    rows <- input$rolls
    if (is.null(rows) || length(rows) < 1) return(NULL)
    roll_col <- grep("^(roll|id)$", names(df), ignore.case = TRUE, value = TRUE)
    if (!length(roll_col)) return(NULL)
    df_rows <- df[df[[roll_col[1]]] %in% rows, subs, drop = FALSE]
    viz_compare_bar(df_rows)
  })
  output$line_plot <- plotly::renderPlotly({
    df <- shiny::req(raw_df()); subs <- shiny::req(input$subjects)
    rows <- input$rolls
    if (is.null(rows) || length(rows) < 1) return(NULL)
    roll_col <- grep("^(roll|id)$", names(df), ignore.case = TRUE, value = TRUE)
    if (!length(roll_col)) return(NULL)
    df_rows <- df[df[[roll_col[1]]] %in% rows, subs, drop = FALSE]
    viz_compare_line(df_rows)
  })
  # box plot removed per request

  # Downloads
  output$download_excel <- shiny::downloadHandler(
    filename = function() paste0("student_analysis_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx"),
    content = function(file) {
      df <- shiny::req(raw_df()); subs <- shiny::req(input$subjects)
      sheets <- list(
        Statistics = subject_statistics(df, subs),
        Top = top_performers(df, subs, input$top_n),
        Grades = grade_distribution(df, subs)
      )
      export_excel(file, sheets)
    }
  )

  # download_report removed per request

  # Themed container wrapping the dashboard
  output$themed_container <- shiny::renderUI({
    cls <- get_theme_class(theme_reactive())
    shiny::div(class = cls,
      shinydashboard::dashboardPage(
        header = shinydashboard::dashboardHeader(title = "Result Analyzer"),
        sidebar = shinydashboard::dashboardSidebar(
          NULL,
          shiny::div(class = "sidebar-section",
            shiny::strong("Data"),
            shiny::fileInput("file", "Upload CSV/Excel", accept = c('.csv','.xls','.xlsx'))
          ),
          shiny::div(class = "sidebar-section",
            shiny::strong("Subject Selection"),
            shiny::uiOutput("subject_selector")
          ),
          shiny::div(class = "sidebar-section",
            shiny::strong("Pass threshold"),
            shiny::sliderInput("threshold", "Pass threshold", min = 0, max = 100, value = DEFAULT_PASS_THRESHOLD, step = 1)
          ),
          shiny::div(class = "sidebar-section",
            shiny::strong("Top N performers"),
            shiny::numericInput("top_n", "Top N performers", value = DEFAULT_TOP_N, min = 1, step = 1)
          ),
          shiny::div(class = "sidebar-section",
            shiny::strong("Student Selection"),
            shiny::uiOutput("roll_selector")
          ),
          shiny::div(class = "sidebar-section",
            shiny::strong("Exports"),
            shiny::downloadButton("download_excel", "Download Excel", class = "btn-success btn-block")
          )
        ),
        body = shinydashboard::dashboardBody(
          shiny::div(id = "app-container",
            shiny::tabsetPanel(id = "tabs",
              shiny::tabPanel("Overview",
                shiny::conditionalPanel(
                  condition = "!input.file",
                  shiny::wellPanel(
                    shiny::h4("Welcome!"),
                    shiny::p("Upload your CSV/Excel file to explore the dashboard."),
                    shiny::p("Then choose subjects from the list to enable all analyses.")
                  )
                ),
                shiny::fluidRow(
                  shiny::column(12,
                    shinydashboard::box(width = 12, title = "Subject statistics", status = "primary", solidHeader = TRUE,
                      DT::dataTableOutput("stats_table")
                    )
                  )
                )
              ),
              shiny::tabPanel("Data",
                shinydashboard::box(width = 12, title = "Raw data", status = "primary", solidHeader = TRUE,
                  DT::dataTableOutput("data_table")
                )
              ),
              shiny::tabPanel("Distribution",
                shinydashboard::box(width = 12, title = "Grade distribution", status = "primary", solidHeader = TRUE,
                  plotly::plotlyOutput("grade_plot", height = "380px")
                ),
                shinydashboard::box(width = 12, title = "Counts", status = "info",
                  DT::dataTableOutput("grades_table")
                )
              ),
              shiny::tabPanel("Visualization",
                shinydashboard::box(width = 12, title = "Bar / Line", status = "info",
                  plotly::plotlyOutput("bar_plot", height = "320px"),
                  plotly::plotlyOutput("line_plot", height = "320px")
                )
              ),
              shiny::tabPanel("Top Performers",
                shinydashboard::box(width = 12, title = "Top students", status = "primary", solidHeader = TRUE,
                  DT::dataTableOutput("top_table")
                )
              ),
              shiny::tabPanel("Comparison",
                shinydashboard::box(width = 12, title = "Student comparison", status = "primary", solidHeader = TRUE,
                  plotly::plotlyOutput("compare_plot", height = "420px")
                )
              ),
              NULL
            )
          )
        ),
        title = NULL, skin = "blue"
      )
    )
  })
}

shiny::shinyApp(ui, server)


