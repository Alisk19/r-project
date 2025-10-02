## visualization_module.R — plotting utilities (ggplot2/plotly)

# Pass/Fail pie chart
viz_pass_fail_pie <- function(df) {
  if (!"Status" %in% names(df)) return(NULL)
  counts <- as.data.frame(dplyr::count(df, Status))
  names(counts) <- c("Status","n")
  plt <- ggplot2::ggplot(counts, ggplot2::aes(x = "", y = n, fill = Status)) +
    ggplot2::geom_col(width = 1, color = "white") +
    ggplot2::coord_polar(theta = "y") +
    ggplot2::theme_void() +
    ggplot2::labs(fill = "Status")
  plotly::ggplotly(plt, tooltip = "none") %>%
    plotly::config(displayModeBar = FALSE)
}

# Grade distribution bar plot
viz_grade_distribution <- function(grade_df) {
  if (!all(c("Grade","Count") %in% names(grade_df))) return(NULL)
  # enforce alphabetical left-to-right ordering (A..Z)
  grade_df$Grade <- factor(as.character(grade_df$Grade), levels = sort(unique(as.character(grade_df$Grade))))
  plt <- ggplot2::ggplot(grade_df, ggplot2::aes(x = Grade, y = Count, fill = Grade)) +
    ggplot2::geom_col() +
    ggplot2::theme_minimal() +
    ggplot2::labs(x = "Grade", y = "Count")
  plotly::ggplotly(plt, tooltip = "none") %>%
    plotly::config(displayModeBar = FALSE)
}

# Student comparison side-by-side bar chart for selected subjects
viz_student_comparison <- function(df, roll_values, subjects) {
  # Better error handling
  if (is.null(df) || is.null(subjects) || is.null(roll_values)) {
    return(plotly::plot_ly() %>% plotly::add_annotations(
      text = "Please select subjects and students to compare",
      x = 0.5, y = 0.5, showarrow = FALSE, font = list(size = 16)
    ))
  }
  
  if (length(subjects) == 0 || length(roll_values) == 0) {
    return(plotly::plot_ly() %>% plotly::add_annotations(
      text = "Please select subjects and students to compare",
      x = 0.5, y = 0.5, showarrow = FALSE, font = list(size = 16)
    ))
  }
  
  roll_col <- grep("^(roll|id)$", names(df), ignore.case = TRUE, value = TRUE)
  if (length(roll_col) == 0) {
    return(plotly::plot_ly() %>% plotly::add_annotations(
      text = "No roll/ID column found in data",
      x = 0.5, y = 0.5, showarrow = FALSE, font = list(size = 16)
    ))
  }
  
  # Filter data and check if any data remains
  sub <- df[df[[roll_col[1]]] %in% roll_values, c(roll_col[1], subjects), drop = FALSE]
  if (nrow(sub) == 0) {
    return(plotly::plot_ly() %>% plotly::add_annotations(
      text = "No data found for selected students",
      x = 0.5, y = 0.5, showarrow = FALSE, font = list(size = 16)
    ))
  }
  
  # Convert to long format
  long <- tidyr::pivot_longer(sub, cols = dplyr::all_of(subjects), names_to = "Subject", values_to = "Score")
  
  # Remove any rows with missing values
  long <- long[complete.cases(long), ]
  if (nrow(long) == 0) {
    return(plotly::plot_ly() %>% plotly::add_annotations(
      text = "No valid data points for comparison",
      x = 0.5, y = 0.5, showarrow = FALSE, font = list(size = 16)
    ))
  }
  
  # Create custom colors for each student
  unique_students <- unique(long[[roll_col[1]]])
  student_colors <- rainbow(length(unique_students))
  names(student_colors) <- unique_students
  
  plt <- ggplot2::ggplot(long, ggplot2::aes(x = Subject, y = Score, fill = .data[[roll_col[1]]])) +
    ggplot2::geom_col(position = "dodge") +
    ggplot2::theme_minimal() +
    ggplot2::labs(fill = "Student", x = "Subject", y = "Score") +
    ggplot2::scale_fill_manual(values = student_colors) +
    ggplot2::theme(legend.position = "bottom",
                   legend.title = ggplot2::element_text(size = 12, face = "bold"),
                   legend.text = ggplot2::element_text(size = 10),
                   axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
  
  plotly::ggplotly(plt, tooltip = "none") %>%
    plotly::config(displayModeBar = FALSE) %>%
    plotly::layout(legend = list(orientation = "h", x = 0, y = -0.2))
}

# Correlation heatmap (corrplot rendered to plotly image proxy via heatmaply)
viz_correlation_heatmap <- function(cor_mat) {
  if (is.null(cor_mat) || any(is.na(dim(cor_mat)))) return(NULL)
  heatmaply::heatmaply(cor_mat, xlab = "", ylab = "", colors = viridisLite::viridis, k_col = 1, k_row = 1)
}

# Trend analysis line graph: requires a date column and one subject
viz_trend_line <- function(df, date_col, subject) {
  if (!all(c(date_col, subject) %in% names(df))) return(NULL)
  plt <- ggplot2::ggplot(df, ggplot2::aes(x = .data[[date_col]], y = .data[[subject]])) +
    ggplot2::geom_line(color = "#2c7be5") +
    ggplot2::theme_minimal() +
    ggplot2::labs(x = date_col, y = subject)
  plotly::ggplotly(plt, tooltip = "none") %>%
    plotly::config(displayModeBar = FALSE)
}

# --- Streamlit parity visualizations ---

# Histogram for multiple subjects
## removed histogram per request

# Bar/Line for comparison between selected rows
viz_compare_bar <- function(df_rows) {
  if (nrow(df_rows) == 0) return(NULL)
  long <- tibble::rownames_to_column(as.data.frame(t(df_rows)), "Subject")
  long <- tidyr::pivot_longer(long, cols = -Subject, names_to = "Row", values_to = "Value")
  
  # Create custom colors for each student
  student_colors <- rainbow(length(unique(long$Row)))
  names(student_colors) <- unique(long$Row)
  
  plt <- ggplot2::ggplot(long, ggplot2::aes(x = Subject, y = Value, fill = Row)) +
    ggplot2::geom_col(position = "dodge") +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                   legend.position = "bottom",
                   legend.title = ggplot2::element_text(size = 12, face = "bold"),
                   legend.text = ggplot2::element_text(size = 10)) +
    ggplot2::scale_fill_manual(values = student_colors) +
    ggplot2::labs(fill = "Student")
  
  plotly::ggplotly(plt, tooltip = "none") %>%
    plotly::config(displayModeBar = FALSE) %>%
    plotly::layout(legend = list(orientation = "h", x = 0, y = -0.2))
}

viz_compare_line <- function(df_rows) {
  if (nrow(df_rows) == 0) return(NULL)
  long <- tibble::rownames_to_column(as.data.frame(t(df_rows)), "Subject")
  long <- tidyr::pivot_longer(long, cols = -Subject, names_to = "Row", values_to = "Value")
  
  # Create custom colors for each student
  student_colors <- rainbow(length(unique(long$Row)))
  names(student_colors) <- unique(long$Row)
  
  plt <- ggplot2::ggplot(long, ggplot2::aes(x = Subject, y = Value, color = Row, group = Row)) +
    ggplot2::geom_line(size = 2) + 
    ggplot2::geom_point(size = 3) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                   legend.position = "bottom",
                   legend.title = ggplot2::element_text(size = 12, face = "bold"),
                   legend.text = ggplot2::element_text(size = 10)) +
    ggplot2::scale_color_manual(values = student_colors) +
    ggplot2::labs(color = "Student")
  
  plotly::ggplotly(plt, tooltip = "none") %>%
    plotly::config(displayModeBar = FALSE) %>%
    plotly::layout(legend = list(orientation = "h", x = 0, y = -0.2))
}

## removed box plot per request

viz_pie <- function(df, column) {
  if (!column %in% names(df)) return(NULL)
  counts <- as.data.frame(dplyr::count(df, .data[[column]]))
  names(counts) <- c("Label","Count")
  plt <- ggplot2::ggplot(counts, ggplot2::aes(x = "", y = Count, fill = Label)) +
    ggplot2::geom_col(width = 1, color = "white") + ggplot2::coord_polar(theta = "y") + ggplot2::theme_void()
  plotly::ggplotly(plt, tooltip = "none") %>%
    plotly::config(displayModeBar = FALSE)
}


