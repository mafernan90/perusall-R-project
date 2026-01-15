library(shiny)
library(shinydashboard)
library(tidyverse)
library(DT)
library(plotly)
library(lubridate)
library(digest)

# Function to anonymize student data
anonymize_students <- function(data) {
  # Create a mapping of Student ID to Anonymous ID
  unique_students <- unique(data$Student.ID)
  
  anonymous_mapping <- tibble(
    Student.ID = unique_students,
    Anonymous.ID = paste0("Student_", sprintf("%03d", 1:length(unique_students)))
  )
  
  # Join and remove identifying information
  data %>%
    left_join(anonymous_mapping, by = "Student.ID") %>%
    select(-First.name, -Last.name, -Student.ID) %>%
    rename(Student.ID = Anonymous.ID) %>%
    mutate(full_name = Student.ID)  # Use anonymous ID as "full name"
}

# Function to calculate readability metrics
calculate_readability <- function(text) {
  if(is.na(text) || nchar(text) < 10) {
    return(list(grade_level = NA, reading_ease = NA, 
                avg_word_length = NA, avg_sentence_length = NA))
  }
  
  tryCatch({
    # Basic text statistics
    words <- str_split(text, "\\s+")[[1]]
    sentences <- str_split(text, "[.!?]+")[[1]]
    
    # Syllable counting (simplified)
    count_syllables <- function(word) {
      word <- tolower(word)
      word <- gsub("[^a-z]", "", word)
      if(nchar(word) <= 3) return(1)
      
      syllables <- str_count(word, "[aeiouy]+")
      if(str_detect(word, "e$")) syllables <- syllables - 1
      max(syllables, 1)
    }
    
    total_words <- length(words)
    total_sentences <- max(length(sentences[sentences != ""]), 1)
    total_syllables <- sum(sapply(words, count_syllables))
    
    # Flesch-Kincaid Grade Level
    grade_level <- 0.39 * (total_words / total_sentences) + 
      11.8 * (total_syllables / total_words) - 15.59
    
    # Flesch Reading Ease
    reading_ease <- 206.835 - 1.015 * (total_words / total_sentences) - 
      84.6 * (total_syllables / total_words)
    
    # Additional metrics
    avg_word_length <- mean(nchar(words))
    avg_sentence_length <- total_words / total_sentences
    
    return(list(
      grade_level = round(grade_level, 2),
      reading_ease = round(reading_ease, 2),
      avg_word_length = round(avg_word_length, 2),
      avg_sentence_length = round(avg_sentence_length, 2)
    ))
  }, error = function(e) {
    return(list(grade_level = NA, reading_ease = NA, 
                avg_word_length = NA, avg_sentence_length = NA))
  })
}

ui <- dashboardPage(
  dashboardHeader(title = "UST Perusall Writing Analysis"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Upload Data", tabName = "upload", icon = icon("upload")),
      menuItem("Course Overview", tabName = "overview", icon = icon("chart-line")),
      menuItem("Student Analysis", tabName = "student", icon = icon("user")),
      menuItem("Statistical Tests", tabName = "stats", icon = icon("calculator"))
    ),
    
    hr(),
    
    conditionalPanel(
      condition = "output.data_loaded",
      selectInput("course_filter", "Filter by Course/Document:", choices = NULL),
      selectInput("assignment_filter", "Filter by Assignment:", choices = NULL),
      selectInput("student_filter", "Filter by Student:", choices = NULL),
      checkboxInput("show_all_students", "Show All Students", value = TRUE),
      
      hr(),
      
      h4("Exclude Users"),
      textAreaInput("exclude_users", 
                    "Enter Anonymous IDs to exclude (one per line):",
                    placeholder = "Student_001\nStudent_005\nStudent_023",
                    rows = 4),
      helpText("Tip: Upload data first, check the Student Analysis tab to see anonymous IDs, then enter IDs here to exclude instructors or TAs"),
      actionButton("clear_exclusions", "Clear Exclusions", class = "btn-warning btn-sm")
    ),
    
    hr(),
    
    conditionalPanel(
      condition = "output.data_loaded",
      downloadButton("download_anonymized", "Download Anonymized Data"),
      downloadButton("download_report", "Download Analysis Report")
    )
  ),
  
  dashboardBody(
    tabItems(
      # Upload Tab
      tabItem(tabName = "upload",
              fluidRow(
                box(
                  title = "Upload Perusall CSV Export",
                  width = 12,
                  fileInput("perusall_csv", "Choose CSV File(s)",
                            accept = c("text/csv", ".csv"),
                            multiple = TRUE),
                  helpText("Upload one or more CSV files exported from Perusall. Student names will be automatically anonymized."),
                  checkboxInput("combine_files", "Combine multiple files into single analysis", value = TRUE),
                  hr(),
                  verbatimTextOutput("upload_summary")
                )
              ),
              fluidRow(
                box(
                  title = "Data Privacy Notice",
                  width = 12,
                  status = "warning",
                  solidHeader = TRUE,
                  HTML("<p><strong>Privacy Protection Enabled:</strong></p>
                 <ul>
                   <li>All student first and last names are automatically removed</li>
                   <li>Students are assigned anonymous IDs (e.g., Student_001, Student_002)</li>
                   <li>Original Student IDs are replaced with anonymous identifiers</li>
                   <li>Annotation content and metadata are preserved for analysis</li>
                 </ul>
                 <p><em>No identifying information will appear in visualizations or exported reports.</em></p>")
                )
              ),
              conditionalPanel(
                condition = "output.data_loaded && input.exclude_users != ''",
                fluidRow(
                  box(
                    title = "Exclusion Summary",
                    width = 12,
                    status = "info",
                    solidHeader = FALSE,
                    verbatimTextOutput("exclusion_info")
                  )
                )
              )
      ),
      
      # Overview Tab
      tabItem(tabName = "overview",
              fluidRow(
                valueBoxOutput("total_annotations"),
                valueBoxOutput("avg_grade_level"),
                valueBoxOutput("total_students")
              ),
              fluidRow(
                box(
                  title = "Writing Complexity Trend Over Time",
                  width = 12,
                  plotlyOutput("complexity_timeline", height = 400)
                )
              ),
              fluidRow(
                box(
                  title = "Grade Level Distribution",
                  width = 6,
                  plotlyOutput("grade_level_dist")
                ),
                box(
                  title = "Reading Ease Distribution",
                  width = 6,
                  plotlyOutput("reading_ease_dist")
                )
              ),
              fluidRow(
                box(
                  title = "Annotations by Assignment",
                  width = 12,
                  plotlyOutput("document_breakdown")
                )
              )
      ),
      
      # Student Analysis Tab
      tabItem(tabName = "student",
              fluidRow(
                box(
                  title = "User Activity Summary - Find IDs to Exclude",
                  width = 12,
                  collapsible = TRUE,
                  collapsed = TRUE,
                  DTOutput("user_activity_table"),
                  helpText("Sort by 'total_annotations' to find likely instructors (users with unusually high post counts)")
                )
              ),
              fluidRow(
                box(
                  title = "Individual Student Progress",
                  width = 12,
                  plotlyOutput("student_progress", height = 400)
                )
              ),
              fluidRow(
                box(
                  title = "Student Comparison - Grade Level",
                  width = 6,
                  plotlyOutput("student_comparison_gl")
                ),
                box(
                  title = "Student Comparison - Word Count",
                  width = 6,
                  plotlyOutput("student_comparison_wc")
                )
              ),
              fluidRow(
                box(
                  title = "Detailed Annotation Data (Anonymized)",
                  width = 12,
                  DTOutput("annotation_table")
                )
              )
      ),
      
      # Statistical Tests Tab
      tabItem(tabName = "stats",
              fluidRow(
                box(
                  title = "Linear Regression: Grade Level Over Time",
                  width = 6,
                  verbatimTextOutput("regression_output"),
                  plotOutput("regression_plot")
                ),
                box(
                  title = "Paired t-test: Early vs Late Assignments",
                  width = 6,
                  verbatimTextOutput("ttest_output"),
                  plotOutput("comparison_plot")
                )
              ),
              fluidRow(
                box(
                  title = "Correlation Analysis",
                  width = 12,
                  plotlyOutput("correlation_plot"),
                  verbatimTextOutput("correlation_output")
                )
              )
      )
    )
  )
)

server <- function(input, output, session) {
  
  # Reactive value to track if data is loaded
  data_loaded <- reactiveVal(FALSE)
  
  output$data_loaded <- reactive({
    data_loaded()
  })
  outputOptions(output, "data_loaded", suspendWhenHidden = FALSE)
  
  # Load and process Perusall data
  perusall_data <- reactive({
    req(input$perusall_csv)
    
    # Handle multiple files
    if(input$combine_files) {
      all_data <- map_dfr(input$perusall_csv$datapath, function(file_path) {
        read.csv(file_path, stringsAsFactors = FALSE)
      })
    } else {
      all_data <- read.csv(input$perusall_csv$datapath[1], stringsAsFactors = FALSE)
    }
    
    # Anonymize student data IMMEDIATELY
    all_data <- anonymize_students(all_data)
    
    # Convert Created and Last edited to datetime
    all_data <- all_data %>%
      mutate(
        Created = ymd_hms(Created),
        Last.edited = if("Last.edited" %in% names(.)) ymd_hms(Last.edited) else NA,
        # Extract course/assignment info from Document field if needed
        Course = Document,  # You can parse this differently if needed
        Assignment = Document
      )
    
    data_loaded(TRUE)
    return(all_data)
  })
  
  # Calculate readability metrics
  analyzed_data <- reactive({
    req(perusall_data())
    
    data <- perusall_data()
    
    withProgress(message = 'Calculating readability metrics...', value = 0, {
      # Apply readability calculation to each row
      n <- nrow(data)
      readability_results <- map(seq_len(n), function(i) {
        if(i %% 50 == 0) incProgress(1/n * 50)
        calculate_readability(data$Comment.text[i])
      })
      
      data %>%
        mutate(
          grade_level = map_dbl(readability_results, ~.x$grade_level),
          reading_ease = map_dbl(readability_results, ~.x$reading_ease),
          avg_word_length = map_dbl(readability_results, ~.x$avg_word_length),
          avg_sentence_length = map_dbl(readability_results, ~.x$avg_sentence_length),
          annotation_order = row_number()
        ) %>%
        arrange(Created)
    })
  })
  
  # Update filter choices
  observe({
    req(analyzed_data())
    data <- analyzed_data()
    
    updateSelectInput(session, "course_filter",
                      choices = c("All" = "all", unique(data$Course)))
    
    updateSelectInput(session, "assignment_filter",
                      choices = c("All" = "all", unique(data$Assignment)))
    
    updateSelectInput(session, "student_filter",
                      choices = c("All" = "all", sort(unique(data$Student.ID))))
  })
  
  # Filtered data based on selections and exclusions
  filtered_data <- reactive({
    req(analyzed_data())
    data <- analyzed_data()
    
    # Apply course/assignment filters
    if(!is.null(input$course_filter) && input$course_filter != "all") {
      data <- data %>% filter(Course == input$course_filter)
    }
    
    if(!is.null(input$assignment_filter) && input$assignment_filter != "all") {
      data <- data %>% filter(Assignment == input$assignment_filter)
    }
    
    # Exclude specific users by anonymous ID
    if(!is.null(input$exclude_users) && input$exclude_users != "") {
      exclude_list <- str_split(input$exclude_users, "\n")[[1]] %>%
        str_trim() %>%
        .[. != ""]
      
      if(length(exclude_list) > 0) {
        data <- data %>% filter(!Student.ID %in% exclude_list)
      }
    }
    
    # Student filter (for focused analysis)
    if(!input$show_all_students && !is.null(input$student_filter) && input$student_filter != "all") {
      data <- data %>% filter(Student.ID == input$student_filter)
    }
    
    return(data)
  })
  
  # Upload Summary
  output$upload_summary <- renderPrint({
    req(analyzed_data())
    data <- analyzed_data()
    
    cat("✓ Data loaded and anonymized successfully!\n\n")
    cat("Dataset Summary:\n")
    cat("================\n")
    cat("Total annotations:", nrow(data), "\n")
    cat("Unique students:", length(unique(data$Student.ID)), "(anonymized)\n")
    cat("Courses/Documents:", length(unique(data$Course)), "\n")
    cat("Date range:", format(min(data$Created, na.rm = TRUE), "%Y-%m-%d"), "to", 
        format(max(data$Created, na.rm = TRUE), "%Y-%m-%d"), "\n\n")
    
    cat("Readability Metrics (Overall):\n")
    cat("==============================\n")
    cat("Average Grade Level:", round(mean(data$grade_level, na.rm = TRUE), 2), "\n")
    cat("Average Reading Ease:", round(mean(data$reading_ease, na.rm = TRUE), 2), "\n")
    cat("Average Word Count:", round(mean(data$Word.count, na.rm = TRUE), 2), "\n")
    cat("Median Word Count:", median(data$Word.count, na.rm = TRUE), "\n\n")
    
    cat("Privacy Protection:\n")
    cat("==================\n")
    cat("✓ All student names removed\n")
    cat("✓ Anonymous IDs assigned\n")
    cat("✓ Original IDs replaced\n")
  })
  
  # Exclusion Info
  output$exclusion_info <- renderPrint({
    req(analyzed_data())
    
    if(is.null(input$exclude_users) || input$exclude_users == "") {
      cat("No users excluded\n")
      return()
    }
    
    exclude_list <- str_split(input$exclude_users, "\n")[[1]] %>%
      str_trim() %>%
      .[. != ""]
    
    total_users <- length(unique(analyzed_data()$Student.ID))
    excluded_count <- length(exclude_list)
    remaining_users <- length(unique(filtered_data()$Student.ID))
    
    total_annotations <- nrow(analyzed_data())
    remaining_annotations <- nrow(filtered_data())
    excluded_annotations <- total_annotations - remaining_annotations
    
    cat("📊 Exclusion Summary\n")
    cat("==================\n\n")
    cat("Users excluded:", excluded_count, "\n")
    cat("  IDs:", paste(exclude_list, collapse = ", "), "\n\n")
    cat("Total users in dataset:", total_users, "\n")
    cat("Users included in analysis:", remaining_users, "\n\n")
    cat("Total annotations:", total_annotations, "\n")
    cat("Excluded annotations:", excluded_annotations, "\n")
    cat("Included annotations:", remaining_annotations, "\n")
  })
  
  # Clear exclusions button
  observeEvent(input$clear_exclusions, {
    updateTextAreaInput(session, "exclude_users", value = "")
  })
  
  # User Activity Table
  output$user_activity_table <- renderDT({
    req(analyzed_data())
    
    analyzed_data() %>%
      group_by(Student.ID) %>%
      summarise(
        total_annotations = n(),
        avg_word_count = round(mean(Word.count, na.rm = TRUE), 1),
        avg_grade_level = round(mean(grade_level, na.rm = TRUE), 2),
        first_post = min(Created),
        last_post = max(Created),
        .groups = 'drop'
      ) %>%
      arrange(desc(total_annotations)) %>%
      datatable(
        options = list(pageLength = 20, scrollX = TRUE),
        filter = "top"
      )
  })
  
  # Download Anonymized Data
  output$download_anonymized <- downloadHandler(
    filename = function() {
      paste0("perusall_anonymized_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(filtered_data(), file, row.names = FALSE)
    }
  )
  
  # Download Report
  output$download_report <- downloadHandler(
    filename = function() {
      paste0("perusall_analysis_report_", Sys.Date(), ".html")
    },
    content = function(file) {
      # Create a simple HTML report
      data <- filtered_data()
      
      excluded_text <- ""
      if(!is.null(input$exclude_users) && input$exclude_users != "") {
        exclude_list <- str_split(input$exclude_users, "\n")[[1]] %>%
          str_trim() %>%
          .[. != ""]
        excluded_text <- paste0("<tr><td>Excluded Users</td><td>", 
                                paste(exclude_list, collapse = ", "), "</td></tr>")
      }
      
      html_content <- paste0(
        "<!DOCTYPE html><html><head><title>Perusall Analysis Report</title>",
        "<style>body{font-family:Arial;margin:40px;}h1{color:#2c3e50;}",
        "table{border-collapse:collapse;width:100%;margin:20px 0;}",
        "th,td{border:1px solid #ddd;padding:8px;text-align:left;}",
        "th{background-color:#3498db;color:white;}</style></head><body>",
        "<h1>UST Perusall Writing Analysis Report</h1>",
        "<p>Generated: ", Sys.time(), "</p>",
        "<h2>Summary Statistics</h2>",
        "<table><tr><th>Metric</th><th>Value</th></tr>",
        "<tr><td>Total Annotations</td><td>", nrow(data), "</td></tr>",
        "<tr><td>Unique Students</td><td>", length(unique(data$Student.ID)), "</td></tr>",
        "<tr><td>Average Grade Level</td><td>", round(mean(data$grade_level, na.rm=TRUE), 2), "</td></tr>",
        "<tr><td>Average Reading Ease</td><td>", round(mean(data$reading_ease, na.rm=TRUE), 2), "</td></tr>",
        "<tr><td>Average Word Count</td><td>", round(mean(data$Word.count, na.rm=TRUE), 2), "</td></tr>",
        excluded_text,
        "</table>",
        "<p><em>Note: All student data has been anonymized for privacy protection.</em></p>",
        "</body></html>"
      )
      
      writeLines(html_content, file)
    }
  )
  
  # Value Boxes
  output$total_annotations <- renderValueBox({
    req(filtered_data())
    valueBox(
      nrow(filtered_data()),
      "Total Annotations",
      icon = icon("comments"),
      color = "blue"
    )
  })
  
  output$avg_grade_level <- renderValueBox({
    req(filtered_data())
    avg_gl <- mean(filtered_data()$grade_level, na.rm = TRUE)
    valueBox(
      round(avg_gl, 1),
      "Avg Grade Level",
      icon = icon("graduation-cap"),
      color = "green"
    )
  })
  
  output$total_students <- renderValueBox({
    req(filtered_data())
    valueBox(
      length(unique(filtered_data()$Student.ID)),
      "Students (Anonymized)",
      icon = icon("users"),
      color = "purple"
    )
  })
  
  # Complexity Timeline
  output$complexity_timeline <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>% filter(!is.na(grade_level))
    
    p <- ggplot(data, aes(x = Created, y = grade_level, 
                          text = paste("Student:", Student.ID,
                                       "<br>Grade Level:", grade_level,
                                       "<br>Word Count:", Word.count))) +
      geom_point(alpha = 0.5, color = "#3498db") +
      geom_smooth(method = "loess", color = "#e74c3c", se = TRUE) +
      labs(title = "Writing Complexity Over Time",
           x = "Date Created",
           y = "Flesch-Kincaid Grade Level") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  # Grade Level Distribution
  output$grade_level_dist <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>% filter(!is.na(grade_level))
    
    plot_ly(data, x = ~grade_level, type = "histogram",
            marker = list(color = "#3498db")) %>%
      layout(title = "Grade Level Distribution",
             xaxis = list(title = "Grade Level"),
             yaxis = list(title = "Count"))
  })
  
  # Reading Ease Distribution
  output$reading_ease_dist <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>% filter(!is.na(reading_ease))
    
    plot_ly(data, x = ~reading_ease, type = "histogram",
            marker = list(color = "#2ecc71")) %>%
      layout(title = "Reading Ease Distribution",
             xaxis = list(title = "Reading Ease Score"),
             yaxis = list(title = "Count"))
  })
  
  # Document Breakdown
  output$document_breakdown <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>%
      group_by(Assignment) %>%
      summarise(
        count = n(),
        avg_grade_level = mean(grade_level, na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      arrange(desc(count))
    
    plot_ly(data, x = ~Assignment, y = ~count, type = "bar",
            marker = list(color = ~avg_grade_level, 
                          colorscale = "Viridis",
                          showscale = TRUE,
                          colorbar = list(title = "Avg Grade Level"))) %>%
      layout(title = "Annotations by Assignment",
             xaxis = list(title = "Assignment"),
             yaxis = list(title = "Number of Annotations"))
  })
  
  # Student Progress
  output$student_progress <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>% filter(!is.na(grade_level))
    
    if(input$show_all_students) {
      p <- ggplot(data, aes(x = annotation_order, y = grade_level, 
                            color = Student.ID, group = Student.ID)) +
        geom_line(alpha = 0.6) +
        geom_point(alpha = 0.4) +
        labs(title = "Individual Student Writing Complexity Trajectories",
             x = "Annotation Order",
             y = "Grade Level",
             color = "Student") +
        theme_minimal() +
        theme(legend.position = "none")  # Hide legend if too many students
    } else {
      student_data <- data %>% filter(Student.ID == input$student_filter)
      p <- ggplot(student_data, aes(x = Created, y = grade_level)) +
        geom_point(alpha = 0.6, color = "#3498db", size = 3) +
        geom_smooth(method = "lm", color = "#e74c3c") +
        labs(title = paste("Writing Progress:", input$student_filter),
             x = "Date",
             y = "Grade Level") +
        theme_minimal()
    }
    
    ggplotly(p)
  })
  
  # Student Comparison - Grade Level
  output$student_comparison_gl <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>%
      group_by(Student.ID) %>%
      summarise(
        avg_grade_level = mean(grade_level, na.rm = TRUE),
        count = n(),
        .groups = 'drop'
      ) %>%
      arrange(desc(avg_grade_level)) %>%
      head(15)
    
    plot_ly(data, x = ~reorder(Student.ID, avg_grade_level), 
            y = ~avg_grade_level, type = "bar",
            marker = list(color = "#9b59b6")) %>%
      layout(title = "Top 15 Students by Avg Grade Level",
             xaxis = list(title = "Student (Anonymized)"),
             yaxis = list(title = "Average Grade Level"))
  })
  
  # Student Comparison - Word Count
  output$student_comparison_wc <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>%
      group_by(Student.ID) %>%
      summarise(
        avg_word_count = mean(Word.count, na.rm = TRUE),
        count = n(),
        .groups = 'drop'
      ) %>%
      arrange(desc(avg_word_count)) %>%
      head(15)
    
    plot_ly(data, x = ~reorder(Student.ID, avg_word_count), 
            y = ~avg_word_count, type = "bar",
            marker = list(color = "#e67e22")) %>%
      layout(title = "Top 15 Students by Avg Word Count",
             xaxis = list(title = "Student (Anonymized)"),
             yaxis = list(title = "Average Word Count"))
  })
  
  # Annotation Table
  output$annotation_table <- renderDT({
    req(filtered_data())
    filtered_data() %>%
      select(Student.ID, Assignment, Comment.text, Word.count, 
             grade_level, reading_ease, Created, Score) %>%
      datatable(options = list(pageLength = 10, scrollX = TRUE),
                filter = "top",
                caption = "All student identifiers have been anonymized")
  })
  
  # Regression Analysis
  output$regression_output <- renderPrint({
    req(filtered_data())
    data <- filtered_data() %>% 
      filter(!is.na(grade_level)) %>%
      mutate(time_index = as.numeric(Created - min(Created)))
    
    if(nrow(data) < 10) {
      cat("Insufficient data for regression analysis (need at least 10 observations)")
      return()
    }
    
    model <- lm(grade_level ~ time_index, data = data)
    summary(model)
  })
  
  output$regression_plot <- renderPlot({
    req(filtered_data())
    data <- filtered_data() %>% 
      filter(!is.na(grade_level)) %>%
      mutate(time_index = as.numeric(Created - min(Created)))
    
    ggplot(data, aes(x = time_index, y = grade_level)) +
      geom_point(alpha = 0.5) +
      geom_smooth(method = "lm", color = "red") +
      labs(x = "Time (days from start)", y = "Grade Level") +
      theme_minimal()
  })
  
  # T-test Analysis
  output$ttest_output <- renderPrint({
    req(filtered_data())
    data <- filtered_data() %>% filter(!is.na(grade_level))
    
    if(nrow(data) < 20) {
      cat("Insufficient data for t-test (need at least 20 observations)")
      return()
    }
    
    # Split into early and late halves
    split_point <- median(data$Created)
    early <- data %>% filter(Created <= split_point) %>% pull(grade_level)
    late <- data %>% filter(Created > split_point) %>% pull(grade_level)
    
    t_result <- t.test(late, early, paired = FALSE)
    
    cat("Comparing Early vs Late Annotations\n\n")
    cat("Early period mean grade level:", round(mean(early), 2), "\n")
    cat("Late period mean grade level:", round(mean(late), 2), "\n")
    cat("Difference:", round(mean(late) - mean(early), 2), "\n\n")
    print(t_result)
    
    # Effect size (Cohen's d)
    pooled_sd <- sqrt(((length(early)-1)*sd(early)^2 + (length(late)-1)*sd(late)^2) / 
                        (length(early) + length(late) - 2))
    cohens_d <- (mean(late) - mean(early)) / pooled_sd
    cat("\nCohen's d (effect size):", round(cohens_d, 3))
  })
  
  output$comparison_plot <- renderPlot({
    req(filtered_data())
    data <- filtered_data() %>% filter(!is.na(grade_level))
    
    split_point <- median(data$Created)
    data <- data %>%
      mutate(period = ifelse(Created <= split_point, "Early", "Late"))
    
    ggplot(data, aes(x = period, y = grade_level, fill = period)) +
      geom_boxplot() +
      labs(x = "Time Period", y = "Grade Level") +
      theme_minimal() +
      theme(legend.position = "none")
  })
  
  # Correlation Analysis
  output$correlation_plot <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>% 
      filter(!is.na(grade_level), !is.na(reading_ease))
    
    p <- ggplot(data, aes(x = Word.count, y = grade_level, 
                          color = reading_ease)) +
      geom_point(alpha = 0.6) +
      scale_color_viridis_c() +
      labs(title = "Word Count vs Grade Level",
           x = "Word Count",
           y = "Grade Level",
           color = "Reading Ease") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$correlation_output <- renderPrint({
    req(filtered_data())
    data <- filtered_data() %>% 
      filter(!is.na(grade_level), !is.na(reading_ease))
    
    cat("Correlation Analysis\n\n")
    cat("Grade Level vs Word Count:\n")
    print(cor.test(data$grade_level, data$Word.count))
    cat("\n\nGrade Level vs Reading Ease:\n")
    print(cor.test(data$grade_level, data$reading_ease))
  })
}

shinyApp(ui, server)