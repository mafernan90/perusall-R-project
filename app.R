library(shiny)
library(shinydashboard)
library(tidyverse)
library(DT)
library(plotly)
library(lubridate)
library(digest)
library(quanteda)
library(pwr)

# Source modular analysis files
source("R/linguistic_analysis.R")
source("R/linguistic_ui.R")
source("R/covariate_analysis.R")
source("R/covariate_ui.R")
source("R/power_analysis.R")
source("R/power_ui.R")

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
      menuItem("Linguistic Analysis", tabName = "linguistic", icon = icon("brain")),
      menuItem("Covariate Analysis", tabName = "covariate", icon = icon("sliders-h")),
      menuItem("Power Analysis", tabName = "power", icon = icon("bolt")),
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
      
      # Linguistic Analysis Tab
      linguistic_tab_ui(),

      # Covariate Analysis Tab
      covariate_tab_ui(),

      # Power Analysis Tab
      power_tab_ui(),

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
  
  # Calculate readability and linguistic metrics
  analyzed_data <- reactive({
    req(perusall_data())

    data <- perusall_data()

    withProgress(message = 'Analyzing annotations...', value = 0, {
      # Apply readability calculation to each row
      incProgress(0.1, detail = "Computing readability metrics...")
      n <- nrow(data)
      readability_results <- map(seq_len(n), function(i) {
        if(i %% 50 == 0) incProgress(0.3/n * 50)
        calculate_readability(data$Comment.text[i])
      })

      data <- data %>%
        mutate(
          grade_level = map_dbl(readability_results, ~.x$grade_level),
          reading_ease = map_dbl(readability_results, ~.x$reading_ease),
          avg_word_length = map_dbl(readability_results, ~.x$avg_word_length),
          avg_sentence_length = map_dbl(readability_results, ~.x$avg_sentence_length),
          annotation_order = row_number()
        ) %>%
        arrange(Created)

      # Compute linguistic metrics (dictionary-based)
      incProgress(0.5, detail = "Computing linguistic indicators...")
      ling_metrics <- calculate_linguistic_batch(data$Comment.text)
      data <- bind_cols(data, ling_metrics)

      incProgress(0.1, detail = "Done.")
      data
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

    cat("Linguistic Analysis (Overall):\n")
    cat("==============================\n")
    cat("Avg Critical Thinking Score:", round(mean(data$critical_thinking_score, na.rm = TRUE), 1), "\n")
    cat("Avg Causal Density:", round(mean(data$causal_density, na.rm = TRUE), 4), "\n")
    cat("Avg Contrastive Density:", round(mean(data$contrastive_density, na.rm = TRUE), 4), "\n")
    cat("Avg Hedge Density:", round(mean(data$hedge_density, na.rm = TRUE), 4), "\n")
    coi_tbl <- table(data$coi_phase[!is.na(data$coi_phase)])
    if (length(coi_tbl) > 0) {
      cat("CoI Phase Distribution:", paste(names(coi_tbl), "=", coi_tbl, collapse = ", "), "\n")
    }
    cat("\n")
    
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
        avg_ct_score = round(mean(critical_thinking_score, na.rm = TRUE), 1),
        avg_causal_dens = round(mean(causal_density, na.rm = TRUE), 4),
        avg_hedge_dens = round(mean(hedge_density, na.rm = TRUE), 4),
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
        "<tr><td>Avg Critical Thinking Score</td><td>", round(mean(data$critical_thinking_score, na.rm=TRUE), 1), "</td></tr>",
        "<tr><td>Avg Causal Density</td><td>", round(mean(data$causal_density, na.rm=TRUE), 4), "</td></tr>",
        "<tr><td>Avg Contrastive Density</td><td>", round(mean(data$contrastive_density, na.rm=TRUE), 4), "</td></tr>",
        "<tr><td>Avg Hedge Density</td><td>", round(mean(data$hedge_density, na.rm=TRUE), 4), "</td></tr>",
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
  
  # Annotation Table (enriched with linguistic metrics)
  output$annotation_table <- renderDT({
    req(filtered_data())
    filtered_data() %>%
      select(Student.ID, Assignment, Comment.text, Word.count,
             grade_level, reading_ease, coi_phase,
             critical_thinking_score, causal_density, hedge_density,
             Created, Score) %>%
      datatable(options = list(pageLength = 10, scrollX = TRUE),
                filter = "top",
                caption = "All student identifiers have been anonymized")
  })
  
  # =========================================================================
  # LINGUISTIC ANALYSIS TAB - Server Outputs
  # =========================================================================

  # Value Box: Average Critical Thinking Score
  output$avg_ct_score <- renderValueBox({
    req(filtered_data())
    avg_ct <- mean(filtered_data()$critical_thinking_score, na.rm = TRUE)
    valueBox(
      round(avg_ct, 1),
      "Avg Critical Thinking Score",
      icon = icon("brain"),
      color = "purple"
    )
  })

  # Value Box: Average Causal Density
  output$avg_causal_density_box <- renderValueBox({
    req(filtered_data())
    avg_cd <- mean(filtered_data()$causal_density, na.rm = TRUE)
    valueBox(
      format(round(avg_cd, 4), nsmall = 4),
      "Avg Causal Density",
      icon = icon("link"),
      color = "blue"
    )
  })

  # Value Box: Average Contrastive Density
  output$avg_contrastive_density_box <- renderValueBox({
    req(filtered_data())
    avg_contd <- mean(filtered_data()$contrastive_density, na.rm = TRUE)
    valueBox(
      format(round(avg_contd, 4), nsmall = 4),
      "Avg Contrastive Density",
      icon = icon("exchange-alt"),
      color = "orange"
    )
  })

  # Value Box: Average Hedge Density
  output$avg_hedge_density_box <- renderValueBox({
    req(filtered_data())
    avg_hd <- mean(filtered_data()$hedge_density, na.rm = TRUE)
    valueBox(
      format(round(avg_hd, 4), nsmall = 4),
      "Avg Hedge Density",
      icon = icon("question-circle"),
      color = "green"
    )
  })

  # CoI Phase Distribution Bar Chart
  output$coi_phase_dist <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>%
      filter(!is.na(coi_phase)) %>%
      count(coi_phase) %>%
      mutate(coi_phase = factor(coi_phase,
        levels = c("Triggering", "Exploration", "Integration",
                   "Resolution", "Unclassified")))

    colors <- c("Triggering" = "#e74c3c", "Exploration" = "#3498db",
                "Integration" = "#2ecc71", "Resolution" = "#9b59b6",
                "Unclassified" = "#95a5a6")

    plot_ly(data, x = ~coi_phase, y = ~n, type = "bar",
            marker = list(color = colors[as.character(data$coi_phase)])) %>%
      layout(xaxis = list(title = "CoI Phase"),
             yaxis = list(title = "Count"))
  })

  # CoI Phase by Assignment
  output$coi_phase_by_assignment <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>%
      filter(!is.na(coi_phase)) %>%
      count(Assignment, coi_phase) %>%
      mutate(coi_phase = factor(coi_phase,
        levels = c("Triggering", "Exploration", "Integration",
                   "Resolution", "Unclassified")))

    colors <- c("Triggering" = "#e74c3c", "Exploration" = "#3498db",
                "Integration" = "#2ecc71", "Resolution" = "#9b59b6",
                "Unclassified" = "#95a5a6")

    plot_ly(data, x = ~Assignment, y = ~n, type = "bar",
            color = ~coi_phase, colors = colors) %>%
      layout(barmode = "stack",
             xaxis = list(title = "Assignment"),
             yaxis = list(title = "Count"),
             legend = list(title = list(text = "CoI Phase")))
  })

  # Causal Density Timeline
  output$causal_density_timeline <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>% filter(!is.na(causal_density))

    p <- ggplot(data, aes(x = Created, y = causal_density)) +
      geom_point(alpha = 0.4, color = "#3498db") +
      geom_smooth(method = "loess", color = "#e74c3c", se = TRUE) +
      labs(x = "Date", y = "Causal Connective Density") +
      theme_minimal()

    ggplotly(p)
  })

  # Contrastive Density Timeline
  output$contrastive_density_timeline <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>% filter(!is.na(contrastive_density))

    p <- ggplot(data, aes(x = Created, y = contrastive_density)) +
      geom_point(alpha = 0.4, color = "#e67e22") +
      geom_smooth(method = "loess", color = "#e74c3c", se = TRUE) +
      labs(x = "Date", y = "Contrastive Connective Density") +
      theme_minimal()

    ggplotly(p)
  })

  # Hedge Category Breakdown
  output$hedge_category_breakdown <- renderPlotly({
    req(filtered_data())
    data <- filtered_data()

    hedge_sums <- tibble(
      Category = c("Modal Aux.", "Epistemic Verbs", "Epistemic Adj.",
                    "Epistemic Adv.", "Epistemic Nouns"),
      Count = c(
        sum(data$hedge_modal, na.rm = TRUE),
        sum(data$hedge_verb, na.rm = TRUE),
        sum(data$hedge_adjective, na.rm = TRUE),
        sum(data$hedge_adverb, na.rm = TRUE),
        sum(data$hedge_noun, na.rm = TRUE)
      )
    )

    colors <- c("#3498db", "#2ecc71", "#e74c3c", "#9b59b6", "#e67e22")

    plot_ly(hedge_sums, x = ~Category, y = ~Count, type = "bar",
            marker = list(color = colors)) %>%
      layout(xaxis = list(title = "Hedge Category (Hyland 1998)"),
             yaxis = list(title = "Total Count"))
  })

  # Hedge-to-Booster Ratio Distribution
  output$hedge_booster_dist <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>% filter(!is.na(hedge_booster_ratio))

    plot_ly(data, x = ~hedge_booster_ratio, type = "histogram",
            marker = list(color = "#2ecc71")) %>%
      layout(xaxis = list(title = "Hedge-to-Booster Ratio"),
             yaxis = list(title = "Count"),
             shapes = list(
               list(type = "line", x0 = 2, x1 = 2, y0 = 0, y1 = 1,
                    yref = "paper", line = list(dash = "dash", color = "red")),
               list(type = "line", x0 = 1, x1 = 1, y0 = 0, y1 = 1,
                    yref = "paper", line = list(dash = "dot", color = "orange"))
             ))
  })

  # Critical Thinking Score Distribution
  output$ct_score_dist <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() %>% filter(!is.na(critical_thinking_score))

    plot_ly(data, x = ~critical_thinking_score, type = "histogram",
            marker = list(color = "#9b59b6")) %>%
      layout(xaxis = list(title = "Critical Thinking Score (0-100)"),
             yaxis = list(title = "Count"))
  })

  # Critical Thinking Score by Student (Top 15)
  output$ct_score_by_student <- renderPlotly({
    req(filtered_data())
    data <- aggregate_linguistic_by_student(filtered_data()) %>%
      arrange(desc(avg_ct_score)) %>%
      head(15)

    plot_ly(data, x = ~reorder(Student.ID, avg_ct_score),
            y = ~avg_ct_score, type = "bar",
            marker = list(color = "#9b59b6")) %>%
      layout(xaxis = list(title = "Student (Anonymized)"),
             yaxis = list(title = "Avg Critical Thinking Score"))
  })

  # Linguistic Detail Table
  output$linguistic_detail_table <- renderDT({
    req(filtered_data())
    filtered_data() %>%
      select(Student.ID, Assignment, Comment.text, coi_phase,
             critical_thinking_score, causal_density, contrastive_density,
             hedge_density, hedge_booster_ratio, Word.count) %>%
      datatable(options = list(pageLength = 10, scrollX = TRUE),
                filter = "top")
  })

  # =========================================================================
  # COVARIATE ANALYSIS TAB - Server Outputs
  # =========================================================================

  # Reactive to store covariate analysis results
  cov_result <- reactiveVal(NULL)

  observeEvent(input$run_covariate, {
    req(filtered_data())
    data <- filtered_data()

    # Build time_index
    data <- data %>%
      mutate(time_index = as.numeric(difftime(Created, min(Created), units = "days")))

    # Handle time_period IV
    iv <- input$cov_iv
    if (iv == "time_period") {
      split_point <- median(data$Created)
      data <- data %>%
        mutate(time_period = factor(ifelse(Created <= split_point, "Early", "Late")))
    }
    if (iv == "none") iv <- character(0)

    # Remove DV and IV from covariates to avoid duplication
    covariates <- input$cov_covariates
    covariates <- setdiff(covariates, c(input$cov_dv, iv))

    result <- run_covariate_analysis(data, input$cov_dv, iv, covariates)
    result$data <- data
    result$iv <- iv
    result$dv <- input$cov_dv
    result$covariates <- covariates
    cov_result(result)
  })

  # ANCOVA output
  output$cov_anova_output <- renderPrint({
    req(cov_result())
    res <- cov_result()
    if (!is.null(res$error)) {
      cat(res$error)
      return()
    }
    cat("ANOVA Table (with Partial Eta-Squared)\n")
    cat("Formula:", res$formula_str, "\n")
    cat("N =", res$n_obs, "\n\n")
    print(res$anova_table)
  })

  # Adjusted means plot
  output$cov_adjusted_means_plot <- renderPlotly({
    req(cov_result())
    res <- cov_result()
    if (is.null(res$model) || length(res$iv) == 0 || res$iv == "none") {
      return(plotly_empty() %>% layout(title = "Select an independent variable to see adjusted means"))
    }

    adj_means <- compute_adjusted_means(res$model, res$data_clean, res$iv)
    if (is.null(adj_means) || nrow(adj_means) == 0) {
      return(plotly_empty() %>% layout(title = "Unable to compute adjusted means"))
    }

    plot_ly(adj_means, x = ~group, y = ~adjusted_mean, type = "bar",
            error_y = list(type = "data", array = ~se),
            marker = list(color = "#3498db")) %>%
      layout(xaxis = list(title = res$iv),
             yaxis = list(title = paste("Adjusted Mean:", res$dv)))
  })

  # Full regression summary
  output$cov_regression_output <- renderPrint({
    req(cov_result())
    res <- cov_result()
    if (!is.null(res$error)) {
      cat(res$error)
      return()
    }
    print(res$model_summary)
  })

  # Diagnostic plots
  output$cov_diagnostics_plot <- renderPlot({
    req(cov_result())
    res <- cov_result()
    if (is.null(res$model)) return()

    diag_data <- generate_diagnostic_data(res$model)
    if (is.null(diag_data)) return()

    par(mfrow = c(1, 2))
    # Residuals vs Fitted
    plot(diag_data$fitted, diag_data$residuals,
         xlab = "Fitted Values", ylab = "Residuals",
         main = "Residuals vs Fitted", pch = 16, col = rgb(0, 0, 0, 0.4))
    abline(h = 0, col = "red", lty = 2)

    # Q-Q Plot
    qqnorm(diag_data$residuals, pch = 16, col = rgb(0, 0, 0, 0.4),
           main = "Normal Q-Q Plot")
    qqline(diag_data$residuals, col = "red")
  })

  # Interpretation
  output$cov_interpretation <- renderUI({
    req(cov_result())
    res <- cov_result()
    text <- interpret_covariate_results(res, res$dv, res$iv, res$covariates)
    HTML(text)
  })

  # =========================================================================
  # POWER ANALYSIS TAB - Server Outputs
  # =========================================================================

  # Reactive: get current effect size
  pwr_effect_size <- reactive({
    if (input$pwr_effect_preset == "Custom") {
      req(input$pwr_custom_effect)
      return(input$pwr_custom_effect)
    }
    get_effect_size(input$pwr_test_type, input$pwr_effect_preset)
  })

  # Required sample size display
  output$pwr_sample_size_display <- renderUI({
    req(pwr_effect_size())
    es <- pwr_effect_size()
    k <- if (input$pwr_test_type == "One-way ANOVA") input$pwr_k_groups else 2
    u <- if (input$pwr_test_type == "Linear Regression") input$pwr_u_predictors else 1

    # Compute at user-selected power
    res_user <- compute_sample_size(input$pwr_test_type, es, input$pwr_alpha,
                                     input$pwr_power, k, u)
    # Compute at standard benchmarks
    res_80 <- compute_sample_size(input$pwr_test_type, es, input$pwr_alpha, 0.80, k, u)
    res_85 <- compute_sample_size(input$pwr_test_type, es, input$pwr_alpha, 0.85, k, u)

    HTML(paste0(
      "<div style='text-align: center;'>",
      "<h2 style='color: #2c3e50; margin-bottom: 5px;'>N = ",
      if (!is.na(res_user$total)) res_user$total else "N/A", "</h2>",
      "<p style='color: #7f8c8d;'>Total required at power = ", input$pwr_power, "</p>",
      "<p>", res_user$n, " ", res_user$per, "</p>",
      "<hr>",
      "<table style='width:100%; text-align:center;'>",
      "<tr><th>Power = 0.80</th><th>Power = 0.85</th></tr>",
      "<tr><td><strong>N = ", if (!is.na(res_80$total)) res_80$total else "N/A",
      "</strong></td>",
      "<td><strong>N = ", if (!is.na(res_85$total)) res_85$total else "N/A",
      "</strong></td></tr></table>",
      "<p style='font-size: 11px; color: #95a5a6;'>Effect size: ", es,
      " | Alpha: ", input$pwr_alpha, " | Test: ", input$pwr_test_type, "</p>",
      "</div>"
    ))
  })

  # Dataset context
  output$pwr_dataset_context <- renderUI({
    if (is.null(tryCatch(filtered_data(), error = function(e) NULL))) {
      return(HTML("<p style='color: #95a5a6;'><em>Upload data to see your current sample size.</em></p>"))
    }
    data <- filtered_data()
    n_students <- length(unique(data$Student.ID))
    n_annotations <- nrow(data)
    HTML(paste0(
      "<p><strong>Your current dataset:</strong> ",
      n_students, " students, ", n_annotations, " annotations</p>"
    ))
  })

  # Power Curve
  output$pwr_power_curve <- renderPlotly({
    req(pwr_effect_size())
    es <- pwr_effect_size()
    k <- if (input$pwr_test_type == "One-way ANOVA") input$pwr_k_groups else 2
    u <- if (input$pwr_test_type == "Linear Regression") input$pwr_u_predictors else 1

    curve_data <- compute_power_curve(input$pwr_test_type, es, input$pwr_alpha,
                                       k, u, n_max = 300)

    p <- ggplot(curve_data, aes(x = n, y = power)) +
      geom_line(color = "#3498db", linewidth = 1.2) +
      geom_hline(yintercept = 0.80, linetype = "dashed", color = "#e74c3c", alpha = 0.7) +
      geom_hline(yintercept = 0.85, linetype = "dashed", color = "#e67e22", alpha = 0.7) +
      annotate("text", x = max(curve_data$n) * 0.9, y = 0.82,
               label = "Power = 0.80", color = "#e74c3c", size = 3) +
      annotate("text", x = max(curve_data$n) * 0.9, y = 0.87,
               label = "Power = 0.85", color = "#e67e22", size = 3) +
      labs(x = "Sample Size (n per group)", y = "Power") +
      ylim(0, 1) +
      theme_minimal()

    ggplotly(p)
  })

  # Sensitivity Table
  output$pwr_sensitivity_table <- renderDT({
    req(input$pwr_test_type)
    k <- if (input$pwr_test_type == "One-way ANOVA") input$pwr_k_groups else 2
    u <- if (input$pwr_test_type == "Linear Regression") input$pwr_u_predictors else 1

    tbl <- compute_sensitivity_table(input$pwr_test_type, input$pwr_alpha, k, u)
    if (is.null(tbl)) return(datatable(data.frame(Message = "No data available")))

    datatable(tbl, options = list(pageLength = 10, dom = "t"),
              rownames = FALSE,
              caption = paste("Required total N for", input$pwr_test_type,
                              "at alpha =", input$pwr_alpha))
  })

  # =========================================================================
  # EXISTING STATISTICAL TESTS - Server Outputs
  # =========================================================================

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