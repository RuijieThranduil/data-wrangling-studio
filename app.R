# =============================================================================
# Data Wrangling Studio — an interactive R Shiny app for no-code data cleaning,
# exploration, and visualization.
#
# Author:    Ruijie Ma
# Video demo: https://youtu.be/DVKbkJ-hrOg
# Run:       shiny::runApp()   (from this directory)  -- or open in RStudio and
#            click "Run App". Entry point is this single file, app.R.
#
# Features:
#   - Import:    CSV upload, import from URL, or built-in example datasets
#   - Columns:   select, rename, and build calculated/derived columns
#   - Filter:    numeric range, categorical, and IQR outlier detection
#   - Clean:     sort, remove duplicates, drop NA rows
#   - History:   full undo / redo / reset stack over every wrangling step
#   - Output:    8 chart types, grouped summary statistics, and CSV export
#
# Required packages:
#   install.packages(c("shiny", "DT", "dplyr", "ggplot2", "tidyr",
#                      "tibble", "shinythemes", "shinyjs"))
# =============================================================================

library(shiny)
library(DT)
library(dplyr)
library(ggplot2)
library(tidyr)
library(tibble)
library(shinythemes)
library(shinyjs)

# =============================================================================
# UI DEFINITION
# =============================================================================

ui <- fluidPage(
  useShinyjs(),  # Enable shinyjs for dynamic UI interactions
  theme = shinytheme("flatly"),
  
  # Custom CSS for better styling
  tags$head(
    tags$style(HTML("
    /* Vertical centering ONLY for tab content */
      .tab-content {
          display: flex;
          flex-direction: column;
          justify-content: center;   
          min-height: 70vh;          
      }

    /* === Vertical Centering for Main Panel === */
      .center-vertical {
          display: flex;
          flex-direction: column;
          justify-content: center;   
          min-height: 100vh;         
          padding-top: 40px;         
          padding-bottom: 40px;      
      }

      #main-panel-wrapper {
        max-width: 1200px;
        margin-left: auto;
        margin-right: auto;
      }
      .history-item { 
        padding: 5px 10px; 
        margin: 2px 0; 
        background: #ecf0f1; 
        border-radius: 4px;
        font-size: 12px;
      }
      .history-current {
        background: #3498db;
        color: white;
      }
      .btn-undo { margin-right: 5px; }
      .section-header {
        background: #2c3e50;
        color: white;
        padding: 8px 12px;
        border-radius: 4px;
        margin-bottom: 10px;
      }
      .feature-box {
        border: 1px solid #bdc3c7;
        border-radius: 5px;
        padding: 10px;
        margin-bottom: 15px;
      }
      /* Make main panel sticky */
      .col-sm-9 {
        position: sticky;
        top: 10px;
        align-self: flex-start;
        max-height: 95vh;
        overflow-y: auto;
      }
      /* Enable flexbox for the row */
      .row {
        display: flex;
        align-items: flex-start;
      }
    "))
  ),
  
  titlePanel(
    div(
      "Data Wrangling Studio",
      tags$small(" — Interactive Data Cleaning & Visualization", style = "color: #7f8c8d;")
    )
  ),
  
  sidebarLayout(
    # -------------------------------------------------------------------------
    # SIDEBAR PANEL
    # -------------------------------------------------------------------------
    sidebarPanel(
      width = 2.2,
      
      # === Section 1: Data Import ===
      div(class = "section-header", icon("upload"), "1. Data Import"),
      
      radioButtons(
        "import_type", NULL,
        choices = c("Upload File" = "file", "Import from URL" = "url", "Example Data" = "example"),
        selected = "file", inline = TRUE
      ),
      
      # Conditional panels for different import methods
      conditionalPanel(
        condition = "input.import_type == 'file'",
        fileInput("file", "Choose CSV File", accept = c(".csv", "text/csv"))
      ),
      
      conditionalPanel(
        condition = "input.import_type == 'url'",
        textInput("url_input", "Enter CSV URL:", placeholder = "https://example.com/data.csv"),
        actionButton("load_url", "Load from URL", class = "btn-primary btn-sm")
      ),
      
      conditionalPanel(
        condition = "input.import_type == 'example'",
        selectInput("example", "Select Dataset:",
                    choices = c("mtcars", "iris", "chickwts", "airquality", "ToothGrowth"),
                    selected = "mtcars")
      ),
      
      # Import options (collapsible)
      checkboxInput("show_import_opts", "Advanced Import Options", FALSE),
      conditionalPanel(
        condition = "input.show_import_opts == true",
        checkboxInput("header", "File has header row", TRUE),
        radioButtons("sep", "Delimiter:",
                     choices = c("Comma" = ",", "Semicolon" = ";", "Tab" = "\t"),
                     selected = ",", inline = TRUE)
      ),
      
      hr(),
      
      # === Section 2: Column Operations ===
      div(class = "section-header", icon("columns"), "2. Column Operations"),
      
      uiOutput("select_cols_ui"),
      
      # Rename columns
      checkboxInput("show_rename", "Rename Columns", FALSE),
      conditionalPanel(
        condition = "input.show_rename == true",
        uiOutput("rename_ui"),
        actionButton("apply_rename", "Apply Rename", class = "btn-info btn-sm")
      ),
      
      # Create calculated column
      checkboxInput("show_calc", "Create Calculated Column", FALSE),
      conditionalPanel(
        condition = "input.show_calc == true",
        div(class = "feature-box",
            textInput("new_col_name", "New Column Name:", placeholder = "new_column"),
            textInput("calc_expression", "Expression:", placeholder = "col1 + col2 * 2"),
            helpText("Use column names in your formula. Supports: +, -, *, /, ^, log(), sqrt(), abs(), etc."),
            actionButton("add_calc_col", "Add Column", class = "btn-success btn-sm")
        )
      ),
      
      hr(),
      
      # === Section 3: Filter & Clean ===
      div(class = "section-header", icon("filter"), "3. Filter & Clean"),
      
      # Numeric filter
      uiOutput("filter_var_ui"),
      uiOutput("filter_range_ui"),
      
      # Categorical filter
      uiOutput("cat_filter_var_ui"),
      uiOutput("cat_filter_values_ui"),
      
      # Outlier detection
      checkboxInput("show_outlier", "Outlier Detection (IQR)", FALSE),
      conditionalPanel(
        condition = "input.show_outlier == true",
        div(class = "feature-box",
            uiOutput("outlier_var_ui"),
            sliderInput("iqr_multiplier", "IQR Multiplier:", min = 1, max = 3, value = 1.5, step = 0.1),
            radioButtons("outlier_action", "Action:",
                         choices = c("Flag (add column)" = "flag", "Remove" = "remove"),
                         selected = "flag", inline = TRUE),
            actionButton("apply_outlier", "Apply", class = "btn-warning btn-sm")
        )
      ),
      
      actionButton("drop_na", "Remove Rows with NA", class = "btn-warning btn-sm"),
      actionButton("remove_duplicates", "Remove Duplicate Rows", class = "btn-warning btn-sm"),
      
      hr(),
      
      # === Section 4: Sort ===
      div(class = "section-header", icon("sort"), "4. Sort Data"),
      uiOutput("sort_var_ui"),
      uiOutput("sort_order_ui"),
      
      hr(),
      
      # === Section 5: Visualize ===
      div(class = "section-header", icon("chart-bar"), "5. Visualize"),
      selectInput("plot_type", "Chart Type:",
                  choices = c("Histogram" = "histogram",
                              "Density Plot" = "density",
                              "Box Plot" = "boxplot",
                              "Scatter Plot" = "scatter",
                              "Bar Chart" = "bar",
                              "Line Chart" = "line",
                              "Violin Plot" = "violin",
                              "Correlation Heatmap" = "heatmap"),
                  selected = "histogram"),
      uiOutput("plot_x_ui"),
      uiOutput("plot_y_ui"),
      uiOutput("plot_color_ui"),
      
      hr(),
      
      # === Section 6: Summarize ===
      div(class = "section-header", icon("calculator"), "6. Summarize"),
      uiOutput("group_var_ui"),
      uiOutput("summary_var_ui"),
      selectInput("summary_fun", "Statistic:",
                  choices = c("Mean" = "mean", "Median" = "median", "Sum" = "sum",
                              "Count" = "n", "Std Dev" = "sd", "Min" = "min", "Max" = "max"),
                  selected = "mean"),
      
      hr(),
      
      # === Section 7: Export ===
      div(class = "section-header", icon("download"), "7. Export"),
      downloadButton("downloadData", "Download CSV", class = "btn-success"),
      
      hr(),
      
      # === Undo/Redo Controls ===
      div(class = "section-header", icon("history"), "History"),
      div(
        actionButton("undo_btn", icon("undo"), class = "btn-undo btn-sm"),
        actionButton("redo_btn", icon("redo"), class = "btn-sm"),
        actionButton("reset_btn", "Reset All", class = "btn-danger btn-sm", style = "float:right;")
      ),
      br(), br(),
      verbatimTextOutput("history_display", placeholder = TRUE)
    ),
    
    # -------------------------------------------------------------------------
    # MAIN PANEL
    # -------------------------------------------------------------------------
    mainPanel(
      width = 9,
      id = "main-panel-wrapper",
      tabsetPanel(
        id = "main_tabs",
        
        # --- Tab 1: Data Health Check ---
        tabPanel(
          "Data Health", icon = icon("heartbeat"),
          br(),
          fluidRow(
            column(6,
                   h4("Dataset Overview"),
                   verbatimTextOutput("health_summary")
            ),
            column(6,
                   h4("Column Types"),
                   verbatimTextOutput("col_types_summary")
            )
          ),
          hr(),
          fluidRow(
            column(6,
                   h4("Missing Values by Column"),
                   plotOutput("na_plot", height = "300px")
            ),
            column(6,
                   h4("Numeric Distributions"),
                   plotOutput("dist_overview", height = "300px")
            )
          )
        ),
        
        # --- Tab 2: Data Preview ---
        tabPanel(
          "Data Preview", icon = icon("table"),
          br(),
          fluidRow(
            column(6, verbatimTextOutput("data_dims")),
            column(6, 
                   checkboxInput("show_raw", "Show original (unwrangled) data", FALSE)
            )
          ),
          DTOutput("data_table")
        ),
        
        # --- Tab 3: Visualization ---
        tabPanel(
          "Visualization", icon = icon("chart-area"),
          br(),
          fluidRow(
            column(12, plotOutput("main_plot", height = "500px"))
          ),
          hr(),
          fluidRow(
            column(12, 
                   helpText("Tip: Use the sidebar controls (Section 5) to customize your chart. 
                            Select different chart types, variables, and color groupings.")
            )
          )
        ),
        
        # --- Tab 4: Summary Statistics ---
        tabPanel(
          "Summary", icon = icon("list-alt"),
          br(),
          h4("Grouped Summary Statistics"),
          DTOutput("summary_table"),
          hr(),
          h4("Summary Visualization"),
          plotOutput("summary_plot", height = "400px")
        ),
        
        # --- Tab 5: Outlier Analysis ---
        tabPanel(
          "Outlier Analysis", icon = icon("exclamation-triangle"),
          br(),
          h4("Outlier Detection Results"),
          uiOutput("outlier_select_ui"),
          fluidRow(
            column(6, plotOutput("outlier_boxplot", height = "350px")),
            column(6, verbatimTextOutput("outlier_stats"))
          ),
          hr(),
          h4("Flagged Outliers"),
          DTOutput("outlier_table")
        )
      )
    )
  )
)


# =============================================================================
# SERVER LOGIC
# =============================================================================

server <- function(input, output, session) {
  
  # ===========================================================================
  # REACTIVE VALUES FOR STATE MANAGEMENT
  # ===========================================================================
  
  # History stack for undo/redo functionality
  rv <- reactiveValues(
    history = list(),        # List of data states
    history_labels = c(),    # Labels describing each operation
    current_index = 0,       # Current position in history
    data_initialized = FALSE
  )
  
  # ===========================================================================
  # HELPER FUNCTIONS
  # ===========================================================================
  
  # Add a new state to history (for undo/redo)
  add_to_history <- function(df, label) {
    # If we're not at the end of history, truncate future states
    if (rv$current_index < length(rv$history)) {
      rv$history <- rv$history[1:rv$current_index]
      rv$history_labels <- rv$history_labels[1:rv$current_index]
    }
    
    # Add new state
    rv$history <- c(rv$history, list(df))
    rv$history_labels <- c(rv$history_labels, label)
    rv$current_index <- length(rv$history)
  }
  
  # Get current data from history
  current_data <- reactive({
    if (rv$current_index > 0 && rv$current_index <= length(rv$history)) {
      rv$history[[rv$current_index]]
    } else {
      NULL
    }
  })

  # The original loaded dataset = first entry in the history stack, regardless of
  # import source. Reading from history (rather than raw_data()) keeps the Data
  # Health tab and the "show original" preview correct even when data is loaded
  # via URL, which writes straight to history and leaves raw_data() NULL.
  original_data <- reactive({
    if (length(rv$history) > 0) rv$history[[1]] else NULL
  })
  
  # ===========================================================================
  # 1. DATA IMPORT
  # ===========================================================================
  
  raw_data <- reactive({
    df <- NULL
    
    # --- File Upload ---
    if (input$import_type == "file" && !is.null(input$file)) {
      df <- tryCatch({
        read.csv(input$file$datapath, 
                 header = input$header, 
                 sep = input$sep,
                 stringsAsFactors = FALSE)
      }, error = function(e) {
        showNotification(paste("Error reading file:", e$message), type = "error")
        return(NULL)
      })
    }
    
    # --- URL Import ---
    else if (input$import_type == "url") {
      # This will be triggered by the load_url button via observeEvent
      return(NULL)
    }
    
    # --- Example Datasets ---
    else if (input$import_type == "example") {
      df <- switch(input$example,
                   "mtcars" = mtcars %>% rownames_to_column("model"),
                   "iris" = iris,
                   "chickwts" = chickwts,
                   "airquality" = airquality,
                   "ToothGrowth" = ToothGrowth,
                   NULL)
    }
    
    if (!is.null(df)) {
      as_tibble(df)
    } else {
      NULL
    }
  })
  
  # Initialize history when raw data loads
  observe({
    df <- raw_data()
    if (!is.null(df) && !rv$data_initialized) {
      rv$history <- list(df)
      rv$history_labels <- c("Data loaded")
      rv$current_index <- 1
      rv$data_initialized <- TRUE
    }
  })
  
  # Reset initialization flag when import type changes
  observeEvent(input$import_type, {
    rv$data_initialized <- FALSE
  })
  
  observeEvent(input$file, {
    rv$data_initialized <- FALSE
  })
  
  observeEvent(input$example, {
    rv$data_initialized <- FALSE
  })
  
  # URL loading
  observeEvent(input$load_url, {
    req(input$url_input)
    
    url <- trimws(input$url_input)
    
    if (url == "") {
      showNotification("Please enter a valid URL", type = "warning")
      return()
    }
    
    tryCatch({
      df <- read.csv(url, header = input$header, sep = input$sep, stringsAsFactors = FALSE)
      df <- as_tibble(df)
      
      rv$history <- list(df)
      rv$history_labels <- c("Data loaded from URL")
      rv$current_index <- 1
      rv$data_initialized <- TRUE
      
      showNotification("Data loaded successfully!", type = "message")
    }, error = function(e) {
      showNotification(paste("Error loading URL:", e$message), type = "error")
    })
  })
  
  # ===========================================================================
  # 2. DYNAMIC UI ELEMENTS
  # ===========================================================================
  
  # Column selection
  output$select_cols_ui <- renderUI({
    df <- current_data()
    req(df)
    selectizeInput("cols", "Select Columns:", choices = names(df), 
                   selected = names(df), multiple = TRUE,
                   options = list(plugins = list('remove_button')))
  })
  
  # Rename UI
  output$rename_ui <- renderUI({
    df <- current_data()
    req(df)
    
    tagList(
      selectInput("rename_col", "Column to Rename:", choices = names(df)),
      textInput("new_name", "New Name:", placeholder = "new_column_name")
    )
  })
  
  # Numeric filter variable
  output$filter_var_ui <- renderUI({
    df <- current_data()
    req(df)
    nums <- names(df)[sapply(df, is.numeric)]
    if (length(nums) == 0) return(NULL)
    selectInput("filter_var", "Filter by Numeric Column:", choices = c("None", nums))
  })
  
  # Numeric filter range
  output$filter_range_ui <- renderUI({
    df <- current_data()
    req(df, input$filter_var)
    if (input$filter_var == "None") return(NULL)
    
    var <- df[[input$filter_var]]
    if (!is.numeric(var)) return(NULL)
    
    min_val <- min(var, na.rm = TRUE)
    max_val <- max(var, na.rm = TRUE)
    
    # Determine appropriate step size based on data
    # Check if values are integers or have decimals
    if (all(var == floor(var), na.rm = TRUE)) {
      # Integer data
      step_size <- 1
    } else {
      # Decimal data - find appropriate precision
      range_size <- max_val - min_val
      if (range_size < 1) {
        step_size <- 0.01
      } else if (range_size < 10) {
        step_size <- 0.1
      } else if (range_size < 100) {
        step_size <- 0.5
      } else {
        step_size <- 1
      }
    }
    
    sliderInput("filter_range", paste("Range:"),
                min = min_val,
                max = max_val,
                value = c(min_val, max_val),
                step = step_size)
  })
  
  # Categorical filter variable
  output$cat_filter_var_ui <- renderUI({
    df <- current_data()
    req(df)
    cats <- names(df)[!sapply(df, is.numeric)]
    if (length(cats) == 0) return(NULL)
    selectInput("cat_filter_var", "Filter by Categorical Column:", choices = c("None", cats))
  })
  
  # Categorical filter values
  output$cat_filter_values_ui <- renderUI({
    df <- current_data()
    req(df, input$cat_filter_var)
    if (input$cat_filter_var == "None") return(NULL)
    
    vals <- unique(df[[input$cat_filter_var]])
    checkboxGroupInput("cat_filter_vals", "Select Values:", choices = vals, selected = vals)
  })
  
  # Outlier variable selection
  output$outlier_var_ui <- renderUI({
    df <- current_data()
    req(df)
    nums <- names(df)[sapply(df, is.numeric)]
    selectInput("outlier_var", "Column:", choices = nums)
  })
  
  # Sort variable
  output$sort_var_ui <- renderUI({
    df <- current_data()
    req(df)
    selectInput("sort_var", "Sort by Column:", choices = c("None", names(df)))
  })
  
  # Sort order
  output$sort_order_ui <- renderUI({
    req(input$sort_var)
    if (input$sort_var == "None") return(NULL)
    radioButtons("sort_order", NULL, 
                 choices = c("Ascending" = "asc", "Descending" = "desc"),
                 selected = "asc", inline = TRUE)
  })
  
  # === Visualization UI elements ===
  
  # X variable for plots
  output$plot_x_ui <- renderUI({
    df <- processed_data()
    req(df)
    
    # Different defaults based on plot type
    if (input$plot_type %in% c("histogram", "density", "boxplot", "violin")) {
      nums <- names(df)[sapply(df, is.numeric)]
      selectInput("plot_x", "X Variable:", choices = nums)
    } else if (input$plot_type == "bar") {
      cats <- names(df)[!sapply(df, is.numeric)]
      if (length(cats) == 0) cats <- names(df)
      selectInput("plot_x", "X Variable (Category):", choices = cats)
    } else if (input$plot_type == "heatmap") {
      return(NULL)  # Heatmap doesn't need X selection
    } else {
      selectInput("plot_x", "X Variable:", choices = names(df))
    }
  })
  
  # Y variable for plots (only for certain types)
  output$plot_y_ui <- renderUI({
    df <- processed_data()
    req(df)
    
    if (input$plot_type %in% c("scatter", "line")) {
      nums <- names(df)[sapply(df, is.numeric)]
      selectInput("plot_y", "Y Variable:", choices = nums)
    } else if (input$plot_type == "bar") {
      nums <- names(df)[sapply(df, is.numeric)]
      selectInput("plot_y", "Y Variable (Value):", choices = c("Count" = "_count_", nums))
    } else {
      return(NULL)
    }
  })
  
  # Color/Group variable for plots
  output$plot_color_ui <- renderUI({
    df <- processed_data()
    req(df)
    
    if (input$plot_type == "heatmap") {
      return(NULL)
    }
    
    selectInput("plot_color", "Color by (optional):", choices = c("None", names(df)))
  })
  
  # Group variable
  output$group_var_ui <- renderUI({
    df <- current_data()
    req(df)
    selectInput("group_var", "Group by:", choices = c("None", names(df)))
  })
  
  # Summary variable
  output$summary_var_ui <- renderUI({
    df <- current_data()
    req(df)
    nums <- names(df)[sapply(df, is.numeric)]
    selectInput("summary_var", "Summarize Column:", choices = nums)
  })
  
  # Outlier analysis tab selector
  output$outlier_select_ui <- renderUI({
    df <- current_data()
    req(df)
    nums <- names(df)[sapply(df, is.numeric)]
    selectInput("outlier_view_var", "Analyze Column:", choices = nums)
  })
  
  # ===========================================================================
  # 3. DATA WRANGLING OPERATIONS
  # ===========================================================================
  
  # Apply rename
  observeEvent(input$apply_rename, {
    df <- current_data()
    req(df, input$rename_col, input$new_name)
    
    new_name <- trimws(input$new_name)
    if (new_name == "") {
      showNotification("Please enter a new name", type = "warning")
      return()
    }
    
    # Check if new name already exists
    if (new_name %in% names(df) && new_name != input$rename_col) {
      showNotification("Column name already exists", type = "warning")
      return()
    }
    
    new_df <- df %>% rename(!!new_name := !!input$rename_col)
    add_to_history(new_df, paste("Renamed", input$rename_col, "to", new_name))
    showNotification("Column renamed!", type = "message")
  })
  
  # Apply calculated column
  observeEvent(input$add_calc_col, {
    df <- current_data()
    req(df, input$new_col_name, input$calc_expression)
    
    col_name <- trimws(input$new_col_name)
    expr <- trimws(input$calc_expression)
    
    if (col_name == "" || expr == "") {
      showNotification("Please fill in both fields", type = "warning")
      return()
    }
    
    if (col_name %in% names(df)) {
      showNotification("Column name already exists", type = "warning")
      return()
    }
    
    tryCatch({
      # Evaluate expression within the data frame context
      new_df <- df %>% mutate(!!col_name := eval(parse(text = expr)))
      add_to_history(new_df, paste("Added column:", col_name))
      showNotification("Column added successfully!", type = "message")
    }, error = function(e) {
      showNotification(paste("Expression error:", e$message), type = "error")
    })
  })
  
  # Apply outlier detection
  observeEvent(input$apply_outlier, {
    df <- current_data()
    req(df, input$outlier_var, input$iqr_multiplier)
    
    var_name <- input$outlier_var
    k <- input$iqr_multiplier
    
    x <- df[[var_name]]
    q1 <- quantile(x, 0.25, na.rm = TRUE)
    q3 <- quantile(x, 0.75, na.rm = TRUE)
    iqr <- q3 - q1
    lower <- q1 - k * iqr
    upper <- q3 + k * iqr
    
    is_outlier <- (x < lower | x > upper) & !is.na(x)
    
    if (input$outlier_action == "flag") {
      flag_col_name <- paste0(var_name, "_outlier")
      new_df <- df %>% mutate(!!flag_col_name := is_outlier)
      add_to_history(new_df, paste("Flagged outliers in", var_name))
    } else {
      new_df <- df %>% filter(!is_outlier)
      n_removed <- sum(is_outlier)
      add_to_history(new_df, paste("Removed", n_removed, "outliers from", var_name))
    }
    
    showNotification("Outlier detection applied!", type = "message")
  })
  
  # Apply NA removal (one-time action, recorded as an undoable history step)
  observeEvent(input$drop_na, {
    df <- current_data()
    req(df)

    n_before <- nrow(df)
    new_df <- drop_na(df)
    n_removed <- n_before - nrow(new_df)
    if (n_removed > 0) {
      add_to_history(new_df, paste("Removed", n_removed, "rows with NA"))
      showNotification(paste("Removed", n_removed, "rows with NA"), type = "message")
    } else {
      showNotification("No rows with NA to remove", type = "warning")
    }
  }, ignoreInit = TRUE)

  # Apply duplicate removal (one-time action, recorded as an undoable history step)
  observeEvent(input$remove_duplicates, {
    df <- current_data()
    req(df)

    n_before <- nrow(df)
    new_df <- distinct(df)
    n_removed <- n_before - nrow(new_df)
    if (n_removed > 0) {
      add_to_history(new_df, paste("Removed", n_removed, "duplicate rows"))
      showNotification(paste("Removed", n_removed, "duplicate rows"), type = "message")
    } else {
      showNotification("No duplicate rows found", type = "warning")
    }
  }, ignoreInit = TRUE)
  
  # ===========================================================================
  # 4. PROCESSED DATA (with filters and sorting applied)
  # ===========================================================================
  
  processed_data <- reactive({
    df <- current_data()
    req(df)
    
    # Column selection
    if (!is.null(input$cols) && length(input$cols) > 0) {
      # Only select columns that exist in current data
      valid_cols <- intersect(input$cols, names(df))
      if (length(valid_cols) > 0) {
        df <- df %>% select(all_of(valid_cols))
      }
    }
    
    # Numeric filter
    if (!is.null(input$filter_var) && input$filter_var != "None" && !is.null(input$filter_range)) {
      if (input$filter_var %in% names(df)) {
        df <- df %>%
          filter(.data[[input$filter_var]] >= input$filter_range[1],
                 .data[[input$filter_var]] <= input$filter_range[2])
      }
    }
    
    # Categorical filter
    if (!is.null(input$cat_filter_var) && input$cat_filter_var != "None" && !is.null(input$cat_filter_vals)) {
      if (input$cat_filter_var %in% names(df)) {
        df <- df %>%
          filter(.data[[input$cat_filter_var]] %in% input$cat_filter_vals)
      }
    }
    
    # Sorting
    if (!is.null(input$sort_var) && input$sort_var != "None") {
      if (input$sort_var %in% names(df)) {
        if (!is.null(input$sort_order) && input$sort_order == "desc") {
          df <- df %>% arrange(desc(.data[[input$sort_var]]))
        } else {
          df <- df %>% arrange(.data[[input$sort_var]])
        }
      }
    }
    
    df
  })
  
  # ===========================================================================
  # 5. SUMMARY STATISTICS
  # ===========================================================================
  
  summary_data <- reactive({
    df <- processed_data()
    req(df, input$summary_var, input$summary_fun)
    
    if (input$group_var == "None") {
      if (input$summary_fun == "n") {
        tibble(Statistic = "Count", Value = nrow(df))
      } else {
        fn <- match.fun(input$summary_fun)
        val <- fn(df[[input$summary_var]], na.rm = TRUE)
        tibble(Statistic = input$summary_fun, Value = round(val, 4))
      }
    } else {
      if (input$summary_fun == "n") {
        df %>%
          group_by(.data[[input$group_var]]) %>%
          tally(name = "Count") %>%
          ungroup()
      } else {
        fn <- match.fun(input$summary_fun)
        df %>%
          group_by(.data[[input$group_var]]) %>%
          summarise(Value = round(fn(.data[[input$summary_var]], na.rm = TRUE), 4), .groups = "drop")
      }
    }
  })
  
  # ===========================================================================
  # 6. UNDO/REDO FUNCTIONALITY
  # ===========================================================================
  
  observeEvent(input$undo_btn, {
    if (rv$current_index > 1) {
      rv$current_index <- rv$current_index - 1
      showNotification("Undo successful", type = "message", duration = 1)
    }
  })
  
  observeEvent(input$redo_btn, {
    if (rv$current_index < length(rv$history)) {
      rv$current_index <- rv$current_index + 1
      showNotification("Redo successful", type = "message", duration = 1)
    }
  })
  
  observeEvent(input$reset_btn, {
    if (length(rv$history) > 0) {
      rv$current_index <- 1
      rv$history <- rv$history[1]
      rv$history_labels <- rv$history_labels[1]
      showNotification("Reset to original data", type = "message")
    }
  })
  
  # History display
  output$history_display <- renderText({
    if (length(rv$history_labels) == 0) return("No history yet")
    
    labels <- rv$history_labels
    current <- rv$current_index
    
    display <- sapply(seq_along(labels), function(i) {
      marker <- if (i == current) " <-- current" else ""
      paste0(i, ". ", labels[i], marker)
    })
    
    paste(display, collapse = "\n")
  })
  
  # ===========================================================================
  # 7. OUTPUTS
  # ===========================================================================
  
  # --- Data Health Tab ---
  output$health_summary <- renderPrint({
    df <- original_data()
    if (is.null(df)) {
      cat("No data loaded. Please import a dataset.")
      return()
    }
    
    cat("Dimensions:", nrow(df), "rows x", ncol(df), "columns\n")
    cat("Total Missing (NA):", sum(is.na(df)), "\n")
    cat("Complete Rows:", sum(complete.cases(df)), "\n")
    cat("Duplicate Rows:", sum(duplicated(df)), "\n")
    cat("Memory Size:", format(object.size(df), units = "auto"), "\n")
  })
  
  output$col_types_summary <- renderPrint({
    df <- original_data()
    req(df)
    
    types <- sapply(df, function(x) class(x)[1])
    type_table <- table(types)
    
    cat("Column Types:\n")
    for (t in names(type_table)) {
      cat(paste0("  ", t, ": ", type_table[t], "\n"))
    }
    cat("\nDetails:\n")
    for (i in seq_along(types)) {
      cat(paste0("  ", names(types)[i], " (", types[i], ")\n"))
    }
  })
  
  output$na_plot <- renderPlot({
    df <- original_data()
    req(df)
    
    na_counts <- colSums(is.na(df))
    na_df <- data.frame(Column = names(na_counts), NAs = na_counts)
    
    ggplot(na_df, aes(x = reorder(Column, NAs), y = NAs)) +
      geom_col(fill = "#e74c3c") +
      coord_flip() +
      theme_minimal(base_size = 12) +
      labs(title = "Missing Values per Column", x = NULL, y = "Count")
  })
  
  output$dist_overview <- renderPlot({
    df <- original_data()
    req(df)
    
    nums <- names(df)[sapply(df, is.numeric)]
    if (length(nums) == 0) {
      plot.new()
      text(0.5, 0.5, "No numeric columns", cex = 1.5)
      return()
    }
    
    # Take first 4 numeric columns
    nums <- nums[1:min(4, length(nums))]
    
    df_long <- df %>%
      select(all_of(nums)) %>%
      pivot_longer(everything(), names_to = "Variable", values_to = "Value")
    
    ggplot(df_long, aes(x = Value)) +
      geom_histogram(fill = "#3498db", bins = 30, alpha = 0.7) +
      facet_wrap(~ Variable, scales = "free") +
      theme_minimal(base_size = 11) +
      labs(title = "Numeric Column Distributions", x = NULL, y = "Count")
  })
  
  # --- Main Visualization Tab ---
  output$main_plot <- renderPlot({
    df <- processed_data()
    req(df, input$plot_type)
    
    # Get color variable if selected
    color_var <- if (!is.null(input$plot_color) && input$plot_color != "None") input$plot_color else NULL
    
    # Create plot based on type
    p <- switch(input$plot_type,
      
      "histogram" = {
        req(input$plot_x)
        if (!is.null(color_var)) {
          ggplot(df, aes(x = .data[[input$plot_x]], fill = factor(.data[[color_var]]))) +
            geom_histogram(bins = 30, alpha = 0.7, position = "identity") +
            labs(fill = color_var)
        } else {
          ggplot(df, aes(x = .data[[input$plot_x]])) +
            geom_histogram(bins = 30, fill = "#3498db", alpha = 0.7)
        }
      },
      
      "density" = {
        req(input$plot_x)
        if (!is.null(color_var)) {
          ggplot(df, aes(x = .data[[input$plot_x]], fill = factor(.data[[color_var]]))) +
            geom_density(alpha = 0.5) +
            labs(fill = color_var)
        } else {
          ggplot(df, aes(x = .data[[input$plot_x]])) +
            geom_density(fill = "#2ecc71", alpha = 0.7)
        }
      },
      
      "boxplot" = {
        req(input$plot_x)
        if (!is.null(color_var)) {
          ggplot(df, aes(x = factor(.data[[color_var]]), y = .data[[input$plot_x]], fill = factor(.data[[color_var]]))) +
            geom_boxplot(alpha = 0.7) +
            labs(x = color_var, fill = color_var)
        } else {
          ggplot(df, aes(y = .data[[input$plot_x]])) +
            geom_boxplot(fill = "#9b59b6", alpha = 0.7)
        }
      },
      
      "violin" = {
        req(input$plot_x)
        if (!is.null(color_var)) {
          ggplot(df, aes(x = factor(.data[[color_var]]), y = .data[[input$plot_x]], fill = factor(.data[[color_var]]))) +
            geom_violin(alpha = 0.7) +
            geom_boxplot(width = 0.1, alpha = 0.8) +
            labs(x = color_var, fill = color_var)
        } else {
          ggplot(df, aes(x = "", y = .data[[input$plot_x]])) +
            geom_violin(fill = "#e74c3c", alpha = 0.7) +
            geom_boxplot(width = 0.1, alpha = 0.8)
        }
      },
      
      "scatter" = {
        req(input$plot_x, input$plot_y)
        if (!is.null(color_var)) {
          ggplot(df, aes(x = .data[[input$plot_x]], y = .data[[input$plot_y]], color = factor(.data[[color_var]]))) +
            geom_point(alpha = 0.7, size = 2) +
            labs(color = color_var)
        } else {
          ggplot(df, aes(x = .data[[input$plot_x]], y = .data[[input$plot_y]])) +
            geom_point(color = "#3498db", alpha = 0.7, size = 2)
        }
      },
      
      "line" = {
        req(input$plot_x, input$plot_y)
        if (!is.null(color_var)) {
          ggplot(df, aes(x = .data[[input$plot_x]], y = .data[[input$plot_y]], color = factor(.data[[color_var]]))) +
            geom_line(size = 1) +
            geom_point(size = 2) +
            labs(color = color_var)
        } else {
          ggplot(df, aes(x = .data[[input$plot_x]], y = .data[[input$plot_y]])) +
            geom_line(color = "#e67e22", size = 1) +
            geom_point(color = "#e67e22", size = 2)
        }
      },
      
      "bar" = {
        req(input$plot_x)
        if (!is.null(input$plot_y) && input$plot_y != "_count_") {
          # Bar chart with values
          if (!is.null(color_var)) {
            ggplot(df, aes(x = .data[[input$plot_x]], y = .data[[input$plot_y]], fill = factor(.data[[color_var]]))) +
              geom_col(position = "dodge", alpha = 0.8) +
              labs(fill = color_var)
          } else {
            ggplot(df, aes(x = .data[[input$plot_x]], y = .data[[input$plot_y]])) +
              geom_col(fill = "#1abc9c", alpha = 0.8)
          }
        } else {
          # Count bar chart
          if (!is.null(color_var)) {
            ggplot(df, aes(x = .data[[input$plot_x]], fill = factor(.data[[color_var]]))) +
              geom_bar(position = "dodge", alpha = 0.8) +
              labs(fill = color_var, y = "Count")
          } else {
            ggplot(df, aes(x = .data[[input$plot_x]])) +
              geom_bar(fill = "#1abc9c", alpha = 0.8) +
              labs(y = "Count")
          }
        }
      },
      
      "heatmap" = {
        # Correlation heatmap for numeric variables
        nums <- names(df)[sapply(df, is.numeric)]
        validate(need(length(nums) >= 2, "Need at least 2 numeric columns for correlation heatmap"))
        
        cor_matrix <- cor(df[nums], use = "pairwise.complete.obs")
        cor_df <- as.data.frame(as.table(cor_matrix))
        names(cor_df) <- c("Var1", "Var2", "Correlation")
        
        ggplot(cor_df, aes(x = Var1, y = Var2, fill = Correlation)) +
          geom_tile(color = "white") +
          geom_text(aes(label = round(Correlation, 2)), size = 3) +
          scale_fill_gradient2(low = "#e74c3c", mid = "white", high = "#3498db", midpoint = 0, limits = c(-1, 1)) +
          theme(axis.text.x = element_text(angle = 45, hjust = 1))
      }
    )
    
    # Add common theme and title
    p + theme_minimal(base_size = 14) +
      labs(title = paste(tools::toTitleCase(gsub("_", " ", input$plot_type)), "Plot"))
  })
  
  # --- Data Preview Tab ---
  output$data_dims <- renderText({
    df <- if (input$show_raw) original_data() else processed_data()
    req(df)
    paste("Showing", nrow(df), "rows and", ncol(df), "columns")
  })
  
  output$data_table <- renderDT({
    df <- if (input$show_raw) original_data() else processed_data()
    req(df)
    
    # Check if there are outlier flag columns
    outlier_cols <- grep("_outlier$", names(df), value = TRUE)
    
    if (length(outlier_cols) > 0) {
      # Create the datatable with styling
      dt <- datatable(df, 
                options = list(pageLength = 15, scrollX = TRUE),
                rownames = FALSE)
      
      # For each outlier flag column, highlight the corresponding data column
      for (flag_col in outlier_cols) {
        # Get the original column name (remove "_outlier" suffix)
        data_col <- sub("_outlier$", "", flag_col)
        
        if (data_col %in% names(df)) {
          # Add formatting: highlight data cell if outlier is TRUE
          dt <- dt %>%
            formatStyle(
              columns = data_col,
              valueColumns = flag_col,
              backgroundColor = styleEqual(c(TRUE, FALSE), c('#ffcccc', 'transparent'))
            ) %>%
            formatStyle(
              columns = flag_col,
              backgroundColor = styleEqual(c(TRUE, FALSE), c('#ffcccc', 'transparent'))
            )
        }
      }
      
      dt
    } else {
      datatable(df, 
                options = list(pageLength = 15, scrollX = TRUE),
                rownames = FALSE)
    }
  })
  
  # --- Summary Tab ---
  output$summary_table <- renderDT({
    datatable(summary_data(), options = list(dom = 't'), rownames = FALSE)
  })
  
  output$summary_plot <- renderPlot({
    res <- summary_data()
    req(nrow(res) > 0)
    
    if (input$group_var != "None") {
      ggplot(res, aes(x = .data[[names(res)[1]]], y = .data[[names(res)[2]]])) +
        geom_col(fill = "#3498db") +
        theme_minimal(base_size = 12) +
        labs(title = paste(input$summary_fun, "of", input$summary_var, "by", input$group_var),
             x = input$group_var, y = input$summary_fun) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    } else {
      df <- processed_data()
      ggplot(df, aes(x = .data[[input$summary_var]])) +
        geom_histogram(fill = "#2ecc71", bins = 30, alpha = 0.7) +
        geom_vline(aes(xintercept = mean(.data[[input$summary_var]], na.rm = TRUE)),
                   color = "red", linetype = "dashed", size = 1) +
        theme_minimal(base_size = 12) +
        labs(title = paste("Distribution of", input$summary_var),
             subtitle = "Red line = mean",
             x = input$summary_var, y = "Count")
    }
  })
  
  # --- Outlier Analysis Tab ---
  output$outlier_boxplot <- renderPlot({
    df <- processed_data()
    req(df, input$outlier_view_var)
    
    ggplot(df, aes(y = .data[[input$outlier_view_var]])) +
      geom_boxplot(fill = "#9b59b6", alpha = 0.6, width = 0.5) +
      theme_minimal(base_size = 12) +
      labs(title = paste("Boxplot of", input$outlier_view_var),
           y = input$outlier_view_var)
  })
  
  output$outlier_stats <- renderPrint({
    df <- processed_data()
    req(df, input$outlier_view_var)
    
    x <- df[[input$outlier_view_var]]
    x <- x[!is.na(x)]
    
    q1 <- quantile(x, 0.25)
    q3 <- quantile(x, 0.75)
    iqr <- q3 - q1
    lower <- q1 - 1.5 * iqr
    upper <- q3 + 1.5 * iqr
    
    outliers <- x[x < lower | x > upper]
    
    cat("Summary for", input$outlier_view_var, "\n")
    cat("========================\n")
    cat("Q1 (25%):", round(q1, 3), "\n")
    cat("Q3 (75%):", round(q3, 3), "\n")
    cat("IQR:", round(iqr, 3), "\n")
    cat("Lower fence:", round(lower, 3), "\n")
    cat("Upper fence:", round(upper, 3), "\n")
    cat("------------------------\n")
    cat("Potential outliers:", length(outliers), "\n")
    if (length(outliers) > 0 && length(outliers) <= 10) {
      cat("Values:", paste(round(outliers, 2), collapse = ", "), "\n")
    }
  })
  
  output$outlier_table <- renderDT({
    df <- processed_data()
    req(df, input$outlier_view_var)
    
    x <- df[[input$outlier_view_var]]
    q1 <- quantile(x, 0.25, na.rm = TRUE)
    q3 <- quantile(x, 0.75, na.rm = TRUE)
    iqr <- q3 - q1
    lower <- q1 - 1.5 * iqr
    upper <- q3 + 1.5 * iqr
    
    outlier_rows <- df %>%
      filter(.data[[input$outlier_view_var]] < lower | .data[[input$outlier_view_var]] > upper)
    
    datatable(outlier_rows, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  # ===========================================================================
  # 8. DOWNLOAD HANDLER
  # ===========================================================================
  
  output$downloadData <- downloadHandler(
    filename = function() {
      paste0("wrangled_data_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    },
    content = function(file) {
      write.csv(processed_data(), file, row.names = FALSE)
    }
  )
}

# =============================================================================
# RUN THE APP
# =============================================================================
shinyApp(ui, server)


