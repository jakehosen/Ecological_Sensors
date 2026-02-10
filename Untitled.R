library(shiny)
library(shinydashboard)
library(DT)
library(ggplot2)
library(plotly)
library(dplyr)
library(lubridate)
library(httr)
library(jsonlite)

# Include the fetch function from previous code
fetch <- function(query, target, secret_key) {
  data <- list(
    auth = list(
      target = target,
      authtype = "secret",
      secret_key = secret_key
    ),
    request = query
  )
  
  addr <- 'https://api.streamci.org/query'
  res <- POST(addr, 
              body = toJSON(data, auto_unbox = TRUE), 
              add_headers('Content-Type' = 'application/json'))
  
  ndjson_text <- content(res, "text", encoding = "UTF-8")
  lines <- strsplit(trimws(ndjson_text), "\n")[[1]]
  json_array <- lapply(lines, function(line) fromJSON(line, flatten = TRUE))
  
  return(json_array)
}

# Data fetching function with custom date range
get_spectral_data <- function(start_date, end_date) {
  target <- "waterbear"
  secret_key <- "uRSGDmkla+B*e3MFoiQ9#oSZ2tOzn3j5"
  query <- list(
    method = "query",
    query = list()
  )
  
  # Format dates for the API
  sdt <- paste0(format(as.POSIXct(start_date), "%Y-%m-%dT%H:%M:%OS3", tz = "UTC"), "Z")
  edt <- paste0(format(as.POSIXct(end_date) + days(1) - seconds(1), "%Y-%m-%dT%H:%M:%OS3", tz = "UTC"), "Z")
  
  query$query <- list(published_at = list("$gte" = sdt, "$lt" = edt))
  
  tryCatch({
    results <- fetch(query, target, secret_key)
    
    if (length(results) > 0) {
      df <- bind_rows(results)
      df <- df %>%
        mutate(across(everything(), ~ if(is.list(.x)) unlist(.x) else .x))
      
      # Convert published_at to proper datetime and remove time_h
      df <- df %>%
        mutate(published_at = as.POSIXct(published_at, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")) %>%
        select(-time_h)
      
      return(df)
    } else {
      return(data.frame())
    }
  }, error = function(e) {
    message("Error fetching data: ", e$message)
    return(data.frame())
  })
}

# Define UI
ui <- dashboardPage(
  dashboardHeader(title = "Spectral Band Data Viewer"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Data Table", tabName = "table", icon = icon("table")),
      menuItem("Band Analysis", tabName = "bands", icon = icon("line-chart")),
      menuItem("Device Comparison", tabName = "devices", icon = icon("sitemap"))
    ),
    
    # Date Range Controls
    h4("Data Controls", style = "color: white; margin-left: 15px;"),
    div(style = "margin: 15px;",
        dateRangeInput("date_range", 
                       "Select Date Range:",
                       start = Sys.Date() - 7,
                       end = Sys.Date(),
                       max = Sys.Date(),
                       format = "yyyy-mm-dd"),
        
        actionButton("fetch_data", "Fetch Data", 
                     icon = icon("download"), 
                     class = "btn-success", 
                     width = "100%"),
        
        br(), br(),
        textOutput("data_status"),
        br(),
        textOutput("last_fetch")
    )
  ),
  
  dashboardBody(
    # Add loading spinner CSS
    tags$head(
      tags$style(HTML("
        .loading-spinner {
          border: 4px solid #f3f3f3;
          border-top: 4px solid #3498db;
          border-radius: 50%;
          width: 30px;
          height: 30px;
          animation: spin 2s linear infinite;
          margin: auto;
        }
        @keyframes spin {
          0% { transform: rotate(0deg); }
          100% { transform: rotate(360deg); }
        }
      "))
    ),
    
    tabItems(
      # Data Table Tab
      tabItem(tabName = "table",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = TRUE,
                    title = "Spectral Data Table",
                    conditionalPanel(
                      condition = "input.fetch_data == 0",
                      div(class = "text-center", style = "padding: 50px;",
                          h4("Select a date range and click 'Fetch Data' to load spectral data"),
                          icon("calendar", class = "fa-3x", style = "color: #ccc;")
                      )
                    ),
                    conditionalPanel(
                      condition = "input.fetch_data > 0",
                      DTOutput("data_table")
                    )
                )
              ),
              fluidRow(
                box(width = 6, status = "info",
                    title = "Summary Statistics",
                    verbatimTextOutput("summary_stats")
                ),
                box(width = 6, status = "info", 
                    title = "Device Count",
                    plotOutput("device_count")
                )
              )
      ),
      
      # Band Analysis Tab  
      tabItem(tabName = "bands",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = TRUE,
                    title = "Controls",
                    selectInput("selected_device", "Select Device:", 
                                choices = NULL, selected = NULL, multiple = TRUE),
                    checkboxGroupInput("selected_bands", "Select Bands:",
                                       choices = c("band_r", "band_s", "band_t", 
                                                   "band_u", "band_v", "band_w"),
                                       selected = c("band_r", "band_s", "band_t", 
                                                    "band_u", "band_v", "band_w"),
                                       inline = TRUE)
                )
              ),
              fluidRow(
                box(width = 12, status = "success", solidHeader = TRUE,
                    title = "Spectral Band Values Over Time",
                    conditionalPanel(
                      condition = "input.fetch_data == 0",
                      div(class = "text-center", style = "padding: 50px;",
                          h4("No data loaded. Please fetch data first."),
                          icon("line-chart", class = "fa-3x", style = "color: #ccc;")
                      )
                    ),
                    conditionalPanel(
                      condition = "input.fetch_data > 0",
                      plotlyOutput("time_series_plot", height = "400px")
                    )
                )
              ),
              fluidRow(
                box(width = 6, status = "warning", solidHeader = TRUE,
                    title = "Band Value Distribution", 
                    plotOutput("band_histogram")
                ),
                box(width = 6, status = "warning", solidHeader = TRUE,
                    title = "Band Correlation Heatmap",
                    plotOutput("correlation_plot")
                )
              )
      ),
      
      # Device Comparison Tab
      tabItem(tabName = "devices",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = TRUE,
                    title = "Device Comparison",
                    conditionalPanel(
                      condition = "input.fetch_data == 0",
                      div(class = "text-center", style = "padding: 50px;",
                          h4("No data loaded. Please fetch data first."),
                          icon("sitemap", class = "fa-3x", style = "color: #ccc;")
                      )
                    ),
                    conditionalPanel(
                      condition = "input.fetch_data > 0",
                      plotlyOutput("device_comparison", height = "500px")
                    )
                )
              ),
              fluidRow(
                box(width = 6, status = "info", solidHeader = TRUE,
                    title = "Average Band Values by Device",
                    plotOutput("device_averages")
                ),
                box(width = 6, status = "info", solidHeader = TRUE,
                    title = "Device Activity Timeline", 
                    plotOutput("device_timeline")
                )
              )
      )
    )
  )
)

# Define Server
server <- function(input, output, session) {
  # Reactive values
  spectral_data <- reactiveVal(data.frame())
  is_loading <- reactiveVal(FALSE)
  
  # Fetch data when button is clicked
  observeEvent(input$fetch_data, {
    is_loading(TRUE)
    
    # Show loading message
    showNotification("Fetching data...", type = "message", duration = NULL, id = "loading")
    
    # Validate date range
    if (is.null(input$date_range) || length(input$date_range) != 2) {
      showNotification("Please select a valid date range", type = "error")
      is_loading(FALSE)
      return()
    }
    
    start_date <- input$date_range[1]
    end_date <- input$date_range[2]
    
    if (start_date > end_date) {
      showNotification("Start date must be before end date", type = "error")
      is_loading(FALSE)
      return()
    }
    
    # Fetch data
    tryCatch({
      data <- get_spectral_data(start_date, end_date)
      spectral_data(data)
      
      if (nrow(data) > 0) {
        showNotification(paste("Successfully loaded", nrow(data), "records"), 
                         type = "success", duration = 3)
      } else {
        showNotification("No data found for the selected date range", 
                         type = "warning", duration = 5)
      }
    }, error = function(e) {
      showNotification(paste("Error fetching data:", e$message), 
                       type = "error", duration = 10)
    })
    
    removeNotification("loading")
    is_loading(FALSE)
  })
  
  # Update device choices when data changes
  observe({
    data <- spectral_data()
    if (nrow(data) > 0) {
      choices <- unique(data$device_id)
      updateSelectInput(session, "selected_device", choices = choices, 
                        selected = choices)
    } else {
      updateSelectInput(session, "selected_device", choices = character(0))
    }
  })
  
  # Filtered data based on selections
  filtered_data <- reactive({
    data <- spectral_data()
    if (nrow(data) == 0) return(data)
    
    if (!is.null(input$selected_device) && length(input$selected_device) > 0) {
      data <- data %>% filter(device_id %in% input$selected_device)
    }
    
    return(data)
  })
  
  # Data status
  output$data_status <- renderText({
    data <- spectral_data()
    if (is_loading()) {
      "Loading..."
    } else if (nrow(data) > 0) {
      paste(nrow(data), "records loaded")
    } else {
      "No data loaded"
    }
  })
  
  # Last fetch time
  output$last_fetch <- renderText({
    input$fetch_data  # Depend on fetch button
    if (input$fetch_data > 0) {
      paste("Last fetch:", format(Sys.time(), "%H:%M:%S"))
    }
  })
  
  # Data Table
  output$data_table <- renderDT({
    data <- spectral_data()
    if (nrow(data) == 0) return(NULL)
    datatable(data, options = list(scrollX = TRUE, pageLength = 15))
  })
  
  # Summary Statistics
  output$summary_stats <- renderText({
    data <- spectral_data()
    if (nrow(data) == 0) return("No data available")
    
    date_range <- if (nrow(data) > 1) {
      paste(format(min(data$published_at), "%Y-%m-%d %H:%M"), 
            "to", format(max(data$published_at), "%Y-%m-%d %H:%M"))
    } else {
      format(data$published_at[1], "%Y-%m-%d %H:%M")
    }
    
    paste(
      "Total Records:", nrow(data), "\n",
      "Unique Devices:", length(unique(data$device_id)), "\n",
      "Date Range:", date_range, "\n",
      "Bands Available: 6 (band_r through band_w)"
    )
  })
  
  # Device Count Plot
  output$device_count <- renderPlot({
    data <- spectral_data()
    if (nrow(data) == 0) return(NULL)
    
    data %>%
      count(device_id) %>%
      ggplot(aes(x = reorder(device_id, n), y = n)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      labs(x = "Device ID", y = "Number of Records") +
      theme_minimal()
  })
  
  # Time Series Plot
  output$time_series_plot <- renderPlotly({
    data <- filtered_data()
    if (nrow(data) == 0 || is.null(input$selected_bands)) return(NULL)
    
    # Reshape data for plotting
    plot_data <- data %>%
      select(all_of(c("published_at", "device_id", input$selected_bands))) %>%
      tidyr::pivot_longer(cols = input$selected_bands, names_to = "band", values_to = "value")
    
    p <- plot_data %>%
      ggplot(aes(x = published_at, y = value, color = band)) +
      geom_line() +
      geom_point() +
      facet_wrap(~ device_id, scales = "free_y") +
      labs(x = "Time", y = "Band Value", color = "Spectral Band") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  # Band Histogram
  output$band_histogram <- renderPlot({
    data <- filtered_data()
    if (nrow(data) == 0 || is.null(input$selected_bands)) return(NULL)
    
    plot_data <- data %>%
      select(all_of(input$selected_bands)) %>%
      tidyr::pivot_longer(everything(), names_to = "band", values_to = "value")
    
    ggplot(plot_data, aes(x = value, fill = band)) +
      geom_histogram(alpha = 0.7, bins = 20) +
      facet_wrap(~ band, scales = "free") +
      labs(x = "Band Value", y = "Frequency") +
      theme_minimal() +
      theme(legend.position = "none")
  })
  
  # Correlation Plot
  output$correlation_plot <- renderPlot({
    data <- filtered_data()
    if (nrow(data) == 0) return(NULL)
    
    band_data <- data %>% select(starts_with("band_"))
    if (ncol(band_data) < 2) return(NULL)
    
    cor_matrix <- cor(band_data, use = "complete.obs")
    
    # Convert to long format for ggplot
    cor_data <- expand.grid(Band1 = rownames(cor_matrix), Band2 = colnames(cor_matrix))
    cor_data$Correlation <- as.vector(cor_matrix)
    
    ggplot(cor_data, aes(Band1, Band2, fill = Correlation)) +
      geom_tile() +
      scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
      labs(title = "Band Correlation Matrix")
  })
  
  # Device Comparison
  output$device_comparison <- renderPlotly({
    data <- spectral_data()
    if (nrow(data) == 0) return(NULL)
    
    plot_data <- data %>%
      select(device_id, starts_with("band_")) %>%
      tidyr::pivot_longer(cols = starts_with("band_"), names_to = "band", values_to = "value")
    
    p <- ggplot(plot_data, aes(x = device_id, y = value, fill = band)) +
      geom_boxplot() +
      facet_wrap(~ band, scales = "free_y") +
      labs(x = "Device ID", y = "Band Value") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
    
    ggplotly(p)
  })
  
  # Device Averages
  output$device_averages <- renderPlot({
    data <- spectral_data()
    if (nrow(data) == 0) return(NULL)
    
    avg_data <- data %>%
      group_by(device_id) %>%
      summarise(across(starts_with("band_"), mean, na.rm = TRUE), .groups = "drop") %>%
      tidyr::pivot_longer(cols = starts_with("band_"), names_to = "band", values_to = "avg_value")
    
    ggplot(avg_data, aes(x = band, y = avg_value, fill = device_id)) +
      geom_col(position = "dodge") +
      labs(x = "Spectral Band", y = "Average Value", fill = "Device ID") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  # Device Timeline
  output$device_timeline <- renderPlot({
    data <- spectral_data()
    if (nrow(data) == 0) return(NULL)
    
    ggplot(data, aes(x = published_at, y = device_id, color = device_id)) +
      geom_point(size = 3) +
      labs(x = "Time", y = "Device ID", color = "Device ID") +
      theme_minimal() +
      theme(legend.position = "none")
  })
}

# Run the application
shinyApp(ui = ui, server = server)