# Group 4
# IT 030 - IT33S6
# July 2, 2025
# Ms. Nila D. Santiago
# Final Project - Wastewater Watch: Predictive Analytics for Early Detection of SARS-CoV-2 Trends Using CDC NWSS Data

# --- 1. Install and Load Necessary R Packages ---
if (!requireNamespace("shiny", quietly = TRUE)) {
  install.packages("shiny")
}
if (!requireNamespace("shinydashboard", quietly = TRUE)) {
  install.packages("shinydashboard")
}
if (!requireNamespace("httr", quietly = TRUE)) {
  install.packages("httr")
}
if (!requireNamespace("jsonlite", quietly = TRUE)) {
  install.packages("jsonlite")
}
if (!requireNamespace("readr", quietly = TRUE)) {
  install.packages("readr")
}
if (!requireNamespace("dplyr", quietly = TRUE)) {
  install.packages("dplyr")
}
if (!requireNamespace("lubridate", quietly = TRUE)) {
  install.packages("lubridate")
}
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}
if (!requireNamespace("plotly", quietly = TRUE)) {
  install.packages("plotly")
}
if (!requireNamespace("leaflet", quietly = TRUE)) {
  install.packages("leaflet")
}
if (!requireNamespace("dygraphs", quietly = TRUE)) {
  install.packages("dygraphs")
}
if (!requireNamespace("xts", quietly = TRUE)) {
  install.packages("xts")
}
if (!requireNamespace("corrplot", quietly = TRUE)) {
  install.packages("corrplot")
}
if (!requireNamespace("DT", quietly = TRUE)) {
  install.packages("DT")
}


# Load the packages into the current R session
library(shiny)
library(shinydashboard)
library(httr)
library(jsonlite)
library(readr)
library(dplyr)
library(lubridate)
library(ggplot2)
library(plotly)
library(leaflet)
library(dygraphs)
library(xts)
library(corrplot)
library(DT)

message("All necessary R packages loaded for Shiny dashboard.")

# --- Global Data Acquisition and Cleaning (Run once when app starts) ---
# Define API Endpoint
api_base_url <- "https://data.cdc.gov/resource/2ew6-ywp6.json"
request_url <- paste0(api_base_url, "?$limit=10000")

message("\n--- Global Data Acquisition Starting ---")
message(paste("Attempting to retrieve data from:", request_url))

cdc_wastewater_df_raw <- NULL

tryCatch({
  response <- GET(request_url)
  if (http_status(response)$category == "Success") {
    json_content <- content(response, "text", encoding = "UTF-8")
    parsed_data <- fromJSON(json_content, flatten = TRUE)
    if (is.data.frame(parsed_data)) {
      cdc_wastewater_df_raw <- parsed_data
      message(paste("Acquired raw data has", nrow(cdc_wastewater_df_raw), "rows and", ncol(cdc_wastewater_df_raw), "columns."))
    } else {
      stop("Parsed data is not a data frame.")
    }
  } else {
    stop(paste("HTTP Error:", http_status(response)$reason, "| Status Code:", status_code(response)))
  }
}, error = function(e) {
  message("An error occurred during global data acquisition:")
  message(e$message)
  cdc_wastewater_df_raw <- NULL
})

message("--- Global Data Acquisition Complete ---")


# --- Global Data Cleaning and Transformation ---
cdc_wastewater_df_cleaned <- NULL

if (!is.null(cdc_wastewater_df_raw) && nrow(cdc_wastewater_df_raw) > 0) {
  message("\n--- Global Data Cleaning and Transformation Starting ---")
  
  cdc_wastewater_df_cleaned <- cdc_wastewater_df_raw %>%
    mutate(
      date_start = ymd(date_start),
      date_end = ymd(date_end),
      first_sample_date = ymd(first_sample_date),
      ptc_15d = as.numeric(ptc_15d),
      detect_prop_15d = as.numeric(detect_prop_15d),
      percentile = as.numeric(percentile),
      population_served = as.numeric(population_served),
      wwtp_id = as.character(wwtp_id),
      county_fips = as.character(county_fips),
      sample_location_specify = as.character(sample_location_specify),
      wwtp_jurisdiction = as.factor(wwtp_jurisdiction),
      reporting_jurisdiction = as.factor(reporting_jurisdiction),
      sample_location = as.factor(sample_location),
      sampling_prior = as.factor(sampling_prior)
    )
  
  # Report missing values (for console output, not dashboard display)
  missing_values_summary <- colSums(is.na(cdc_wastewater_df_cleaned))
  missing_values_summary <- missing_values_summary[missing_values_summary > 0]
  if (length(missing_values_summary) > 0) {
    message("\nMissing values detected after global cleaning:")
    print(missing_values_summary)
  } else {
    message("\nNo missing values detected after global cleaning.")
  }
  
  message("--- Global Data Cleaning and Transformation Complete ---")
} else {
  message("No raw data acquired. Skipping global cleaning.")
}

# Define choices for dropdowns if data is available
jurisdiction_choices <- if (!is.null(cdc_wastewater_df_cleaned)) {
  sort(levels(cdc_wastewater_df_cleaned$wwtp_jurisdiction))
} else {
  c("No Data Available")
}

# --- Shiny UI (User Interface) ---
# Implements 
# "1. Intuitive Layout with Side Panels for Filters"
# "2. Tabbed Navigation for Different Views"
ui <- dashboardPage(
  dashboardHeader(title = "Wastewater Watch Dashboard"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Dashboard", tabName = "dashboard", icon = icon("dashboard")),
      menuItem("Raw Data", tabName = "raw_data", icon = icon("table"))
    ),
    tagList(
      selectInput("jurisdiction_select",
                  "Select Jurisdiction:",
                  choices = jurisdiction_choices,
                  selected = if ("Maryland" %in% jurisdiction_choices) "Maryland" else jurisdiction_choices[1]),
      dateRangeInput("date_range",
                     "Select Date Range:",
                     start = if(!is.null(cdc_wastewater_df_cleaned)) min(cdc_wastewater_df_cleaned$date_start, na.rm = TRUE) else Sys.Date() - 365,
                     end = if(!is.null(cdc_wastewater_df_cleaned)) max(cdc_wastewater_df_cleaned$date_start, na.rm = TRUE) else Sys.Date(),
                     min = if(!is.null(cdc_wastewater_df_cleaned)) min(cdc_wastewater_df_cleaned$date_start, na.rm = TRUE) else Sys.Date() - 730,
                     max = if(!is.null(cdc_wastewater_df_cleaned)) max(cdc_wastewater_df_cleaned$date_start, na.rm = TRUE) else Sys.Date() + 30
      )
    )
  ),
  dashboardBody(
    tabItems(
      # --- Dashboard Tab: "3. Interactive Charts for Deeper Exploration" ---
      tabItem(tabName = "dashboard",
              fluidRow(
                # Interactive Time-Series Plot (Percentile)
                box(title = "SARS-CoV-2 Wastewater Percentile Over Time", status = "primary", solidHeader = TRUE,
                    plotlyOutput("percentile_trend_plot")),
                # Interactive Time-Series Plot (Percent Change)
                box(title = "15-Day Percent Change in SARS-CoV-2 RNA Levels Over Time", status = "primary", solidHeader = TRUE,
                    dygraphOutput("ptc_trend_dygraph"))
              ),
              fluidRow(
                # Interactive Box Plot (Percentile by Jurisdiction)
                box(title = "Distribution of SARS-CoV-2 Wastewater Percentile by Jurisdiction", status = "primary", solidHeader = TRUE,
                    plotlyOutput("percentile_by_jurisdiction_plot")),
                # Interactive Bar Plot (Detection Prop. by Sample Location)
                box(title = "Average 15-Day Detection Proportion by Sample Location", status = "primary", solidHeader = TRUE,
                    plotlyOutput("detect_prop_by_location_plot"))
              ),
              fluidRow(
                # Static Correlation Matrix Plot
                box(title = "Correlation Matrix of Numerical Wastewater Metrics", status = "primary", solidHeader = TRUE,
                    plotOutput("correlation_matrix_plot")),
                # Interactive Scatter Plot
                box(title = "Scatter Plot: 15-Day Percent Change vs. Percentile", status = "primary", solidHeader = TRUE,
                    plotlyOutput("scatter_ptc_percentile_plot"))
              ),
              # Placeholder for Leaflet Map
              fluidRow(
                box(title = "Wastewater Sampling Sites Map (Placeholder)", status = "info", solidHeader = TRUE, width = 12,
                    leafletOutput("site_map"))
              )
      ),
      # --- Raw Data Tab: For transparency and data inspection ---
      tabItem(tabName = "raw_data",
              fluidRow(
                box(title = "Cleaned Wastewater Data Table", status = "primary", solidHeader = TRUE, width = 12,
                    DT::dataTableOutput("cleaned_data_table"))
              )
      )
    )
  ))

# --- Shiny Server Logic ---
server <- function(input, output, session) {
  
  # Reactive expression for filtered data
  filtered_data <- reactive({
    req(cdc_wastewater_df_cleaned)
    
    data <- cdc_wastewater_df_cleaned %>%
      filter(wwtp_jurisdiction == input$jurisdiction_select,
             date_start >= input$date_range[1],
             date_start <= input$date_range[2])
    
    data_for_trends <- data %>%
      group_by(key_plot_id, date_start) %>%
      summarise(
        avg_percentile = mean(percentile, na.rm = TRUE),
        avg_ptc_15d = mean(ptc_15d, na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      arrange(key_plot_id, date_start)
    
    return(list(full_data = data, trends_data = data_for_trends))
  })
  
  # --- Output 1: Percentile Trend Plot (Interactive with Plotly) ---
  output$percentile_trend_plot <- renderPlotly({
    req(filtered_data()$trends_data)
    plot_data <- filtered_data()$trends_data
    
    if (nrow(plot_data) == 0) {
      return(ggplotly(ggplot() + annotate("text", x = 0.5, y = 0.5, label = "No data for selected filters.", size = 6) + theme_void()))
    }
    
    p <- ggplot(plot_data, aes(x = date_start, y = avg_percentile, color = key_plot_id,
                               text = paste("Site:", key_plot_id, "<br>Date:", date_start, "<br>Percentile:", round(avg_percentile, 2)))) +
      geom_line(alpha = 0.7) +
      geom_point(size = 1.5, alpha = 0.6) +
      labs(
        title = "SARS-CoV-2 Wastewater Percentile Over Time",
        x = "Date",
        y = "Average Percentile (0-100%)",
        color = "Sampling Site ID"
      ) +
      theme_minimal() +
      theme(legend.position = "none", plot.title = element_text(hjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
  
  # --- Output 2: PTC 15D Trend Plot (Interactive with dygraphs) ---
  output$ptc_trend_dygraph <- renderDygraph({
    req(filtered_data()$trends_data)
    plot_data <- filtered_data()$trends_data
    
    if (nrow(plot_data) == 0) {
      return(dygraph(xts(NULL, order.by = Sys.Date()), main = "No data for selected filters."))
    }
    
    dygraph_data <- plot_data %>%
      group_by(date_start) %>%
      summarise(avg_ptc_15d_overall = mean(avg_ptc_15d, na.rm = TRUE), .groups = 'drop') %>%
      arrange(date_start)
    
    xts_data <- xts(dygraph_data$avg_ptc_15d_overall, order.by = dygraph_data$date_start)
    colnames(xts_data) <- "Average 15-Day Percent Change"
    
    dygraph(xts_data, main = "15-Day Percent Change in SARS-CoV-2 RNA Levels Over Time") %>%
      dySeries("Average 15-Day Percent Change", label = "Avg. PTC 15D") %>%
      dyAxis("y", label = "Percent Change (ptc_15d)") %>%
      dyRangeSelector() %>%
      dyLimit(0, color = "red", strokePattern = "dashed")
  })
  
  
  # --- Output 3: Percentile by Jurisdiction Box Plot (Interactive with Plotly) ---
  output$percentile_by_jurisdiction_plot <- renderPlotly({
    req(filtered_data()$full_data)
    plot_data <- filtered_data()$full_data
    
    if (nrow(plot_data) == 0) {
      return(ggplotly(ggplot() + annotate("text", x = 0.5, y = 0.5, label = "No data for selected filters.", size = 6) + theme_void()))
    }
    
    p <- ggplot(plot_data, aes(x = wwtp_jurisdiction, y = percentile, fill = wwtp_jurisdiction,
                               text = paste("Jurisdiction:", wwtp_jurisdiction, "<br>Percentile:", round(percentile, 2)))) +
      geom_boxplot(alpha = 0.7) +
      labs(
        title = "Distribution of SARS-CoV-2 Wastewater Percentile by Jurisdiction",
        x = "Jurisdiction",
        y = "Percentile (0-100%)",
        fill = "Jurisdiction"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1), plot.title = element_text(hjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
  
  # --- Output 4: Detection Proportion by Sample Location Bar Plot (Interactive with Plotly) ---
  output$detect_prop_by_location_plot <- renderPlotly({
    req(filtered_data()$full_data)
    plot_data <- filtered_data()$full_data %>%
      group_by(sample_location) %>%
      summarise(
        avg_detect_prop = mean(detect_prop_15d, na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      na.omit()
    
    if (nrow(plot_data) == 0) {
      return(ggplotly(ggplot() + annotate("text", x = 0.5, y = 0.5, label = "No valid data for this plot.", size = 6) + theme_void()))
    }
    
    p <- ggplot(plot_data, aes(x = sample_location, y = avg_detect_prop, fill = sample_location,
                               text = paste("Location:", sample_location, "<br>Avg. Detection Prop.:", round(avg_detect_prop, 2)))) +
      geom_bar(stat = "identity", alpha = 0.8) +
      labs(
        title = "Average 15-Day Detection Proportion by Sample Location",
        x = "Sample Location",
        y = "Average Detection Proportion (%)",
        fill = "Sample Location"
      ) +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
  
  # --- Output 5: Correlation Matrix Plot (Static, as corrplot is not plotly-compatible) ---
  output$correlation_matrix_plot <- renderPlot({
    req(filtered_data()$full_data)
    plot_data <- filtered_data()$full_data
    
    numeric_cols <- plot_data %>%
      select(ptc_15d, detect_prop_15d, percentile, population_served) %>%
      na.omit()
    
    valid_cols_for_corr <- sapply(numeric_cols, function(x) length(unique(x)) > 1)
    
    if (any(!valid_cols_for_corr)) {
      cols_to_remove <- names(valid_cols_for_corr[!valid_cols_for_corr])
      numeric_cols <- numeric_cols %>% select(-all_of(cols_to_remove))
      message(paste("Removed zero-variance or single-value columns for correlation plot:", paste(cols_to_remove, collapse = ", ")))
    }
    
    if (nrow(numeric_cols) > 1 && ncol(numeric_cols) > 1) {
      correlation_matrix <- cor(numeric_cols)
      message("\nCorrelation Matrix:")
      print(correlation_matrix)
      
      corrplot(correlation_matrix,
               method = "circle",
               type = "upper",
               order = "hclust",
               tl.col = "black",
               tl.srt = 45,
               addCoef.col = "black",
               number.cex = 0.7,
               col = colorRampPalette(c("blue", "white", "red"))(200)
      )
    } else {
      plot(NA, xlim=c(0,1), ylim=c(0,1), type='n', xaxt='n', yaxt='n', xlab='', ylab='')
      text(0.5, 0.5, "Not enough valid columns or complete cases for correlation matrix.", cex = 1.2)
    }
  })
  
  # --- Output 6: Scatter Plot (Interactive with Plotly) ---
  output$scatter_ptc_percentile_plot <- renderPlotly({
    req(filtered_data()$full_data)
    plot_data <- filtered_data()$full_data
    
    if (nrow(plot_data) == 0) {
      return(ggplotly(ggplot() + annotate("text", x = 0.5, y = 0.5, label = "No data for selected filters.", size = 6) + theme_void()))
    }
    
    p <- ggplot(plot_data, aes(x = percentile, y = ptc_15d,
                               text = paste("Percentile:", round(percentile, 2), "<br>PTC 15D:", round(ptc_15d, 2)))) +
      geom_point(alpha = 0.6, color = "darkblue") +
      geom_smooth(method = "lm", col = "red", se = FALSE) +
      labs(
        title = "Scatter Plot: 15-Day Percent Change vs. Percentile",
        x = "Percentile (0-100%)",
        y = "15-Day Percent Change (ptc_15d)"
      ) +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
  
  # --- Output 7: Cleaned Data Table ---
  output$cleaned_data_table <- DT::renderDataTable({
    req(cdc_wastewater_df_cleaned)
    DT::datatable(cdc_wastewater_df_cleaned, options = list(pageLength = 10))
  })
  
  # --- Output 8: Leaflet Map (Placeholder) ---
  output$site_map <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      setView(lng = -98.58, lat = 39.82, zoom = 4) %>%
      addControl(html = "Map data requires geographical coordinates (e.g., latitude/longitude) for sampling sites or counties.",
                 position = "bottomleft", className = "map-info-box")
  })
  
}

# Run the Shiny app
shinyApp(ui = ui, server = server)
