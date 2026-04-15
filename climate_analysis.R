# ============================================================
# 🌍 Climate Analyzer
# ============================================================
library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(ggplot2)
library(dplyr)
library(shinycssloaders)
library(forecast)
library(leaflet)
library(scales)
library(tidyr)

# ---------------- LOAD DATA ----------------
climate_sample <- read.csv("C:/Users/hp/Desktop/climateR_app/climate_change_dataset.csv")

# Rename columns for readability
colnames(climate_sample) <- c(
  "Year", "Country", "Avg_Temperature_C", "CO2_Emissions_Tons_Capita",
  "Sea_Level_Rise_mm", "Rainfall_mm", "Population", "Renewable_Energy_Perc",
  "Extreme_Weather_Events", "Forest_Area_Perc"
)

# ============================================================
# UI SECTION
# ============================================================
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "🌍 ClimateStatAnalyzer"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("📊 Overview", tabName = "overview", icon = icon("globe")),
      menuItem("📈 Descriptive Statistics", tabName = "desc", icon = icon("chart-bar")),
      menuItem("🧮 Inference Methods", tabName = "infer", icon = icon("flask")),
      menuItem("📊 Regression & Correlation", tabName = "regcorr", icon = icon("project-diagram")),
      menuItem("🔬 ANOVA & Experimental Design", tabName = "anova", icon = icon("vials")),
      menuItem("🧠 Bayesian Analysis", tabName = "bayes", icon = icon("brain")),
      menuItem("🌡️ Climate Index & Trend", tabName = "trend", icon = icon("chart-line")),
      menuItem("💡 Insights", tabName = "insights", icon = icon("lightbulb")),
      menuItem("📅 Forecasting", tabName = "forecast", icon = icon("chart-area")),
      menuItem("🗺️ Climate Footprint Map", tabName = "map", icon = icon("map")),
      menuItem("📊 Country Comparison Radar", tabName = "radar", icon = icon("chart-pie"))
    )
  ),
  dashboardBody(
    tags$head(tags$style(HTML(
      " .small-box {height: 120px;} .box-title {font-weight: bold;} "
    ))),
    tabItems(
      # ---------------- OVERVIEW ----------------
      tabItem(tabName = "overview",
              fluidRow(
                valueBoxOutput("avg_temp_box"),
                valueBoxOutput("avg_co2_box"),
                valueBoxOutput("renewable_box")
              ),
              fluidRow(
                box(width = 12, title = "Climate Dataset Preview", status = "primary", solidHeader = TRUE,
                    DTOutput("data_preview")
                )
              )
      ),

      # ---------------- DESCRIPTIVE ----------------
      tabItem(tabName = "desc",
              fluidRow(
                box(width = 4, title = "Select Variable", status = "warning",
                    selectInput("desc_var", "Variable:", choices = names(climate_sample)[sapply(climate_sample, is.numeric)])
                ),
                box(width = 8, title = "Summary Statistics", status = "primary",
                    verbatimTextOutput("desc_summary")
                )
              ),
              fluidRow(
                box(width = 12, title = "Visualizations", status = "info",
                    plotlyOutput("hist_plot") %>% withSpinner(),
                    plotlyOutput("box_plot") %>% withSpinner()
                )
              )
      ),

      # ---------------- INFERENCE ----------------
      tabItem(tabName = "infer",
              fluidRow(
                box(width = 4, title = "Inference Controls", status = "warning",
                    selectInput("infer_var", "Variable:", choices = names(climate_sample)[sapply(climate_sample, is.numeric)]),
                    numericInput("conf_lvl", "Confidence Level:", value = 0.95, min = 0.8, max = 0.99)
                ),
                box(width = 8, title = "Confidence Interval & Hypothesis Test", status = "primary",
                    verbatimTextOutput("infer_results")
                )
              )
      ),

      # ---------------- REGRESSION ----------------
      tabItem(tabName = "regcorr",
              fluidRow(
                box(width = 4, title = "Regression Inputs", status = "warning",
                    selectInput("x_var", "X Variable:", choices = names(climate_sample)[sapply(climate_sample, is.numeric)]),
                    selectInput("y_var", "Y Variable:", choices = names(climate_sample)[sapply(climate_sample, is.numeric)])
                ),
                box(width = 8, title = "Regression Output", status = "primary",
                    verbatimTextOutput("reg_summary"),
                    plotlyOutput("reg_plot") %>% withSpinner()
                )
              ),
              fluidRow(
                box(width = 12, title = "Correlation Matrix", status = "info",
                    plotlyOutput("corr_matrix") %>% withSpinner()
                )
              )
      ),

      # ---------------- ANOVA ----------------
      tabItem(tabName = "anova",
              fluidRow(
                box(width = 4, title = "ANOVA Inputs", status = "warning",
                    selectInput("anova_y", "Dependent Variable:", choices = names(climate_sample)[sapply(climate_sample, is.numeric)]),
                    selectInput("anova_group", "Group Variable:", choices = names(climate_sample))
                ),
                box(width = 8, title = "ANOVA Results", status = "primary",
                    verbatimTextOutput("anova_results")
                )
              ),
              fluidRow(
                box(width = 12, title = "Group Comparison Plot", status = "info",
                    plotlyOutput("anova_plot") %>% withSpinner()
                )
              )
      ),

      # ---------------- BAYES ----------------
      tabItem(tabName = "bayes",
              fluidRow(
                box(width = 4, title = "Bayesian Setup", status = "warning",
                    selectInput("bayes_var", "Variable:", choices = names(climate_sample)[sapply(climate_sample, is.numeric)]),
                    numericInput("prior_mean", "Prior Mean:", value = 0),
                    numericInput("prior_sd", "Prior SD:", value = 1)
                ),
                box(width = 8, title = "Posterior Distribution", status = "primary",
                    plotlyOutput("bayes_plot") %>% withSpinner(),
                    verbatimTextOutput("bayes_summary")
                )
              )
      ),

      # ---------------- TREND ----------------
      tabItem(tabName = "trend",
              fluidRow(
                box(width = 4, title = "Trend Settings", status = "warning",
                    selectInput("trend_var", "Variable:", choices = names(climate_sample)[sapply(climate_sample, is.numeric)]),
                    sliderInput("year_range", "Year Range:", min = min(climate_sample$Year), max = max(climate_sample$Year), value = c(2000, 2020))
                ),
                box(width = 8, title = "Trend Analysis Results", status = "primary",
                    plotlyOutput("trend_plot") %>% withSpinner(),
                    verbatimTextOutput("trend_summary")
                )
              )
      ),

      # ==================== INSIGHTS ====================
      tabItem(tabName = "insights",
              fluidRow(
                box(width = 12, title = "1️⃣ Correlation: CO₂ Emissions vs Temperature Change", status = "primary",
                    p("Question: How do CO₂ emissions relate to temperature change across countries?"),
                    plotlyOutput("insight_corr_plot") %>% withSpinner()
                )
              ),
              fluidRow(
                box(width = 12, title = "2️⃣ Predicting Temperature Change from CO₂", status = "primary",
                    p("Question: Can we predict temperature change based on CO₂ emissions?"),
                    plotlyOutput("insight_reg_plot") %>% withSpinner()
                )
              ),
              fluidRow(
                box(width = 12, title = "3️⃣ Renewable Energy vs CO₂ Emissions", status = "primary",
                    p("Question: Is higher renewable energy usage associated with lower CO₂ emissions?"),
                    plotlyOutput("insight_renewable_plot") %>% withSpinner()
                )
              ),
              fluidRow(
                box(width = 12, title = "4️⃣ Temperature Trends (2000–2024)", status = "primary",
                    p("Question: How have temperatures changed over the years across countries?"),
                    plotlyOutput("insight_trend_plot") %>% withSpinner()
                )
              ),
              fluidRow(
                box(width = 12, title = "5️⃣ Country-wise Average CO₂ Emissions", status = "primary",
                    p("Question: Which countries have higher average CO₂ emissions?"),
                    plotlyOutput("insight_region_plot") %>% withSpinner()
                )
              ),
              fluidRow(
                box(width = 12, title = "6️⃣ Extreme Weather Events", status = "primary",
                    p("Question: How frequent are extreme weather events across countries?"),
                    plotlyOutput("insight_extreme_plot") %>% withSpinner()
                )
              )
      ),

      # ==================== FORECAST ====================
      tabItem(tabName = "forecast",
              fluidRow(
                box(width = 12, title = "Forecasting Future Trends (2025–2030)", status = "primary",
                    selectInput("forecast_var", "Select Variable:", choices = c("Avg_Temperature_C","CO2_Emissions_Tons_Capita","Sea_Level_Rise_mm")),
                    radioButtons("forecast_model", "Select Forecasting Method:", choices = c("Linear Regression" = "lm", "ARIMA" = "arima")),
                    plotlyOutput("forecast_plot") %>% withSpinner(),
                    verbatimTextOutput("forecast_summary")
                )
              )
      ),

      # ---------------- MAP ----------------
      tabItem(tabName = "map",
              fluidRow(
                box(width = 12, title = "🌍 Global CO₂ Emissions Map", status = "primary",
                    leafletOutput("co2_map") %>% withSpinner()
                )
              )
      ),

      # ---------------- RADAR ----------------
      tabItem(tabName = "radar",
              fluidRow(
                box(width = 4, title = "🎯 Country Comparison Settings",
                    status = "warning", solidHeader = TRUE,
                    selectInput("radar_countries", "Select Countries (2-5):",
                                choices = unique(climate_sample$Country),
                                multiple = TRUE,
                                selected = c("USA", "India", "China")),
                    hr(),
                    h5("📊 Metrics Included:"),
                    checkboxGroupInput("radar_metrics", "Select Metrics:",
                                       choices = c("Temperature" = "Avg_Temperature_C",
                                                   "CO₂ Emissions" = "CO2_Emissions_Tons_Capita",
                                                   "Sea Level Rise" = "Sea_Level_Rise_mm",
                                                   "Rainfall" = "Rainfall_mm",
                                                   "Renewable Energy" = "Renewable_Energy_Perc",
                                                   "Forest Area" = "Forest_Area_Perc"),
                                       selected = c("Avg_Temperature_C",
                                                    "CO2_Emissions_Tons_Capita",
                                                    "Renewable_Energy_Perc",
                                                    "Forest_Area_Perc")),
                    hr(),
                    radioButtons("radar_agg", "Aggregation Method:",
                                 choices = c("Mean" = "mean",
                                             "Median" = "median",
                                             "Latest Year" = "latest"),
                                 selected = "mean"),
                    actionButton("update_radar", "🔄 Update Radar Chart",
                                 class = "btn-primary btn-block")
                ),
                box(width = 8, title = "🕸️ Climate Indicator Radar Comparison",
                    status = "primary", solidHeader = TRUE,
                    plotlyOutput("radar_plot", height = "600px") %>% withSpinner(),
                    hr(),
                    h5("📊 Interpretation Guide:"),
                    p("• Larger area = Higher overall climate impact"),
                    p("• Compare shapes to identify country-specific patterns"),
                    p("• Normalized scale (0-1) for fair comparison")
                )
              ),
              fluidRow(
                box(width = 12, title = "📈 Detailed Comparison Table",
                    status = "info", solidHeader = TRUE,
                    DTOutput("radar_table") %>% withSpinner()
                )
              )
      )
    )
  )
)

# ============================================================
# SERVER SECTION
# ============================================================
server <- function(input, output, session) {

  dataset <- reactive({ climate_sample })

  # ---------------- DATA PREVIEW ----------------
  output$data_preview <- renderDT({
    datatable(dataset(), options = list(pageLength = 20, scrollX = TRUE))
  })

  # ---------------- VALUE BOXES ----------------
  output$avg_temp_box <- renderValueBox({
    valueBox(round(mean(dataset()$Avg_Temperature_C, na.rm=TRUE),2),
             "Avg Global Temperature (°C)", icon=icon("temperature-high"), color="red")
  })
  output$avg_co2_box <- renderValueBox({
    valueBox(round(mean(dataset()$CO2_Emissions_Tons_Capita, na.rm=TRUE),2),
             "Avg CO₂ Emissions (Tons/Capita)", icon=icon("cloud"), color="green")
  })
  output$renewable_box <- renderValueBox({
    valueBox(round(mean(dataset()$Renewable_Energy_Perc, na.rm=TRUE),2),
             "Avg Renewable Energy (%)", icon=icon("solar-panel"), color="yellow")
  })

  # ---------------- DESCRIPTIVE ----------------
  output$desc_summary <- renderPrint({
    summary(dataset()[[input$desc_var]])
  })
  output$hist_plot <- renderPlotly({
    plot_ly(x=dataset()[[input$desc_var]], type='histogram')
  })
  output$box_plot <- renderPlotly({
    plot_ly(y=dataset()[[input$desc_var]], type='box')
  })

  # ---------------- INFERENCE ----------------
  output$infer_results <- renderPrint({
    t.test(dataset()[[input$infer_var]], conf.level = input$conf_lvl)
  })

  # ---------------- REGRESSION ----------------
  output$reg_summary <- renderPrint({
    summary(lm(dataset()[[input$y_var]] ~ dataset()[[input$x_var]]))
  })
  output$reg_plot <- renderPlotly({
    x <- dataset()[[input$x_var]]; y <- dataset()[[input$y_var]]
    ggplotly(ggplot(data.frame(x,y), aes(x,y)) + geom_point() + geom_smooth(method="lm"))
  })
  output$corr_matrix <- renderPlotly({
    corr <- cor(dataset()[,sapply(dataset(),is.numeric)], use="complete.obs")
    plot_ly(z=corr, type='heatmap')
  })

  # ---------------- ANOVA ----------------
  output$anova_results <- renderPrint({
    summary(aov(dataset()[[input$anova_y]] ~ dataset()[[input$anova_group]]))
  })
  output$anova_plot <- renderPlotly({
    ggplotly(ggplot(dataset(), aes_string(x=input$anova_group, y=input$anova_y, fill=input$anova_group)) + geom_boxplot())
  })

  # ---------------- BAYES ----------------
  output$bayes_plot <- renderPlotly({
    var <- dataset()[[input$bayes_var]]
    post_mean <- (input$prior_mean + mean(var, na.rm=TRUE))/2
    plot_ly(x=var, type='histogram', name='Data') %>%
      add_trace(x=rnorm(1000, post_mean, input$prior_sd), type='histogram', name='Posterior')
  })
  output$bayes_summary <- renderPrint({
    var <- dataset()[[input$bayes_var]]
    post_mean <- (input$prior_mean + mean(var, na.rm=TRUE))/2
    c(PosteriorMean=post_mean)
  })

  # ---------------- TREND ----------------
  output$trend_plot <- renderPlotly({
    df <- dataset() %>% filter(Year >= input$year_range[1], Year <= input$year_range[2])
    ggplotly(ggplot(df, aes(Year, get(input$trend_var))) + geom_line() + geom_smooth(method="loess"))
  })
  output$trend_summary <- renderPrint({
    df <- dataset() %>% filter(Year >= input$year_range[1], Year <= input$year_range[2])
    summary(df[[input$trend_var]])
  })

  # ---------------- INSIGHTS ----------------
  output$insight_corr_plot <- renderPlotly({
    plot_ly(dataset(), x = ~CO2_Emissions_Tons_Capita, y = ~Avg_Temperature_C,
            type = "scatter", mode = "markers", color = ~Country)
  })
  output$insight_reg_plot <- renderPlotly({
    ggplotly(
      ggplot(dataset(), aes(x = CO2_Emissions_Tons_Capita, y = Avg_Temperature_C)) +
        geom_point() + geom_smooth(method="lm", color="blue") +
        xlab("CO₂ Emissions (Tons/Capita)") + ylab("Temperature (°C)")
    )
  })
  output$insight_renewable_plot <- renderPlotly({
    plot_ly(dataset(), x = ~Renewable_Energy_Perc, y = ~CO2_Emissions_Tons_Capita,
            type = "scatter", mode = "markers", color = ~Country)
  })
  output$insight_trend_plot <- renderPlotly({
    df <- dataset() %>% filter(Year >= 2000 & Year <= 2024)
    ggplotly(
      ggplot(df, aes(x = Year, y = Avg_Temperature_C, color = Country, group = Country)) +
        geom_line() + geom_smooth(method="lm", se=FALSE)
    )
  })
  output$insight_region_plot <- renderPlotly({
    country_avg <- dataset() %>% group_by(Country) %>% summarise(avg_CO2 = mean(CO2_Emissions_Tons_Capita, na.rm=TRUE))
    plot_ly(country_avg, x = ~Country, y = ~avg_CO2, type='bar')
  })
  output$insight_extreme_plot <- renderPlotly({
    plot_ly(dataset(), x = ~Extreme_Weather_Events, type='histogram')
  })

  # ---------------- FORECAST ----------------
  output$forecast_plot <- renderPlotly({
    var_data <- ts(dataset()[[input$forecast_var]], start=min(dataset()$Year), frequency=1)
    time_index <- 1:length(var_data)
    future_years <- (max(dataset()$Year)+1):(max(dataset()$Year)+6)  # 2025-2030

    if(input$forecast_model=="lm"){
      model <- lm(var_data ~ time_index)
      future_index <- (length(var_data)+1):(length(var_data)+6)
      pred <- predict(model, newdata = data.frame(time_index=future_index))
      df <- data.frame(
        Year = c(dataset()$Year, future_years),
        Value = c(as.numeric(var_data), pred)
      )
      ggplotly(
        ggplot(df, aes(x=Year, y=Value)) +
          geom_line(color="blue") + geom_point() +
          ggtitle(paste("Linear Regression Forecast of", input$forecast_var))
      )
    } else {
      model <- auto.arima(var_data)
      fcast <- forecast(model, h=6)
      df <- data.frame(
        Year = future_years,
        Forecast = as.numeric(fcast$mean)
      )
      ggplotly(
        ggplot(df, aes(x=Year, y=Forecast)) +
          geom_line(color="red") + geom_point() +
          ggtitle(paste("ARIMA Forecast of", input$forecast_var))
      )
    }
  })
  output$forecast_summary <- renderPrint({
    var_data <- ts(dataset()[[input$forecast_var]], start=min(dataset()$Year), frequency=1)
    if(input$forecast_model=="lm"){
      summary(lm(var_data ~ time(var_data)))
    } else {
      summary(auto.arima(var_data))
    }
  })

  # ---------------- MAP ----------------
  output$co2_map <- renderLeaflet({
    country_avg <- dataset() %>% group_by(Country) %>% summarise(avg_CO2 = mean(CO2_Emissions_Tons_Capita, na.rm=TRUE))
    pal <- colorNumeric("YlOrRd", domain=country_avg$avg_CO2)

    leaflet(country_avg) %>%
      addTiles() %>%
      addCircleMarkers(
        lng = runif(nrow(country_avg), -180, 180),  # placeholder longitude
        lat = runif(nrow(country_avg), -90, 90),    # placeholder latitude
        radius = ~sqrt(avg_CO2)*3,
        color = ~pal(avg_CO2),
        stroke = FALSE, fillOpacity = 0.7,
        label = ~paste(Country, ": ", round(avg_CO2,2), " Tons/Capita")
      ) %>%
      addLegend(
        position = "bottomright",
        pal = pal,
        values = ~avg_CO2,
        title = "Avg CO₂ Emissions (Tons/Capita)"
      )
  })

  # ---------------- RADAR ----------------
  output$radar_plot <- renderPlotly({
    req(input$radar_countries)
    req(length(input$radar_countries) >= 2)
    req(length(input$radar_metrics) >= 3)

    # Validate selection
    if(length(input$radar_countries) > 5) {
      showNotification("Please select maximum 5 countries for clarity", type = "warning")
      return(NULL)
    }

    # Prepare data based on aggregation method
    if(input$radar_agg == "latest") {
      radar_data <- dataset() %>%
        filter(Country %in% input$radar_countries) %>%
        group_by(Country) %>%
        filter(Year == max(Year)) %>%
        select(Country, all_of(input$radar_metrics))
    } else {
      agg_func <- get(input$radar_agg)
      radar_data <- dataset() %>%
        filter(Country %in% input$radar_countries) %>%
        group_by(Country) %>%
        summarise(across(all_of(input$radar_metrics),
                         ~agg_func(.x, na.rm = TRUE)))
    }

    # Transform to long format and normalize
    radar_data_long <- radar_data %>%
      pivot_longer(cols = -Country, names_to = "Metric", values_to = "Value") %>%
      group_by(Metric) %>%
      mutate(
        Original_Value = Value,
        # Min-max normalization
        Value_Normalized = (Value - min(Value, na.rm = TRUE)) /
          (max(Value, na.rm = TRUE) - min(Value, na.rm = TRUE) + 1e-10)
      ) %>%
      ungroup()

    # Create readable metric labels
    metric_labels <- c(
      "Avg_Temperature_C" = "Temperature (°C)",
      "CO2_Emissions_Tons_Capita" = "CO₂ Emissions",
      "Sea_Level_Rise_mm" = "Sea Level Rise",
      "Rainfall_mm" = "Rainfall",
      "Renewable_Energy_Perc" = "Renewable Energy %",
      "Forest_Area_Perc" = "Forest Area %"
    )

    radar_data_long$Metric_Label <- metric_labels[radar_data_long$Metric]

    # Define color palette
    colors <- c("#FF6B6B", "#4ECDC4", "#45B7D1", "#FFA07A", "#98D8C8", "#F7DC6F")

    # Create radar chart
    plot_ly(
      data = radar_data_long,
      type = 'scatterpolar',
      fill = 'toself',
      mode = 'lines+markers'
    ) %>%
      add_trace(
        r = ~Value_Normalized,
        theta = ~Metric_Label,
        color = ~Country,
        colors = colors[1:length(input$radar_countries)],
        line = list(width = 3),
        marker = list(size = 8, symbol = 'circle'),
        hovertemplate = paste(
          '<b>%{fullData.name}</b><br>',
          'Metric: %{theta}<br>',
          'Normalized: %{r:.2f}<br>',
          '<extra></extra>'
        )
      ) %>%
      layout(
        polar = list(
          bgcolor = "#F8F9FA",
          radialaxis = list(
            visible = TRUE,
            range = c(0, 1),
            showline = TRUE,
            linewidth = 2,
            linecolor = '#636363',
            gridcolor = '#BDBDBD',
            tickfont = list(size = 12, color = '#2C3E50')
          ),
          angularaxis = list(
            showline = TRUE,
            linewidth = 2,
            linecolor = '#636363',
            gridcolor = '#BDBDBD',
            tickfont = list(size = 13, color = '#2C3E50', family = 'Arial Black')
          )
        ),
        showlegend = TRUE,
        legend = list(
          orientation = "v",
          x = 1.1,
          y = 1,
          font = list(size = 14, family = 'Arial', color = '#2C3E50'),
          bgcolor = 'rgba(255, 255, 255, 0.8)',
          bordercolor = '#BDBDBD',
          borderwidth = 2
        ),
        title = list(
          text = paste("<b>Climate Indicators Radar Comparison</b><br>",
                       "<sub>", input$radar_agg, "values (normalized 0-1)</sub>"),
          font = list(size = 18, family = 'Arial Black', color = '#2C3E50'),
          x = 0.5,
          xanchor = 'center'
        ),
        paper_bgcolor = '#FFFFFF',
        plot_bgcolor = '#F8F9FA'
      ) %>%
      config(displayModeBar = TRUE,
             modeBarButtonsToRemove = c('pan2d', 'lasso2d', 'select2d'))
  })

  # Add detailed comparison table
  output$radar_table <- renderDT({
    req(input$radar_countries)
    req(length(input$radar_metrics) >= 1)

    # Prepare data based on aggregation method
    if(input$radar_agg == "latest") {
      comparison_data <- dataset() %>%
        filter(Country %in% input$radar_countries) %>%
        group_by(Country) %>%
        filter(Year == max(Year)) %>%
        select(Country, Year, all_of(input$radar_metrics))
    } else {
      agg_func <- get(input$radar_agg)
      comparison_data <- dataset() %>%
        filter(Country %in% input$radar_countries) %>%
        group_by(Country) %>%
        summarise(
          across(all_of(input$radar_metrics),
                 ~round(agg_func(.x, na.rm = TRUE), 2)),
          .groups = 'drop'
        )
    }

    # Create beautiful table
    datatable(
      comparison_data,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        dom = 't',
        columnDefs = list(
          list(className = 'dt-center', targets = '_all')
        )
      ),
      rownames = FALSE,
      class = 'cell-border stripe hover',
      caption = htmltools::tags$caption(
        style = 'caption-side: top; text-align: center;
               color: #2C3E50; font-size: 16px; font-weight: bold;',
        paste('Detailed Comparison -', toupper(input$radar_agg), 'Values')
      )
    ) %>%
      formatStyle(
        columns = 1:ncol(comparison_data),
        backgroundColor = styleInterval(
          cuts = c(0),
          values = c('#E8F5E9', '#FFF9C4')
        ),
        fontWeight = 'bold'
      ) %>%
      formatRound(
        columns = names(comparison_data)[sapply(comparison_data, is.numeric)],
        digits = 2
      )
  })

  # Add observer for the update button
  observeEvent(input$update_radar, {
    showNotification("Radar chart updated!", type = "message", duration = 2)
  })
}


# ============================================================
# RUN APP
# ============================================================
shinyApp(ui, server)
