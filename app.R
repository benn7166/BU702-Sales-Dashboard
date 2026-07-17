############################################################
# BDMA Sales Forecasting — Interactive Dashboard
# Optional bonus task
#
# WHAT THIS APP DOES:
#   Loads the sales dataset plus the model output CSVs produced
#   by BDMA_sales_forecast_analysis.R, and displays them in an
#   interactive, filterable dashboard with four tabs:
#     1) Historical Trends  - explore any variable over time
#     2) Model Comparison   - filter/sort model MAPE results
#     3) Forecast            - 4-month forward forecast + history
#     4) MAPE by Grain        - the mitigation argument, visualized
#
#   Manual: open this file in RStudio and click "Run App", or run
#   shiny::runApp() from the console with this folder as your
#   working directory.
#
# DATA REQUIRED:
#   sales_data.csv              
#   05_model_mape_table.csv     
#   08_four_month_forecast.csv  
#   11_mape_by_grain.csv        
############################################################

# ---- 0) Packages -------------------------------------------------
pkgs <- c("shiny", "ggplot2", "dplyr", "readr", "DT", "scales", "tidyr", "bslib")
missing_pkgs <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages({
  library(shiny)
  library(ggplot2)
  library(dplyr)
  library(readr)
  library(DT)
  library(scales)
  library(tidyr)
  library(bslib)
})

theme_colour_primary <- "#2166AC"
theme_colour_accent  <- "#B2182B"

# ---- 1) Load data (with friendly errors if files are missing) ----
data_dir <- "data"

safe_read <- function(filename, required_cols = NULL) {
  path <- file.path(data_dir, filename)
  if (!file.exists(path)) {
    return(NULL)
  }
  df <- tryCatch(readr::read_csv(path, show_col_types = FALSE),
                 error = function(e) NULL)
  df
}

sales_data     <- safe_read("sales_data.csv")
model_table    <- safe_read("05_model_mape_table.csv")
forecast_table <- safe_read("08_four_month_forecast.csv")
grain_table    <- safe_read("11_mape_by_grain.csv")

if (!is.null(sales_data)) {
  sales_data <- sales_data %>% mutate(month = as.Date(month)) %>% arrange(month)
}
if (!is.null(forecast_table)) {
  forecast_table <- forecast_table %>% mutate(month = as.Date(month)) %>% arrange(month)
}

missing_files <- c(
  if (is.null(sales_data)) "data/sales_data.csv",
  if (is.null(model_table)) "data/05_model_mape_table.csv",
  if (is.null(forecast_table)) "data/08_four_month_forecast.csv",
  if (is.null(grain_table)) "data/11_mape_by_grain.csv"
)

# ---- 2) UI ---------------------------------------------------------
ui <- fluidPage(
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = theme_colour_primary,
    base_font = font_google("Inter"),
    heading_font = font_google("Inter")
  ),

  div(style = "padding: 24px 8px 8px 8px;",
    h1("Predictive Sales Modelling", style = "font-weight: 700; margin-bottom: 2px;"),
    h4("Canadian Market Performance — Interactive Dashboard", style = "color: #6c757d; font-weight: 400; margin-top: 0;"),
    p("BDMA Group Project | BU702: Data Driven Marketing", style = "color: #adb5bd; font-size: 0.9em;")
  ),

  if (length(missing_files) > 0) {
    div(style = "background:#fff3cd; padding:14px 18px; border-radius:8px; margin: 0 8px 20px 8px; border-left: 4px solid #ffc107;",
        strong("Missing data files: "),
        paste(missing_files, collapse = ", "),
        p("Copy these from the outputs/ folder created by the main R script into this app's data/ folder, then restart the app.", style="margin-bottom:0;")
    )
  },

  tabsetPanel(

    # --- Tab 1: Historical Trends ---
    tabPanel("Historical Trends",
      sidebarLayout(
        sidebarPanel(
          selectInput("trend_var", "Select variable to view over time:",
                      choices = c("Sales" = "sales_amount",
                                  "Interest rate" = "interest",
                                  "Unemployment" = "unemployment",
                                  "Inflation" = "inflation",
                                  "COVID cases" = "COVID_cases"),
                      selected = "sales_amount"),
          checkboxInput("show_covid_band", "Highlight COVID period (Apr 2020 - Feb 2021)", TRUE),
          helpText("Explore how sales and each economic indicator moved over the 2017-2024 period.")
        ),
        mainPanel(
          plotOutput("trend_plot", height = "420px")
        )
      )
    ),

    # --- Tab 2: Model Comparison ---
    tabPanel("Model Comparison",
      sidebarLayout(
        sidebarPanel(
          checkboxGroupInput("model_type_filter", "Show model types:",
                              choices = c("Baseline", "Supervised"),
                              selected = c("Baseline", "Supervised")),
          helpText("Lower Test MAPE = more accurate on data the model never saw during training.")
        ),
        mainPanel(
          plotOutput("model_bar_plot", height = "350px"),
          br(),
          DTOutput("model_table")
        )
      )
    ),

    # --- Tab 3: Forecast ---
    tabPanel("Forecast",
      sidebarLayout(
        sidebarPanel(
          sliderInput("history_months", "Months of history to show:",
                      min = 6, max = 48, value = 24, step = 6),
          helpText("The shaded band is the empirical 80% prediction interval. Economic drivers are held at December 2024 values for this forecast.")
        ),
        mainPanel(
          plotOutput("forecast_plot", height = "420px"),
          br(),
          DTOutput("forecast_table_out")
        )
      )
    ),

    # --- Tab 4: MAPE by Grain ---
    tabPanel("MAPE by Grain",
      sidebarLayout(
        sidebarPanel(
          helpText("This chart answers: is the 10% MAPE target achievable? Monthly forecasts fall short, but coarser planning grains (quarterly, annual) clear the target."),
          checkboxInput("show_target_line", "Show 10% target line", TRUE)
        ),
        mainPanel(
          plotOutput("grain_plot", height = "420px")
        )
      )
    )
  )
)

# ---- 3) Server -------------------------------------------------------
server <- function(input, output, session) {

  covid_start <- as.Date("2020-04-01")
  covid_end   <- as.Date("2021-02-01")

  # Tab 1: Historical Trends
  var_labels <- c("sales_amount" = "Sales (units)",
                   "interest" = "Interest Rate (%)",
                   "unemployment" = "Unemployment (%)",
                   "inflation" = "Inflation (%)",
                   "COVID_cases" = "COVID Cases")

  output$trend_plot <- renderPlot({
    req(sales_data)
    var_label <- var_labels[[input$trend_var]]

    p <- ggplot(sales_data, aes(x = month, y = .data[[input$trend_var]]))

    if (input$show_covid_band) {
      p <- p + annotate("rect", xmin = covid_start, xmax = covid_end,
                         ymin = -Inf, ymax = Inf, alpha = 0.12, fill = theme_colour_accent)
    }

    p + geom_line(colour = theme_colour_primary, linewidth = 0.8) +
      scale_y_continuous(labels = comma) +
      labs(x = NULL, y = var_label, title = paste(var_label, "Over Time")) +
      theme_minimal(base_size = 14) +
      theme(plot.title = element_text(face = "bold"))
  })

  # Tab 2: Model Comparison
  filtered_models <- reactive({
    req(model_table)
    model_table %>% filter(Type %in% input$model_type_filter) %>% arrange(MAPE_test)
  })

  output$model_bar_plot <- renderPlot({
    df <- filtered_models()
    req(nrow(df) > 0)
    ggplot(df, aes(x = reorder(Model, -MAPE_test), y = MAPE_test, fill = Type)) +
      geom_col(width = 0.65) +
      geom_text(aes(label = paste0(round(MAPE_test, 1), "%")), hjust = -0.15, size = 4, fontface = "bold") +
      coord_flip() +
      scale_fill_manual(values = c("Baseline" = "#B0B0B0", "Supervised" = theme_colour_primary)) +
      labs(x = NULL, y = "Test MAPE (%)", title = "Model Comparison: Test-Period Accuracy") +
      theme_minimal(base_size = 14) +
      theme(plot.title = element_text(face = "bold"), legend.position = "top", legend.title = element_blank()) +
      expand_limits(y = max(df$MAPE_test) * 1.18)
  })

  output$model_table <- renderDT({
    df <- filtered_models() %>%
      mutate(MAPE_train = round(MAPE_train, 3), MAPE_test = round(MAPE_test, 3)) %>%
      rename(Model = Model, Type = Type,
             `MAPE Train (%)` = MAPE_train, `MAPE Test (%)` = MAPE_test)
    datatable(df, rownames = FALSE, options = list(pageLength = 10, dom = 'ftip'))
  })

  # Tab 3: Forecast
  output$forecast_plot <- renderPlot({
    req(sales_data, forecast_table)
    recent <- sales_data %>% slice_tail(n = input$history_months)

    ggplot() +
      geom_line(data = recent, aes(x = month, y = sales_amount),
                colour = theme_colour_primary, linewidth = 0.8) +
      geom_ribbon(data = forecast_table, aes(x = month, ymin = lo_80, ymax = hi_80),
                  fill = theme_colour_accent, alpha = 0.2) +
      geom_line(data = forecast_table, aes(x = month, y = forecast),
                colour = theme_colour_accent, linewidth = 0.9) +
      geom_point(data = forecast_table, aes(x = month, y = forecast),
                 colour = theme_colour_accent, size = 3) +
      scale_y_continuous(labels = comma) +
      labs(x = NULL, y = "Sales (units)",
           title = "Recent History + 4-Month Forecast",
           subtitle = "Shaded band = empirical 80% prediction interval") +
      theme_minimal(base_size = 14) +
      theme(plot.title = element_text(face = "bold"))
  })

  output$forecast_table_out <- renderDT({
    req(forecast_table)
    df <- forecast_table %>%
      mutate(month = format(month, "%B %Y"),
             forecast = round(forecast, 3), lo_80 = round(lo_80, 3), hi_80 = round(hi_80, 3)) %>%
      rename(Month = month, `Forecasted Sales` = forecast,
             `Lower 80% Bound` = lo_80, `Upper 80% Bound` = hi_80)
    datatable(df, rownames = FALSE, options = list(dom = 't'))
  })

  # Tab 4: MAPE by Grain
  output$grain_plot <- renderPlot({
    req(grain_table)
    p <- ggplot(grain_table, aes(x = reorder(Grain, MAPE), y = MAPE)) +
      geom_col(fill = theme_colour_primary, width = 0.6) +
      geom_text(aes(label = paste0(round(MAPE, 1), "%")), vjust = -0.5, size = 4.2, fontface = "bold") +
      labs(x = NULL, y = "MAPE (%)", title = "Forecast Accuracy by Temporal Grain") +
      theme_minimal(base_size = 14) +
      theme(axis.text.x = element_text(angle = 20, hjust = 1), plot.title = element_text(face = "bold"))

    if (input$show_target_line) {
      p <- p + geom_hline(yintercept = 10, linetype = "dashed",
                           colour = theme_colour_accent, linewidth = 0.9) +
        annotate("text", x = 1, y = 11.5, label = "10% target",
                 colour = theme_colour_accent, size = 4, hjust = 0, fontface = "bold")
    }
    p
  })
}

shinyApp(ui, server)
