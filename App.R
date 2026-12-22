# ============================================================
# Sales BI Dashboard - Shiny App
# Data: Online Retail II, Dec 2010 to Nov 2011 (see prepare_data.R)
# ============================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)

pound <- "\u00a3"

# ------------------------------------------------------------
# Load data
# ------------------------------------------------------------

sales <- read_csv("data/sales.csv", show_col_types = FALSE) %>%
  mutate(year_month = floor_date(as.Date(invoice_date), "month"))

all_months <- sort(unique(sales$year_month))

# ------------------------------------------------------------
# UI
# ------------------------------------------------------------

ui <- dashboardPage(
  dashboardHeader(title = "Sales BI Dashboard"),
  
  dashboardSidebar(
    selectInput("country", "Country",
                choices = sort(unique(sales$Country)),
                selected = "United Kingdom"),
    sliderInput("top_n", "Top N products",
                min = 5, max = 30, value = 15),
    sliderInput("threshold", "Revenue threshold (%)",
                min = 50, max = 95, value = 80, step = 5)
  ),
  
  dashboardBody(
    fluidRow(
      valueBoxOutput("total_revenue"),
      valueBoxOutput("avg_monthly_revenue"),
      valueBoxOutput("products_for_threshold")
    ),
    fluidRow(
      box(title = "Monthly Revenue Evolution", width = 12,
          status = "primary", solidHeader = TRUE,
          plotOutput("revenue_trend", height = 300))
    ),
    fluidRow(
      box(title = "Revenue Concentration", width = 12,
          status = "warning", solidHeader = TRUE,
          plotOutput("pareto_plot", height = 300))
    ),
    fluidRow(
      box(title = "Top Products by Revenue", width = 12,
          status = "danger", solidHeader = TRUE,
          plotOutput("top_products_plot", height = 400))
    )
  )
)

# ------------------------------------------------------------
# SERVER
# ------------------------------------------------------------

server <- function(input, output) {
  
  # Sales of the selected country
  filtered_sales <- reactive({
    sales %>% filter(Country == input$country)
  })
  
  # Revenue per product, ranked, with cumulative share.
  # Products whose returns cancel their sales (revenue <= 0) are excluded,
  # as in the EDA.
  cumulative <- reactive({
    out <- filtered_sales() %>%
      group_by(Description) %>%
      summarise(total_revenue = sum(revenue), .groups = "drop") %>%
      filter(total_revenue > 0) %>%
      arrange(desc(total_revenue)) %>%
      mutate(cum_pct = cumsum(total_revenue) / sum(total_revenue) * 100,
             product_pct = row_number() / n() * 100)
    req(nrow(out) > 0)
    out
  })
  
  # Number of products needed to reach the chosen threshold
  n_products <- reactive({
    which(cumulative()$cum_pct >= input$threshold)[1]
  })
  
  # ----------------------------------------------------------
  # KPI BOXES
  # ----------------------------------------------------------
  
  output$total_revenue <- renderValueBox({
    total_rev <- sum(filtered_sales()$revenue)
    valueBox(paste0(pound, format(round(total_rev), big.mark = ",")),
             "Total Revenue", icon = icon("pound-sign"), color = "green")
  })
  
  output$avg_monthly_revenue <- renderValueBox({
    # Divide by all months in the data, so countries that did not
    # sell every month are not overstated
    avg_monthly <- sum(filtered_sales()$revenue) / length(all_months)
    valueBox(paste0(pound, format(round(avg_monthly), big.mark = ",")),
             "Avg Monthly Revenue", icon = icon("chart-line"), color = "blue")
  })
  
  output$products_for_threshold <- renderValueBox({
    valueBox(n_products(),
             paste0("Products for ", input$threshold, "% of Revenue"),
             icon = icon("boxes"), color = "yellow")
  })
  
  # ----------------------------------------------------------
  # PLOTS
  # ----------------------------------------------------------
  
  output$revenue_trend <- renderPlot({
    filtered_sales() %>%
      group_by(year_month) %>%
      summarise(monthly_revenue = sum(revenue), .groups = "drop") %>%
      complete(year_month = all_months, fill = list(monthly_revenue = 0)) %>%
      ggplot(aes(year_month, monthly_revenue)) +
      geom_line(color = "#012169", linewidth = 1.2) +
      geom_point(color = "#012169", size = 2) +
      scale_x_date(date_breaks = "1 month", date_labels = "%b %y") +
      scale_y_continuous(labels = dollar_format(prefix = pound, scale = 1e-3, suffix = "K"),
                         limits = c(0, NA)) +
      labs(x = NULL, y = "Revenue", title = "Monthly Revenue Trend") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  output$pareto_plot <- renderPlot({
    share <- round(cumulative()$product_pct[n_products()], 1)
    
    ggplot(cumulative(), aes(product_pct, cum_pct)) +
      geom_line(color = "#c41e3a", linewidth = 1.2) +
      geom_hline(yintercept = input$threshold, linetype = "dashed") +
      geom_vline(xintercept = share, linetype = "dashed") +
      annotate("point", x = share, y = input$threshold, size = 4, color = "#c41e3a") +
      scale_x_continuous(labels = percent_format(scale = 1)) +
      scale_y_continuous(labels = percent_format(scale = 1)) +
      labs(x = "Share of products (ranked by revenue)",
           y = "Cumulative share of revenue",
           title = "Revenue Concentration",
           subtitle = paste0(n_products(), " products (", share,
                             "% of the catalogue) generate ",
                             input$threshold, "% of revenue")) +
      theme_minimal()
  })
  
  output$top_products_plot <- renderPlot({
    filtered_sales() %>%
      group_by(Description) %>%
      summarise(total_revenue = sum(revenue), .groups = "drop") %>%
      slice_max(total_revenue, n = input$top_n, with_ties = FALSE) %>%
      ggplot(aes(reorder(Description, total_revenue), total_revenue)) +
      geom_col(fill = "#012169") +
      coord_flip() +
      scale_y_continuous(labels = dollar_format(prefix = pound, scale = 1e-3, suffix = "K")) +
      labs(x = NULL, y = "Net revenue",
           title = paste("Top", input$top_n, "Products by Revenue")) +
      theme_minimal()
  })
}

# ------------------------------------------------------------
# RUN APP
# ------------------------------------------------------------

shinyApp(ui, server)
