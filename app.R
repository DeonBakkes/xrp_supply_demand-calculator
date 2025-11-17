library(shiny)
library(ggplot2)
library(dplyr)
library(zoo)  # For na.approx function

# Define UI for the application with night mode styling
ui <- fluidPage(
  
  # Custom CSS for night mode
  tags$head(
    tags$style(HTML("
      body, .container-fluid {
        background-color: #2E2E2E;
        color: #F5F5F5;
      }
      .well {
        background-color: #3E3E3E;
        border-color: #4E4E4E;
      }
      .btn, .btn-primary {
        background-color: #5A5A5A;
        border-color: #707070;
        color: #F5F5F5;
      }
      .btn:hover, .btn-primary:hover {
        background-color: #707070;
        border-color: #909090;
        color: #FFFFFF;
      }
      .form-control {
        background-color: #4E4E4E;
        border-color: #707070;
        color: #F5F5F5;
      }
      .form-control:focus {
        background-color: #5A5A5A;
        border-color: #909090;
        color: #FFFFFF;
      }
      .shiny-plot-output {
        background-color: #2E2E2E;
        border-color: #4E4E4E;
      }
    "))
  ),
  
  titlePanel(HTML("XRP Demand and Supply Price Calculator<br>
                - click the plot to create datapoints<br>
                - moving left-to-right, click and make estimates for demand and supply curves"))
  ,
  
  sidebarLayout(
    sidebarPanel(
      numericInput("min_y_demand", "Min 24-hour USD volume [Y-axis extent - Demand Chart]:", value = 100000000, min = 0),
      numericInput("max_y_demand", "Max 24-hour USD volume [Y-axis extent - Demand Chart]:", value = 1000000000000, min = 1),
      numericInput("min_y_supply", "Min 24-hour XRP volume [Y-axis extent - Supply Chart]:", value = 1000000000, min = 0),
      numericInput("max_y_supply", "Max 24-hour XRP volume [Y-axis extent - Supply Chart]:", value = 100000000000, min = 1),
      actionButton("submit", "Calculate Price Curve"),
      actionButton("reset", "Reset"),
      br(), br(),
      plotOutput("pricePlot")
    ),
    
    mainPanel(
      plotOutput("demandPlot", click = "demand_click"),
      plotOutput("supplyPlot", click = "supply_click")
    )
  )
)

server <- function(input, output, session) {
  
  # Reactive values to store data points
  values <- reactiveValues(
    demand = data.frame(x = integer(), y = numeric()),
    supply = data.frame(x = integer(), y = numeric()),
    price = data.frame(x = numeric(), price = numeric())
  )
  
  # Function to update data on click
  update_data <- function(chart, x, y) {
    x_rounded <- round(x)
    y <- pmin(pmax(y, input[[paste0("min_y_", chart)]]), ifelse(chart == "demand", input$max_y_demand, input$max_y_supply))
    
    data <- if (chart == "demand") values$demand else values$supply
    existing <- data[data$x == x_rounded, , drop = FALSE]
    
    if (nrow(existing) > 0) {
      data <- data[data$x != x_rounded, , drop = FALSE]
    }
    
    new_data <- data.frame(x = x_rounded, y = y)
    data <- rbind(data, new_data)
    
    if (chart == "demand") values$demand <- data else values$supply <- data
  }
  
  # Custom function to format axis labels
  format_axis_labels <- function() {
    function(x) {
      scales::label_number(accuracy = 1, scale_cut = scales::cut_short_scale())(x)
    }
  }
  
  # Plot for Demand
  output$demandPlot <- renderPlot({
    ggplot(values$demand, aes(x = x, y = y)) +
      geom_point(color = "cyan") +
      scale_y_log10(
        limits = c(input$min_y_demand, input$max_y_demand), 
        breaks = scales::trans_breaks("log10", function(x) 10^x), 
        labels = format_axis_labels()
      ) +
      xlim(1, 100) +
      labs(title = "Demand Plot", x = "X", y = "24-hour USD volume\n(logarithmic scale)") +
      theme_minimal(base_family = "Arial", base_size = 15) +
      theme(
        plot.background = element_rect(fill = "#2E2E2E", color = NA),
        panel.background = element_rect(fill = "#2E2E2E", color = NA),
        plot.title = element_text(color = "#F5F5F5"),
        axis.title = element_text(color = "#F5F5F5"),
        axis.text = element_text(color = "#F5F5F5"),
        axis.line = element_line(color = "#F5F5F5"),
        axis.ticks = element_line(color = "#F5F5F5")
      )
  })
  
  # Plot for Supply
  output$supplyPlot <- renderPlot({
    ggplot(values$supply, aes(x = x, y = y)) +
      geom_point(color = "orange") +
      scale_y_log10(
        limits = c(input$min_y_supply, input$max_y_supply), 
        breaks = scales::trans_breaks("log10", function(x) 10^x), 
        labels = format_axis_labels()
      ) +
      xlim(1, 100) +
      labs(title = "Supply Plot", x = "X", y = "24-hour XRP volume\n(logarithmic scale)") +
      theme_minimal(base_family = "Arial", base_size = 15) +
      theme(
        plot.background = element_rect(fill = "#2E2E2E", color = NA),
        panel.background = element_rect(fill = "#2E2E2E", color = NA),
        plot.title = element_text(color = "#F5F5F5"),
        axis.title = element_text(color = "#F5F5F5"),
        axis.text = element_text(color = "#F5F5F5"),
        axis.line = element_line(color = "#F5F5F5"),
        axis.ticks = element_line(color = "#F5F5F5")
      )
  })
  
  # Observe clicks for demand plot
  observeEvent(input$demand_click, {
    req(input$demand_click)
    x <- round(input$demand_click$x)
    y <- pmin(pmax(input$demand_click$y, input$min_y_demand), input$max_y_demand)
    update_data("demand", x, y)
  })
  
  # Observe clicks for supply plot
  observeEvent(input$supply_click, {
    req(input$supply_click)
    x <- round(input$supply_click$x)
    y <- pmin(pmax(input$supply_click$y, input$min_y_supply), input$max_y_supply)
    update_data("supply", x, y)
  })
  
  # Interpolate missing data and plot the price data
  observeEvent(input$submit, {
    req(nrow(values$demand) > 0 && nrow(values$supply) > 0)
    
    # Merge demand and supply data
    combined <- merge(values$demand, values$supply, by = "x", suffixes = c("_demand", "_supply"), all = TRUE)
    
    # Interpolate missing y-values
    combined <- combined %>%
      arrange(x) %>%
      mutate(
        y_demand = na.approx(y_demand, x = x, rule = 2),
        y_supply = na.approx(y_supply, x = x, rule = 2)
      ) %>%
      na.omit()
    
    # Calculate price and plot
    combined$price <- with(combined, y_demand / y_supply)
    values$price <- combined[, c("x", "price")]
    
    output$pricePlot <- renderPlot({
      ggplot(values$price, aes(x = x, y = price)) +
        geom_point(color = "lightgreen") +
        xlim(1, 100) +
        labs(title = "Price Plot", x = "X", y = "Price") +
        theme_minimal(base_family = "Arial", base_size = 15) +
        theme(
          plot.background = element_rect(fill = "#2E2E2E", color = NA),
          panel.background = element_rect(fill = "#2E2E2E", color = NA),
          plot.title = element_text(color = "#F5F5F5"),
          axis.title = element_text(color = "#F5F5F5"),
          axis.text = element_text(color = "#F5F5F5"),
          axis.line = element_line(color = "#F5F5F5"),
          axis.ticks = element_line(color = "#F5F5F5")
        )
    })
  })
  
  # Reset button to clear all plots and data
  observeEvent(input$reset, {
    # Clear data
    values$demand <- data.frame(x = integer(), y = numeric())
    values$supply <- data.frame(x = integer(), y = numeric())
    values$price <- data.frame(x = numeric(), price = numeric())
    
    # Reset plots with initial configuration
    output$demandPlot <- renderPlot({
      ggplot(values$demand, aes(x = x, y = y)) +
        geom_point(color = "cyan") +
        scale_y_log10(
          limits = c(input$min_y_demand, input$max_y_demand),
          breaks = scales::trans_breaks("log10", function(x) 10^x),
          labels = format_axis_labels()
        ) +
        xlim(1, 100) +
        labs(title = "Demand Plot", x = "X", y = "24-hour USD volume\n(logarithmic scale)") +
        theme_minimal(base_family = "Arial", base_size = 15) +
        theme(
          plot.background = element_rect(fill = "#2E2E2E", color = NA),
          panel.background = element_rect(fill = "#2E2E2E", color = NA),
          plot.title = element_text(color = "#F5F5F5"),
          axis.title = element_text(color = "#F5F5F5"),
          axis.text = element_text(color = "#F5F5F5"),
          axis.line = element_line(color = "#F5F5F5"),
          axis.ticks = element_line(color = "#F5F5F5")
        )
    })
    
    output$supplyPlot <- renderPlot({
      ggplot(values$supply, aes(x = x, y = y)) +
        geom_point(color = "orange") +
        scale_y_log10(
          limits = c(input$min_y_supply, input$max_y_supply),
          breaks = scales::trans_breaks("log10", function(x) 10^x),
          labels = format_axis_labels()
        ) +
        xlim(1, 100) +
        labs(title = "Supply Plot", x = "X", y = "24-hour XRP volume\n(logarithmic scale)") +
        theme_minimal(base_family = "Arial", base_size = 15) +
        theme(
          plot.background = element_rect(fill = "#2E2E2E", color = NA),
          panel.background = element_rect(fill = "#2E2E2E", color = NA),
          plot.title = element_text(color = "#F5F5F5"),
          axis.title = element_text(color = "#F5F5F5"),
          axis.text = element_text(color = "#F5F5F5"),
          axis.line = element_line(color = "#F5F5F5"),
          axis.ticks = element_line(color = "#F5F5F5")
        )
    })
    
    output$pricePlot <- renderPlot({
      ggplot(values$price, aes(x = x, y = price)) +
        geom_point(color = "lightgreen") +
        xlim(1, 100) +
        labs(title = "Price Plot", x = "X", y = "Price") +
        theme_minimal(base_family = "Arial", base_size = 15) +
        theme(
          plot.background = element_rect(fill = "#2E2E2E", color = NA),
          panel.background = element_rect(fill = "#2E2E2E", color = NA),
          plot.title = element_text(color = "#F5F5F5"),
          axis.title = element_text(color = "#F5F5F5"),
          axis.text = element_text(color = "#F5F5F5"),
          axis.line = element_line(color = "#F5F5F5"),
          axis.ticks = element_line(color = "#F5F5F5")
        )
    })
    
    # Re-enable click events
    output$demandPlot <- renderPlot({
      ggplot(values$demand, aes(x = x, y = y)) +
        geom_point(color = "cyan") +
        scale_y_log10(
          limits = c(input$min_y_demand, input$max_y_demand),
          breaks = scales::trans_breaks("log10", function(x) 10^x),
          labels = format_axis_labels()
        ) +
        xlim(1, 100) +
        labs(title = "Demand Plot", x = "X", y = "24-hour USD volume\n(logarithmic scale)") +
        theme_minimal(base_family = "Arial", base_size = 15) +
        theme(
          plot.background = element_rect(fill = "#2E2E2E", color = NA),
          panel.background = element_rect(fill = "#2E2E2E", color = NA),
          plot.title = element_text(color = "#F5F5F5"),
          axis.title = element_text(color = "#F5F5F5"),
          axis.text = element_text(color = "#F5F5F5"),
          axis.line = element_line(color = "#F5F5F5"),
          axis.ticks = element_line(color = "#F5F5F5")
        )
    })
    
    output$supplyPlot <- renderPlot({
      ggplot(values$supply, aes(x = x, y = y)) +
        geom_point(color = "orange") +
        scale_y_log10(
          limits = c(input$min_y_supply, input$max_y_supply),
          breaks = scales::trans_breaks("log10", function(x) 10^x),
          labels = format_axis_labels()
        ) +
        xlim(1, 100) +
        labs(title = "Supply Plot", x = "X", y = "24-hour XRP volume\n(logarithmic scale)") +
        theme_minimal(base_family = "Arial", base_size = 15) +
        theme(
          plot.background = element_rect(fill = "#2E2E2E", color = NA),
          panel.background = element_rect(fill = "#2E2E2E", color = NA),
          plot.title = element_text(color = "#F5F5F5"),
          axis.title = element_text(color = "#F5F5F5"),
          axis.text = element_text(color = "#F5F5F5"),
          axis.line = element_line(color = "#F5F5F5"),
          axis.ticks = element_line(color = "#F5F5F5")
        )
    })
    
    output$pricePlot <- renderPlot({
      ggplot(values$price, aes(x = x, y = price)) +
        geom_point(color = "lightgreen") +
        xlim(1, 100) +
        labs(title = "Price Plot", x = "X", y = "Price") +
        theme_minimal(base_family = "Arial", base_size = 15) +
        theme(
          plot.background = element_rect(fill = "#2E2E2E", color = NA),
          panel.background = element_rect(fill = "#2E2E2E", color = NA),
          plot.title = element_text(color = "#F5F5F5"),
          axis.title = element_text(color = "#F5F5F5"),
          axis.text = element_text(color = "#F5F5F5"),
          axis.line = element_line(color = "#F5F5F5"),
          axis.ticks = element_line(color = "#F5F5F5")
        )
    })
  })
  
  
  
  
}

# Run the application 
shinyApp(ui = ui, server = server)
