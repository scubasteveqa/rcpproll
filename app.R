library(shiny)
library(bslib)
library(RcppRoll)

ui <- page_sidebar(
  title = "Rolling Window Calculator",
  sidebar = sidebar(
    numericInput("n_points", "Number of Data Points:", 
                 value = 50, min = 10, max = 200),
    numericInput("window", "Rolling Window Size:", 
                 value = 5, min = 2, max = 20),
    selectInput(
      "stat",
      "Rolling Statistic:",
      choices = c(
        "Mean" = "mean",
        "Median" = "median",
        "Standard Deviation" = "sd",
        "Min" = "min",
        "Max" = "max"
      ),
      selected = "mean"
    ),
    checkboxInput("add_noise", "Add Random Noise", value = TRUE)
  ),
  card(
    card_header("Rolling Statistics Plot"),
    plotOutput("rolling_plot", height = "400px")
  ),
  card(
    card_header("Summary Statistics"),
    verbatimTextOutput("summary_stats")
  ),
  card(
    card_header("About"),
    p("This app demonstrates rolling window calculations using the RcppRoll package."),
    p("RcppRoll provides fast C++ implementations of rolling/moving window functions."),
    p("The blue line shows the original data, and the red line shows the rolling statistic.")
  )
)

server <- function(input, output, session) {
  # Generate data
  data_values <- reactive({
    set.seed(42)
    base_data <- sin(seq(0, 4 * pi, length.out = input$n_points)) * 10 + 50
    
    if (input$add_noise) {
      base_data + rnorm(input$n_points, 0, 5)
    } else {
      base_data
    }
  })
  
  # Calculate rolling statistic
  rolling_values <- reactive({
    req(input$window <= input$n_points)
    
    data <- data_values()
    
    result <- switch(input$stat,
                     "mean" = roll_mean(data, n = input$window),
                     "median" = roll_median(data, n = input$window),
                     "sd" = roll_sd(data, n = input$window),
                     "min" = roll_min(data, n = input$window),
                     "max" = roll_max(data, n = input$window)
    )
    
    result
  })
  
  # Plot
  output$rolling_plot <- renderPlot({
    data <- data_values()
    rolling <- rolling_values()
    
    x <- 1:input$n_points
    x_rolling <- seq_along(rolling) + input$window - 1
    
    plot(x, data, type = "l", col = "steelblue", lwd = 2,
         xlab = "Index", ylab = "Value",
         main = paste("Rolling", tools::toTitleCase(input$stat), 
                      "(Window =", input$window, ")"),
         ylim = range(c(data, rolling), na.rm = TRUE))
    
    lines(x_rolling, rolling, col = "red", lwd = 2)
    
    legend("topright", 
           legend = c("Original Data", paste("Rolling", tools::toTitleCase(input$stat))),
           col = c("steelblue", "red"), 
           lwd = 2, 
           bty = "n")
    
    grid()
  })
  
  # Summary statistics
  output$summary_stats <- renderText({
    data <- data_values()
    rolling <- rolling_values()
    
    paste0(
      "Original Data:\n",
      "  Mean: ", round(mean(data), 2), "\n",
      "  SD: ", round(sd(data), 2), "\n",
      "  Min: ", round(min(data), 2), "\n",
      "  Max: ", round(max(data), 2), "\n\n",
      "Rolling ", tools::toTitleCase(input$stat), " (Window = ", input$window, "):\n",
      "  Mean: ", round(mean(rolling, na.rm = TRUE), 2), "\n",
      "  SD: ", round(sd(rolling, na.rm = TRUE), 2), "\n",
      "  Min: ", round(min(rolling, na.rm = TRUE), 2), "\n",
      "  Max: ", round(max(rolling, na.rm = TRUE), 2)
    )
  })
  
  # Validate window size
  observe({
    if (input$window > input$n_points) {
      updateNumericInput(session, "window", value = input$n_points)
    }
  })
}

shinyApp(ui, server)
