# Load required libraries
library(shiny)
library(MASS) # For fitdistr

# Define the User Interface (UI)
ui <- fluidPage(
  titlePanel("Maximum Likelihood Estimation (MLE) Demo"),
  
  sidebarLayout(
    sidebarPanel(
      helpText("Explore MLE by simulating data from a known distribution and then fitting a model to that data."),
      
      # 1. Select Distribution
      selectInput("dist", "Choose Distribution:",
                  choices = c("Normal", "Exponential", "Gamma", "Beta", "Poisson")),
      
      # 2. Set Sample Size
      sliderInput("n", "Sample Size (n):",
                  min = 50, max = 2000, value = 500, step = 50),
      
      hr(),
      helpText("Set true parameters for data simulation:"),
      
      # 3. Conditional Panels for parameters
      conditionalPanel(
        condition = "input.dist == 'Normal'",
        numericInput("norm_mean", "Mean (μ):", value = 0),
        numericInput("norm_sd", "Std. Dev. (σ):", value = 1, min = 0.1)
      ),
      conditionalPanel(
        condition = "input.dist == 'Exponential'",
        numericInput("exp_rate", "Rate (λ):", value = 1, min = 0.1)
      ),
      conditionalPanel(
        condition = "input.dist == 'Gamma'",
        numericInput("gamma_shape", "Shape (k):", value = 2, min = 0.1),
        numericInput("gamma_rate", "Rate (θ):", value = 1, min = 0.1)
      ),
      conditionalPanel(
        condition = "input.dist == 'Beta'",
        numericInput("beta_shape1", "Shape 1 (α):", value = 2, min = 0.1),
        numericInput("beta_shape2", "Shape 2 (β):", value = 2, min = 0.1)
      ),
      conditionalPanel(
        condition = "input.dist == 'Poisson'",
        numericInput("pois_lambda", "Lambda (λ):", value = 3, min = 0.1)
      ),
      
      # 4. Action Button
      actionButton("go", "Simulate & Estimate", class = "btn-primary")
    ),
    
    mainPanel(
      tabsetPanel(
        type = "tabs",
        tabPanel("Plot",
                 # Conditional plot for continuous vs. discrete
                 conditionalPanel(
                   condition = "input.dist != 'Poisson'",
                   plotOutput("continuousPlot")
                 ),
                 conditionalPanel(
                   condition = "input.dist == 'Poisson'",
                   plotOutput("discretePlot")
                 )
        ),
        tabPanel("MLE Results",
                 h4("Maximum Likelihood Estimation (via MASS::fitdistr)"),
                 verbatimTextOutput("mleResults"),
                 h4("True Parameters Used for Simulation"),
                 verbatimTextOutput("trueParams")
        ),
        tabPanel("Data Summary",
                 h4("Summary of Simulated Data"),
                 verbatimTextOutput("dataSummary")
        )
      )
    )
  )
)

# Define the Server logic
server <- function(input, output) {
  
  # 1. Simulate Data
  # Use eventReactive to create data only when button is pressed
  simData <- eventReactive(input$go, {
    n <- input$n
    dist <- input$dist
    
    switch(dist,
           "Normal" = rnorm(n, input$norm_mean, input.norm_sd),
           "Exponential" = rexp(n, input$exp_rate),
           "Gamma" = rgamma(n, shape = input$gamma_shape, rate = input$gamma_rate),
           "Beta" = rbeta(n, input$beta_shape1, input$beta_shape2),
           "Poisson" = rpois(n, input$pois_lambda)
    )
  })
  
  # 2. Perform MLE
  # Use eventReactive to fit the model only when button is pressed
  mleFit <- eventReactive(input$go, {
    data <- simData()
    dist_name <- tolower(input$dist)
    
    # Use tryCatch to handle potential convergence errors
    tryCatch({
      if (dist_name == "beta") {
        # Beta distribution requires starting values for fitdistr
        MASS::fitdistr(data, "beta", start = list(shape1 = 1, shape2 = 1))
      } else {
        MASS::fitdistr(data, dist_name)
      }
    }, error = function(e) {
      # Return the error message if fitting fails
      return(paste("Error in fitdistr:", e$message))
    })
  })
  
  # 3. Render Outputs
  
  # Show the MLE results
  output$mleResults <- renderPrint({
    mleFit()
  })
  
  # Show the true parameters
  output$trueParams <- renderPrint({
    params <- switch(input$dist,
                     "Normal" = list(mean = input$norm_mean, sd = input$norm_sd),
                     "Exponential" = list(rate = input$exp_rate),
                     "Gamma" = list(shape = input$gamma_shape, rate = input$gamma_rate),
                     "Beta" = list(shape1 = input$beta_shape1, shape2 = input$beta_shape2),
                     "Poisson" = list(lambda = input$pois_lambda)
    )
    params
  })
  
  # Show a summary of the simulated data
  output$dataSummary <- renderPrint({
    summary(simData())
  })
  
  # 4. Render Plots
  
  # Plot for Continuous Distributions
  output$continuousPlot <- renderPlot({
    data <- simData()
    fit <- mleFit()
    
    # Check if fit was successful
    if (is.list(fit)) {
      params <- fit$estimate
      dist_name <- input$dist
      
      # Plot histogram
      hist(data, freq = FALSE, breaks = 30,
           main = paste("Histogram of Simulated", dist_name, "Data"),
           xlab = "Value")
      
      # Add kernel density (non-parametric)
      lines(density(data), col = "blue", lwd = 2)
      
      # Add MLE fitted density (parametric)
      x_curve <- seq(min(data), max(data), length.out = 200)
      
      y_curve <- switch(dist_name,
                        "Normal" = dnorm(x_curve, params["mean"], params["sd"]),
                        "Exponential" = dexp(x_curve, params["rate"]),
                        "Gamma" = dgamma(x_curve, params["shape"], params["rate"]),
                        "Beta" = dbeta(x_curve, params["shape1"], params["shape2"])
      )
      
      lines(x_curve, y_curve, col = "red", lwd = 2, lty = 2)
      
      legend("topright",
             legend = c("Kernel Density", "MLE-Fitted Density"),
             col = c("blue", "red"), lwd = 2, lty = c(1, 2))
    } else {
      # Plot a simple histogram if fit failed
      hist(data, freq = FALSE, breaks = 30,
           main = "Histogram of Data (Fit Failed)",
           xlab = "Value")
    }
  })
  
  # Plot for Discrete Distribution (Poisson)
  output$discretePlot <- renderPlot({
    data <- simData()
    fit <- mleFit()
    
    # Check if fit was successful
    if (is.list(fit)) {
      lambda_est <- fit$estimate["lambda"]
      
      # Calculate empirical frequencies
      tbl <- table(data)
      max_val <- max(as.numeric(names(tbl)))
      emp_probs <- tbl / length(data)
      
      # Calculate fitted probabilities
      x_vals <- 0:max_val
      fit_probs <- dpois(x_vals, lambda = lambda_est)
      
      # Plot empirical frequencies
      plot(emp_probs, pch = 16, col = "blue",
           main = "Poisson Data: Empirical vs. Fitted Probabilities",
           xlab = "Count", ylab = "Probability",
           xlim = c(0, max_val),
           ylim = c(0, max(c(emp_probs, fit_probs))))
      
      # Overlay fitted probabilities
      points(x_vals, fit_probs, col = "red", pch = "x", cex = 1.5)
      
      legend("topright",
             legend = c("Empirical Probabilities", "MLE-Fitted Probabilities"),
             col = c("blue", "red"), pch = c(16, "x"))
    } else {
      # Simple plot if fit failed
      plot(table(data) / length(data), pch = 16, col = "blue",
           main = "Empirical Probabilities (Fit Failed)",
           xlab = "Count", ylab = "Probability")
    }
  })
}

# Run the application
shinyApp(ui = ui, server = server)
