sample_server <- function(input,output,session){
  renderPlot({
    data <- switch(input$dist,
                   "Normal" = rnorm(input$obs),
                   "Uniform" = runif(input$obs))
    hist(data, col = "#007bc2", border = "white", main = paste("Distribution:", input$dist))
  })
}

