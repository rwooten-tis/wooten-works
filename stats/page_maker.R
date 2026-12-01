library(shiny)
library(bslib)
library(htmltools)
library(keys)

page_number <- function(input,output,session){
  renderText({print(input$nextPage - input$previousPage)})
}
