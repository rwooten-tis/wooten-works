page_number <- function(input, output, session){
  renderText({page_counter <- input$nextPage - input$previousPage ; page_counter})
}

populate_page <- function(input,output,session){
  populate()
}