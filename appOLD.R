library(shiny)
library(bslib)
library(htmltools)
library(keys)

source("stats/sample_page.R")
source("stats/chapter01.R")
source("stats/definitions.R")
source("stats/notations.R")
source("stats/draw_person.R")
source("stats/page_maker.R")

ui <- page_navbar(
  title = "Wooten Works Productions",
  theme = bs_theme(version = 5, bootswatch = "cosmo"),
  
  nav_panel("Home",
            layout_column_wrap(
              width = 1 / 2,
              card(
                card_header("Where Creativity, Education, and Research Collide"),
                card_body(
                  p("Welcome to Wooten Works. This site houses research, statistics coding, interactive tools, novels, digital art, and photo restorations.")
                )
              ),
              card(
                card_header("Navigation"),
                card_body(
                  p("Explore the tabs above to view interactive statistics apps, digital galleries, and recent writing.")
                )
              )
            )
  ),
  
  nav_panel("Statistics & Code",
            fluidPage(
              sidebarLayout(
                sidebarPanel(
                  sliderInput("obs", "Number of observations:", min = 10, max = 500, value = 100),
                  selectInput("dist", "Distribution Type:", choices = c("Normal", "Uniform")),
                  actionButton("previousPage", "\u23F4"),
                  actionButton("nextPage", "\u23F5")
                ),
                mainPanel(
                  card(
                    p("Page Number"),
                    textOutput("textPageNumber")
                  ),
                  card(
                    textOutput("textTerm")
                  ),
                  card(
                    textOutput("textDefinition")
                  ),
                  card(
                    plotOutput("pagePlot")
                  )
                )
              )
            )
  ),
  
  nav_panel("Digital Art & Restorations",
            fluidPage(
              h3("Visual Gallery"),
              p("A showcase of digital art and historical photo restorations."),
              hr(),
              navset_pill(
                nav_panel("Photo Restorations", uiOutput("gallery_restorations")),
                nav_panel("Digital Illustrations", uiOutput("gallery_illustrations")),
                nav_panel("Acrylic Art", uiOutput("gallery_acrylic")),
                nav_panel("Voxel Art", uiOutput("gallery_voxel")),
                nav_panel("3D Builds", uiOutput("gallery_3d_builds"))
              )
            )
  ),
  
  nav_panel("Writing",
            navset_pill(
              nav_panel("Books", h4("Published Novels"), p("Book summaries and info.")),
              nav_panel("Articles", h4("Published Articles"), p("Research papers and articles."))
            )
  ),
  
  nav_panel("Blog",
            fluidPage(
              h4("Latest Posts"),
              p("Blog content coming soon.")
            )
  )
)

server <- function(input, output, session) {
  
  # Enable keyboard navigation keys if needed
  useKeys()
  
  # Example reactive mapping for your stats tab (adjust based on your module design)
  output$textPageNumber <- renderText({
    "Page 1" # Replace or wire up with your page_number reactive logic
  })
  
  output$textTerm <- renderText({
    "Statistical Terminology" # Wire up to get_term() if it returns a string
  })
  
  output$textDefinition <- renderText({
    "Definition goes here..." # Wire up to define_term()
  })
  
  output$pagePlot <- renderPlot({
    data <- switch(input$dist,
                   "Normal" = rnorm(input$obs),
                   "Uniform" = runif(input$obs))
    hist(data, col = "#007bc2", border = "white", main = paste("Distribution:", input$dist))
  })
  
  # Helper function to generate art galleries side-by-side with controlled sizing
  renderArtGallery <- function(subfolder) {
    renderUI({
      dir_path <- file.path("www/art", subfolder)
      if (!dir.exists(dir_path)) {
        return(p(paste("Folder 'www/art/", subfolder, "' not yet created.")))
      }
      
      art_files <- list.files(dir_path, pattern = "\\.(jpg|jpeg|png|gif)$", ignore.case = TRUE)
      
      if (length(art_files) == 0) {
        return(p(paste("No images found in www/art/", subfolder, "/.")))
      }
      
      layout_column_wrap(
        width = "450px", # Sets a comfortable minimum width so exactly two fit side-by-side on standard screens
        fixed_width = FALSE,
        lapply(art_files, function(file) {
          card(
            card_body(
              style = "text-align: center;", # Centers image and text inside the card
              tags$img(
                src = paste0("art/", subfolder, "/", file), 
                style = "max-height: 350px; width: auto; max-width: 100%; object-fit: contain; border-radius: 4px;"
              ),
              p(tags$strong(tools::file_path_sans_ext(file)), style = "margin-top: 10px; font-size: 0.9rem;")
            )
          )
        })
      )
    })
  }  # Assign art gallery outputs to respective subfolders[cite: 3]
  # Dedicated gallery for Photo Restorations (Pairs Original & Restored side-by-side)
  # Dedicated gallery for Photo Restorations (Pairs Original & Restored side-by-side with fixed sizing)
  output$gallery_restorations <- renderUI({
    dir_path <- "www/art/restorations"
    if (!dir.exists(dir_path)) {
      return(p("Folder 'www/art/restorations' not yet created."))
    }
    
    # Find all original images
    originals <- list.files(dir_path, pattern = "(_Original|original)\\.(jpg|jpeg|png|gif)$", ignore.case = TRUE)
    
    if (length(originals) == 0) {
      return(p("No restoration pairs found. Ensure your files are named with '_Original' and '_Restored' suffixes."))
    }
    
    tagList(
      lapply(originals, function(orig_file) {
        # Derive the base name to find its matching restoration
        base_name <- sub("(_Original|original)\\..*$", "", orig_file, ignore.case = TRUE)
        ext <- tools::file_ext(orig_file)
        
        # Look for the matching restored file
        restored_candidates <- list.files(dir_path, pattern = paste0("^", base_name, "(_Restored|restored)\\.", ext, "$"), ignore.case = TRUE)
        
        if (length(restored_candidates) == 0) {
          return(NULL) # Skip if a pair isn't complete yet
        }
        rest_file <- restored_candidates[1]
        
        # Format a clean title from the filename
        title_text <- gsub("_", " ", base_name)
        
        # Create a single unified card for the pair
        card(
          class = "mb-4 shadow-sm",
          card_header(tags$strong(title_text), style = "font-size: 1.1rem;"),
          card_body(
            layout_column_wrap(
              width = 1 / 2,
              fixed_width = FALSE,
              # Left Column: Original
              div(
                style = "text-align: center;",
                tags$img(
                  src = paste0("art/restorations/", orig_file), 
                  style = "max-height: 400px; width: 100%; height: auto; object-fit: contain; border-radius: 4px;"
                ),
                p("Original", style = "margin-top: 8px; font-weight: 600; color: #6c757d; font-size: 0.95rem;")
              ),
              # Right Column: Restored
              div(
                style = "text-align: center;",
                tags$img(
                  src = paste0("art/restorations/", rest_file), 
                  style = "max-height: 400px; width: 100%; height: auto; object-fit: contain; border-radius: 4px;"
                ),
                p("Restored", style = "margin-top: 8px; font-weight: 600; color: #007bc2; font-size: 0.95rem;")
              )
            )
          )
        )
      })
    )
  })
  output$gallery_illustrations <- renderArtGallery("illustrations")
  output$gallery_acrylic <- renderArtGallery("acrylic")
  output$gallery_voxel <- renderArtGallery("voxel")
  output$gallery_3d_builds <- renderArtGallery("3d_builds")
}

shinyApp(ui, server)