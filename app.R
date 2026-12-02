library(shiny)
library(bslib)
library(htmltools)
library(keys)
library(markdown)
# Source external module scripts from the stats folder if available
if (file.exists("stats/chapter1.R")) {
  source("stats/chapter1.R")
}

ui <- page_navbar(
  title = "Wooten Works Productions",
  theme = bs_theme(version = 5, bootswatch = "cosmo"),
  
  # Tab 1: Home / About
  nav_panel("Home",
            layout_column_wrap(
              width = 1 / 2,
              card(
                card_header("About Rebecca D. Wooten, Ph.D."),
                card_body(
                  p(em("Living at the intersection of mathematics and metaphor, logic and longing.")),
                  p("By training, I am a statistician and applied mathematician. I spent over two decades teaching at the University of South Florida, publishing theories on implicit regression, modeling hurricanes, and building statistical tools."),
                  p("In 2014, a diagnosis of early-onset Parkinson’s disease—and later, Deep Brain Stimulation and a spinal fracture—pulled me away from the traditional classroom. Instead of letting my curiosity shrink, I pivoted into game development, digital art, poetry, and fiction."),
                  p("Through Wooten-Works Productions, I write algorithms that translate words into color, build analytical tools for writers, and publish works including ", em("Shades of Me"), ", ", em("A Mediterranean Connection"), ", and ", em("The Quintessence Odyssey"), "."),
                  p(strong("“Data turns into information, information to knowledge—but wisdom is what you do with that knowledge.”")
                  )
                )
              ),
              card(
                card_header("Where Creativity, Education, and Research Collide"),
                card_body(
                  p("Welcome to Wooten Works. Use the tabs above to explore:"),
                  tags$ul(
                    tags$li(strong("Writing:"), " Featured novels, white papers, and downloadable PDF research articles."),
                    tags$li(strong("Digital Art & Restorations:"), " Six interactive galleries spanning photo restorations, acrylics, voxel art, and 3D builds."),
                    tags$li(strong("Statistics & Code:"), " Interactive R statistical tools and chapter modules."),
                    tags$li(strong("Blog:"), " Essays on the writing craft, data, and creative workflows.")
                  )
                )
              )
            )
  ),
  
  # Tab 2: Writing (Novels, White Papers, Articles)
  nav_panel("Writing",
            navset_pill(
              nav_panel("The Quintessence Odyssey & White Papers",
                        fluidPage(
                          h3("Featured Works"),
                          p("Final stages and publications, including The Quintessence Odyssey and accompanying white papers."),
                          hr(),
                          uiOutput("booksFeatured")
                        )
              ),
              nav_panel("Articles & Research",
                        fluidPage(
                          h3("Published Articles"),
                          p("Browse and download available research papers and articles in PDF format."),
                          hr(),
                          uiOutput("articlesList")
                        )
              ),
              nav_panel("Coming Soon",
                        fluidPage(
                          h3("Upcoming Releases"),
                          p("Sneak peeks at books and projects currently in development."),
                          hr(),
                          uiOutput("comingSoonList")
                        )
              )
            )
  ),
  
  # Tab 3: Digital Art & Restorations (Categorized Subfolders with Nav Controls)
  nav_panel("Digital Art & Restorations",
            fluidPage(
              h3("Visual Gallery"),
              p("Explore photo restorations, digital illustrations, acrylic art, voxel art, and 3D builds. Use buttons or Left/Right arrow keys to navigate."),
              hr(),
              navset_pill(
                nav_panel("Photo Restorations", uiOutput("gallery_restorations")),
                nav_panel("Digital Illustrations", uiOutput("gallery_illustrations")),
                nav_panel("Acrylic Art", uiOutput("gallery_acrylic")),
                nav_panel("Firefly Manipulated Art", uiOutput("gallery_firefly")),
                nav_panel("Voxel Art", uiOutput("gallery_voxel")),
                nav_panel("3D Builds", uiOutput("gallery_3d_builds"))
              )
            )
  ),
  
  # Tab 4: Statistics & Code
  nav_panel("Statistics & Code",
            if (exists("chapter1_ui")) chapter1_ui() else fluidPage(p("Statistics module loading..."))
  ),
  
  # Tab 5: Blog
  nav_panel(
    "Blog",
    fluidPage(
      h3("Latest Posts"),
      p("Reflections on writing, statistics, art, and technology."),
      hr(),
      uiOutput("blogPosts")
    )
  )
  
)

server <- function(input, output, session) {
  
  # Enable global keyboard shortcuts via keys package
  useKeys()
  
  # Call Chapter 1 server logic module if available
  if (exists("chapter1_server")) {
    chapter1_server(input, output, session)
  }
  
  # 1. Featured Books / Quintessence Odyssey Logic
  output$booksFeatured <- renderUI({
    book_covers <- list.files("assets/books", pattern = "\\.(jpg|jpeg|png)$", ignore.case = TRUE)
    
    card(
      card_header("The Quintessence Odyssey"),
      card_body(
        layout_column_wrap(
          width = 1 / 2,
          if (length(book_covers) > 0) {
            tags$img(src = paste0("books/", book_covers[1]), style = "width:100%; max-height:400px; object-fit:contain; border-radius:4px;")
          } else {
            p("Cover image coming soon. Place cover image in assets/books/.")
          },
          div(
            h4("Final Stages & Publication"),
            p("The Quintessence Odyssey is currently in its final finishing stages. Explore the official book blurbs, descriptions, and accompanying white paper publications here."),
            tags$ul(
              tags$li("White Paper: Core Architecture & Concepts"),
              tags$li("Novel Synopsis & Character Lore")
            )
          )
        )
      )
    )
  })
  
  # 2. PDF Articles List Logic
  output$articlesList <- renderUI({
    pdf_files <- list.files("content/articles", pattern = "\\.pdf$", ignore.case = TRUE)
    
    if (length(pdf_files) == 0) {
      return(p("No article PDFs found in content/articles/. Drop your PDFs in that folder to display them here."))
    }
    
    tagList(
      lapply(pdf_files, function(file) {
        card(
          style = "margin-bottom: 15px;",
          card_body(
            h4(tools::file_path_sans_ext(file)),
            p("Click below to view or download the published article PDF."),
            tags$a(href = paste0("articles/", file), class = "btn btn-primary btn-sm", target = "_blank", "View / Download PDF")
          )
        )
      })
    )
  })
  
  # 3. Coming Soon Books Logic
  output$comingSoonList <- renderUI({
    coming_files <- list.files("content/coming_soon", pattern = "\\.(md|txt)$", ignore.case = TRUE)
    
    if (length(coming_files) == 0) {
      return(p("Stay tuned! Upcoming book blurbs and teasers will appear here soon."))
    }
    
    tagList(
      lapply(coming_files, function(file) {
        content <- readLines(file.path("content/coming_soon", file), warn = FALSE)
        card(
          card_body(
            h4(tools::file_path_sans_ext(file)),
            p(paste(content, collapse = " "))
          )
        )
      })
    )
  })
  
  # Generic gallery navigation server generator
  createGalleryServer <- function(subfolder) {
    # Reactive value tracking current index
    currentIndex <- reactiveVal(1)
    
    # Observe Action Buttons
    observeEvent(input[[paste0("prev_", subfolder)]], {
      current <- currentIndex()
      dir_path <- file.path("www/art", subfolder)
      art_files <- list.files(dir_path, pattern = "\\.(jpg|jpeg|png|gif)$", ignore.case = TRUE)
      if (length(art_files) > 0) {
        new_val <- ifelse(current > 1, current - 1, length(art_files))
        currentIndex(new_val)
      }
    })
    
    observeEvent(input[[paste0("next_", subfolder)]], {
      current <- currentIndex()
      dir_path <- file.path("www/art", subfolder)
      art_files <- list.files(dir_path, pattern = "\\.(jpg|jpeg|png|gif)$", ignore.case = TRUE)
      if (length(art_files) > 0) {
        new_val <- ifelse(current < length(art_files), current + 1, 1)
        currentIndex(new_val)
      }
    })
    
    # Observe Keyboard Arrow Keys (Left = Previous, Right = Next)
    observeEvent(input$keyPress, {
      req(input$keyPress)
      # Check if current tab is active (keys apply globally or per page; keeping it responsive)
      current <- currentIndex()
      dir_path <- file.path("www/art", subfolder)
      art_files <- list.files(dir_path, pattern = "\\.(jpg|jpeg|png|gif)$", ignore.case = TRUE)
      if (length(art_files) == 0) return()
      
      if (input$keyPress == "ArrowLeft") {
        new_val <- ifelse(current > 1, current - 1, length(art_files))
        currentIndex(new_val)
      } else if (input$keyPress == "ArrowRight") {
        new_val <- ifelse(current < length(art_files), current + 1, 1)
        currentIndex(new_val)
      }
    })
    
    renderUI({
      dir_path <- file.path("www/art", subfolder)
      if (!dir.exists(dir_path)) {
        return(p(paste("Folder 'www/art/", subfolder, "' not yet created.")))
      }
      
      art_files <- list.files(dir_path, pattern = "\\.(jpg|jpeg|png|gif)$", ignore.case = TRUE)
      
      if (length(art_files) == 0) {
        return(p(paste("No images found in www/art/", subfolder, "/.")))
      }
      
      # Ensure index is within bounds
      idx <- min(currentIndex(), length(art_files))
      file <- art_files[idx]
      
      tagList(
        div(
          style = "text-align: center; margin-bottom: 20px;",
          actionButton(paste0("prev_", subfolder), "⬅ Previous", class = "btn-secondary me-2"),
          actionButton(paste0("next_", subfolder), "Next ➡", class = "btn-primary")
        ),
        card(
          card_body(
            style = "text-align: center;",
            tags$img(
              src = paste0("art/", subfolder, "/", file), 
              style = "max-height: 500px; width: auto; max-width: 100%; object-fit: contain; border-radius: 4px;"
            ),
            p(tags$strong(tools::file_path_sans_ext(file)), style = "margin-top: 15px; font-size: 1.1rem;"),
            p(paste("Item", idx, "of", length(art_files)), style = "color: #6c757d; font-size: 0.9rem;")
          )
        )
      )
    })
  }
  
  # Assign gallery outputs
  output$gallery_restorations <- createGalleryServer("restorations")
  output$gallery_illustrations <- createGalleryServer("illustrations")
  output$gallery_acrylic <- createGalleryServer("acrylic")
  output$gallery_firefly <- createGalleryServer("firefly")
  output$gallery_voxel <- createGalleryServer("voxel")
  output$gallery_3d_builds <- createGalleryServer("3d_builds")

  
  # Dynamic Blog Reader Logic
  output$blogPosts <- renderUI({
    blog_files <- sort(
      list.files("content/blog", pattern = "\\.md$", ignore.case = TRUE),
      decreasing = TRUE
    )
    
    if (length(blog_files) == 0) {
      return(p("No blog posts found in content/blog/. Drop a .md file there to publish!"))
    }
    
    tagList(
      lapply(blog_files, function(file) {
        card(
          style = "margin-bottom: 20px;",
          card_body(
            includeMarkdown(file.path("content/blog", file))
          )
        )
      })
    )
  })
  
}

shinyApp(ui, server)