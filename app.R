library(shiny)
library(shinyjs)
library(bslib)
source("R/inat_api.R")

ui <- fluidPage(
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  useShinyjs(),
  
  tags$head(
    tags$style(HTML("
      .photo-container { 
        height: 600px; 
        overflow-y: auto; 
        text-align: center; 
        background: #f8f9fa; 
        border-radius: 5px;
        padding: 10px;
        display: flex;
        flex-wrap: wrap;
        justify_content: center;
        align-items: center;
      }
      .obs-photo {
        max-height: 580px;
        max-width: 100%;
        margin: 5px;
        border: 1px solid #ddd;
        cursor: pointer;
        transition: transform 0.2s;
      }
      .obs-photo:hover {
        transform: scale(1.02);
        border-color: #007bff;
      }
      #lightbox {
        position: fixed;
        top: 0; left: 0; width: 100%; height: 100%;
        background: rgba(0,0,0,0.9);
        z-index: 9999;
        display: none;
        justify-content: center;
        align-items: center;
      }
      #lightbox img {
        max-width: 95%;
        max-height: 95%;
        cursor: zoom-in;
        transition: transform 0.2s;
      }
      #lightbox img.zoomed {
        max-width: none;
        max-height: none;
        transform: scale(1.5);
        cursor: zoom-out;
      }
    ")),
    tags$script(HTML("
      $(document).on('keydown', function(e) {
        if (e.key === '1') { $('#btn_present').click(); }
        if (e.key === '2') { $('#btn_absent').click(); }
        if (e.key === '3') { $('#btn_unable').click(); }
        if (e.key === ' ' || e.key === 'ArrowRight') { $('#btn_skip').click(); }
        if (e.key === 'Escape') { $('#lightbox').hide(); $('#lightbox-img').removeClass('zoomed'); }
      });
      
      function showLightbox(src) {
        $('#lightbox-img').attr('src', src).removeClass('zoomed');
        $('#lightbox').css('display', 'flex');
      }
    "))
  ),
  
  # Custom Lightbox
  tags$div(id = "lightbox", 
           onclick = "if(event.target.id === 'lightbox') { $('#lightbox').hide(); $('#lightbox-img').removeClass('zoomed'); }",
           tags$img(id = "lightbox-img", onclick = "$(this).toggleClass('zoomed'); event.stopPropagation();")
  ),
  
  titlePanel("iNaturalist Banding Assessor"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Controls"),
      actionButton("btn_present", "1. Present", class = "btn-success btn-lg w-100 mb-2"),
      actionButton("btn_absent", "2. Absent", class = "btn-warning btn-lg w-100 mb-2"),
      actionButton("btn_unable", "3. Unable to Determine", class = "btn-secondary btn-lg w-100 mb-2"),
      hr(),
      actionButton("btn_skip", "Skip (Space)", class = "btn-light w-100"),
      
      div(class = "keyboard-shortcut-help",
          "Keyboard Shortcuts:", tags$br(),
          "1: Present", tags$br(),
          "2: Absent", tags$br(),
          "3: Unable", tags$br(),
          "Space: Skip"
      ),
      
      hr(),
      h5("Observation Info"),
      textOutput("obs_taxon"),
      textOutput("obs_date"),
      textOutput("obs_place"),
      uiOutput("obs_link")
    ),
    
    mainPanel(
      width = 9,
      div(class = "photo-container",
          uiOutput("photo_gallery")
      )
    )
  )
)

server <- function(input, output, session) {
  
  # Load Config
  config <- reactive({
    load_config()
  })
  
  # State
  observations <- reactiveVal(list())
  current_index <- reactiveVal(1)
  
  # Load Observations on Start
  observeEvent(TRUE, {
    cfg <- config()
    # Query: Target species, Place, Missing 'Banding Assessed' field
    # We assume config has field IDs.
    
    # Example query
    if (!is.null(cfg$target_species_id) && !is.null(cfg$field_ids$banding_assessed_field_id)) {
      showNotification("Loading observations...", type = "message")
      
      # Using 'without_field' param if supported, or fetch and filter
      # The API supports 'without_observation_field_id' (undocumented in some places, but usually works)
      # Or we just fetch recent ones and filter in R.
      
      # Let's try to fetch 50
      res <- get_observations(
        taxon_id = cfg$target_species_id,
        place_id = cfg$target_place_id,
        per_page = 50
      )
      
      if (!is.null(res$results)) {
        # Filter in R to be safe
        field_id <- cfg$field_ids$banding_assessed_field_id
        
        # Handle Data Frame (common case) vs List
        if (is.data.frame(res$results)) {
           # Check if column exists
           if (!"observation_field_values" %in% names(res$results)) {
             missing_idx <- seq_len(nrow(res$results))
           } else {
             # Get indices of rows missing the field
             # 'observation_field_values' is usually a list-column of data frames
             # Use vapply to ensure logical vector return
             missing_idx <- which(vapply(res$results$observation_field_values, function(x) {
               if (is.null(x) || length(x) == 0) return(TRUE)
               if (is.data.frame(x)) {
                 # Check if target field ID is present in this observation's OFVs
                 return(!field_id %in% x$observation_field_id)
               }
               return(TRUE) 
             }, logical(1)))
           }
           
           # Convert filtered DF to list of lists for easier access in app
           if (length(missing_idx) > 0) {
             subset_df <- res$results[missing_idx, ]
             # Convert to list structure manually using JSON cycle (safest for nested lists)
             observations(fromJSON(toJSON(subset_df), simplifyVector = FALSE))
           }
           
        } else {
           # Handle list case (if simplified=FALSE was used)
           to_review <- Filter(function(o) {
              ofvs <- o$observation_field_values
              if (length(ofvs) == 0) return(TRUE)
              # Check inside the OFV list/df
              ids <- if(is.data.frame(ofvs)) ofvs$observation_field_id else sapply(ofvs, function(x) x$observation_field_id)
              !field_id %in% ids
           }, res$results)
           observations(to_review)
        }
        
        showNotification(paste("Loaded", length(observations()), "observations."), type = "message")
      }
    } else {
      showNotification("Please configure config.json first.", type = "warning")
    }
  }, once = TRUE)
  
  current_obs <- reactive({
    obs_list <- observations()
    idx <- current_index()
    if (idx <= length(obs_list)) {
      obs_list[[idx]]
    } else {
      NULL
    }
  })
  
  output$obs_taxon <- renderText({
    req(current_obs())$taxon$name
  })
  
  output$obs_date <- renderText({
    req(current_obs())$observed_on
  })
  
  output$obs_place <- renderText({
    req(current_obs())$place_guess
  })
  
  output$obs_link <- renderUI({
    o <- req(current_obs())
    a(href = paste0("https://www.inaturalist.org/observations/", o$id), 
      "View on iNaturalist", target = "_blank")
  })
  
  output$photo_gallery <- renderUI({
    o <- current_obs()
    if (is.null(o)) return(h3("No more observations to review!"))
    
    photos <- o$photos
    if (length(photos) == 0) return("No photos.")
    
    # photos is usually a list or DF
    tagList(
      lapply(photos, function(p) {
        url <- p$url
        # Upgrade to large
        url <- gsub("square", "large", url)
        
        tags$img(src = url, 
                 class = "obs-photo",
                 onclick = paste0("showLightbox('", url, "')"))
      })
    )
  })
  
  # Actions
  submit_assessment <- function(value) {
    o <- current_obs()
    if (is.null(o)) return()
    
    showNotification(paste("Setting:", value), type = "message", duration = 1)
    
    # API Call
    cfg <- config()
    field_id <- cfg$field_ids$banding_assessed_field_id
    
    # Async future or just blocking? Blocking is fine for hundreds/min if API is fast.
    # "hundreds a minute" = >1 per second. Blocking might be slow (200-500ms latency).
    # But R is single threaded.
    
    tryCatch({
      set_observation_field_value(o$id, field_id, value)
    }, error = function(e) {
      showNotification("Error updating observation", type = "error")
    })
    
    # Move to next
    current_index(current_index() + 1)
    
    # Prefetch/Reload if empty?
    if (current_index() > length(observations())) {
      showNotification("End of batch. Reloading...", type = "warning")
      # Trigger reload (simplest is generic reload logic, but for now just stop)
    }
  }
  
  observeEvent(input$btn_present, { submit_assessment("Present") })
  observeEvent(input$btn_absent, { submit_assessment("Absent") })
  observeEvent(input$btn_unable, { submit_assessment("Unable to Determine") })
  observeEvent(input$btn_skip, { current_index(current_index() + 1) })
  
}

shinyApp(ui, server)

