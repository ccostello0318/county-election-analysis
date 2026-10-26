
library(shiny)
library(leaflet)
library(sf)
library(dplyr)
library(urbnmapr)

# ============================================================
# LOAD AND TRANSFORM MAP DATA
# ============================================================

states <- get_urbn_map("states", sf = TRUE) |>
  st_transform(4326)

counties <- get_urbn_map("counties", sf = TRUE) |>
  st_transform(4326)

# ============================================================
# CONFIGURATION: STATES INCLUDED IN EACH ELECTION
# ============================================================

senate_states <- c(
  "AL", "AK", "AR", "CO", "DE", "FL", "GA",
  "ID", "IL", "IA", "KS", "KY", "LA", "ME",
  "MA", "MI", "MN", "MS", "MT", "NE", "NH",
  "NJ", "NM", "NC", "OH", "OK", "OR", "RI",
  "SC", "SD", "TN", "TX", "VA", "WV", "WY"
)

governor_states <- c(
  "AL", "AK", "AR", "CA", "CO", "CT", "FL",
  "GA", "HI", "ID", "IL", "IA", "KS", "ME",
  "MA", "MI", "MN", "NE", "NV", "NH", "NM",
  "NY", "OH", "OK", "OR", "PA", "RI", "SC",
  "SD", "TN", "TX", "VT", "WI", "WY"
)

# ============================================================
# USER INTERFACE
# ============================================================

ui <- fluidPage(
  
  titlePanel("Explore the United States"),
  
  sidebarLayout(
    
    sidebarPanel(
      width = 3,
      
      selectInput(
        inputId = "race_type",
        label = "Election type",
        choices = c(
          "Senate" = "senate",
          "Governor" = "governor"
        ),
        selected = "senate"
      ),
      
      hr(),
      
      h4("State selection"),
      
      textOutput("selection"),
      
      br(),
      
      actionButton(
        inputId = "back",
        label = "← Back to all states",
        width = "100%"
      ),
      
      hr(),
      
      h4("Map legend"),
      
      tags$div(
        style = "display:flex; align-items:center; margin-bottom:8px;",
        tags$div(
          style = paste(
            "width:18px;height:18px;",
            "background:#4C91C6;",
            "border:1px solid #999;margin-right:8px;"
          )
        ),
        "Included state"
      ),
      
      tags$div(
        style = "display:flex; align-items:center;",
        tags$div(
          style = paste(
            "width:18px;height:18px;",
            "background:#D3D3D3;",
            "border:1px solid #999;margin-right:8px;"
          )
        ),
        "Excluded state"
      ),
      
      br(),
      
      helpText(
        "Only included states can be selected. ",
        "The map cannot be dragged or manually zoomed."
      )
    ),
    
    mainPanel(
      width = 9,
      
      leafletOutput(
        outputId = "map",
        height = "80vh"
      )
    )
  )
)

# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {
  
  selected_state <- reactiveVal(NULL)
  
  # ----------------------------------------------------------
  # Determine which states are included
  # ----------------------------------------------------------
  
  included_states <- reactive({
    
    if (input$race_type == "senate") {
      senate_states
    } else {
      governor_states
    }
    
  })
  
  # ----------------------------------------------------------
  # Add inclusion flag to state polygons
  # ----------------------------------------------------------
  
  map_states <- reactive({
    
    states |>
      mutate(
        included = state_abbv %in% included_states()
      )
    
  })
  
  # ----------------------------------------------------------
  # Display current selection in sidebar
  # ----------------------------------------------------------
  
  output$selection <- renderText({
    
    if (is.null(selected_state())) {
      
      paste0(
        "Election: ",
        if (input$race_type == "senate") {
          "Senate"
        } else {
          "Governor"
        },
        "\n\nSelect a colored state to explore its counties."
      )
      
    } else {
      
      state_name <- states |>
        filter(state_abbv == selected_state()) |>
        pull(state_name) |>
        first()
      
      paste("Selected state:", state_name)
      
    }
    
  })
  
  # ----------------------------------------------------------
  # Fixed map options
  # ----------------------------------------------------------
  
  fixed_map_options <- leafletOptions(
    dragging = FALSE,
    zoomControl = FALSE,
    scrollWheelZoom = FALSE,
    doubleClickZoom = FALSE,
    touchZoom = FALSE,
    boxZoom = FALSE,
    keyboard = FALSE,
    zoomSnap = 0
  )
  
  # ----------------------------------------------------------
  # Draw national state map
  # ----------------------------------------------------------
  
  draw_states <- function() {
    
    leafletProxy("map") |>
      clearShapes() |>
      addPolygons(
        data = map_states(),
        
        # Excluded states receive no clickable layer ID
        layerId = ~ifelse(
          included,
          state_abbv,
          NA_character_
        ),
        
        label = ~state_name,
        
        fillColor = ~ifelse(
          included,
          "#4C91C6",
          "#D3D3D3"
        ),
        
        fillOpacity = 1,
        
        color = "#FFFFFF",
        weight = 1,
        
        highlightOptions = highlightOptions(
          weight = 2,
          color = "#222222",
          fillOpacity = 1,
          bringToFront = TRUE
        )
      ) |>
      setView(
        lng = -96,
        lat = 38.5,
        zoom = 3.5
      )
    
  }
  
  # ----------------------------------------------------------
  # Initial national map
  # No background tiles are added
  # ----------------------------------------------------------
  
  output$map <- renderLeaflet({
    
    leaflet(
      options = fixed_map_options
    ) |>
      addPolygons(
        data = map_states(),
        
        layerId = ~ifelse(
          included,
          state_abbv,
          NA_character_
        ),
        
        label = ~state_name,
        
        fillColor = ~ifelse(
          included,
          "#4C91C6",
          "#D3D3D3"
        ),
        
        fillOpacity = 1,
        
        color = "#FFFFFF",
        weight = 1,
        
        highlightOptions = highlightOptions(
          weight = 2,
          color = "#222222",
          fillOpacity = 1,
          bringToFront = TRUE
        )
      ) |>
      setView(
        lng = -96,
        lat = 38.5,
        zoom = 3.5
      )
    
  })
  
  # ----------------------------------------------------------
  # Change election type
  # ----------------------------------------------------------
  
  observeEvent(input$race_type, {
    
    selected_state(NULL)
    
    draw_states()
    
  }, ignoreInit = TRUE)
  
  # ----------------------------------------------------------
  # Click included state to display its counties
  # ----------------------------------------------------------
  
  observeEvent(input$map_shape_click, {
    
    click <- input$map_shape_click
    
    req(click$id)
    
    # Ignore excluded states
    if (!(click$id %in% included_states())) {
      return()
    }
    
    # Do not open another state while viewing counties
    if (!is.null(selected_state())) {
      return()
    }
    
    selected_state(click$id)
    
    # Get state FIPS code
    state_fp <- states |>
      filter(state_abbv == click$id) |>
      pull(state_fips) |>
      first()
    
    # Find counties in selected state
    state_counties <- counties |>
      filter(state_fips == state_fp)
    
    if (nrow(state_counties) == 0) {
      
      showNotification(
        "No counties found for this state.",
        type = "warning"
      )
      
      selected_state(NULL)
      
      return()
    }
    
    # Calculate county map bounds
    bbox <- st_bbox(state_counties)
    
    # Display counties and automatically fit the selected state
    leafletProxy("map") |>
      clearShapes() |>
      addPolygons(
        data = state_counties,
        
        layerId = ~county_fips,
        
        label = ~county_name,
        
        popup = ~paste0(
          "<b>County:</b> ",
          county_name
        ),
        
        fillColor = "#65B891",
        fillOpacity = 0.75,
        
        color = "#FFFFFF",
        weight = 1,
        
        highlightOptions = highlightOptions(
          weight = 2,
          color = "#222222",
          fillOpacity = 0.9,
          bringToFront = TRUE
        )
      ) |>
      fitBounds(
        lng1 = bbox[["xmin"]],
        lat1 = bbox[["ymin"]],
        lng2 = bbox[["xmax"]],
        lat2 = bbox[["ymax"]]
      )
    
  })
  
  # ----------------------------------------------------------
  # Return to national map
  # ----------------------------------------------------------
  
  observeEvent(input$back, {
    
    selected_state(NULL)
    
    draw_states()
    
  })
  
}

# ============================================================
# RUN APPLICATION
# ============================================================

shinyApp(
  ui = ui,
  server = server
)
