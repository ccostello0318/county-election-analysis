
library(shiny)
library(leaflet)
library(sf)
library(dplyr)
library(urbnmapr)

# ============================================================
# LOAD MAP DATA
# ============================================================

states <- get_urbn_map("states", sf = TRUE) |>
  st_transform(4326)

counties <- get_urbn_map("counties", sf = TRUE) |>
  st_transform(4326)

# ============================================================
# STATES INCLUDED IN EACH ELECTION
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
# PERSISTENT DATA
# ============================================================

data_file <- "election_app_data.rds"

if (file.exists(data_file)) {
  saved_data <- readRDS(data_file)
} else {
  saved_data <- list(
    priors = list(),
    county_results = list(),
    state_reporting = list()
  )
}

if (is.null(saved_data$priors)) {
  saved_data$priors <- list()
}

if (is.null(saved_data$county_results)) {
  saved_data$county_results <- list()
}

if (is.null(saved_data$state_reporting)) {
  saved_data$state_reporting <- list()
}

# ============================================================
# USER INTERFACE
# ============================================================

ui <- fluidPage(
  
  tags$head(
    tags$style(HTML("
      html, body {
        height: 100%;
        width: 100%;
        margin: 0;
        padding: 0;
        overflow: hidden;
      }

      .container-fluid {
        height: 100vh;
        padding: 8px 12px;
        overflow: hidden;
      }

      .app-header {
        height: 48px;
        margin-bottom: 5px;
      }

      .app-header h3 {
        margin: 5px 0;
      }

      .app-columns {
        height: calc(100vh - 65px);
        overflow: hidden;
      }

      .left-panel, .right-panel, .map-panel {
        height: 100%;
        overflow: hidden;
        padding: 5px 10px;
      }

      .left-panel, .right-panel {
        background: #f5f5f5;
        border-radius: 5px;
      }

      .map-panel {
        padding: 0 5px;
      }

      .panel-heading {
        font-size: 16px;
        font-weight: 600;
        margin-top: 5px;
        margin-bottom: 8px;
      }

      .section-heading {
        font-size: 14px;
        font-weight: 600;
        margin-top: 10px;
        margin-bottom: 5px;
      }

      .form-group {
        margin-bottom: 7px;
      }

      .form-control {
        height: 30px;
        padding: 4px 7px;
      }

      label {
        margin-bottom: 2px;
        font-size: 12px;
      }

      .btn {
        padding: 5px 9px;
        font-size: 12px;
      }

      .result-card {
        background: white;
        border: 1px solid #ddd;
        border-radius: 5px;
        padding: 9px;
        margin-bottom: 8px;
      }

      .result-label {
        color: #666;
        font-size: 11px;
        margin-bottom: 3px;
      }

      .result-value {
        font-size: 19px;
        font-weight: 600;
      }

      .result-detail {
        font-size: 11px;
        color: #666;
      }

      .dem-text {
        color: #2166AC;
      }

      .rep-text {
        color: #B2182B;
      }

      .small-note {
        font-size: 10px;
        color: #666;
      }

      #map {
        height: calc(100vh - 75px) !important;
        width: 100%;
      }

      .leaflet-container {
        background: #ffffff;
      }

      .shiny-input-container {
        width: 100%;
      }

      @media (max-width: 900px) {
        html, body {
          overflow: auto;
        }

        .container-fluid, .app-columns,
        .left-panel, .right-panel, .map-panel {
          height: auto;
          overflow: visible;
        }

        #map {
          height: 60vh !important;
        }
      }
    "))
  ),
  
  fluidRow(
    class = "app-header",
    column(
      12,
      h3("Election Results Explorer")
    )
  ),
  
  fluidRow(
    class = "app-columns",
    
    # --------------------------------------------------------
    # LEFT SIDEBAR: CONTROLS
    # --------------------------------------------------------
    
    column(
      width = 3,
      class = "left-panel",
      
      div(
        class = "panel-heading",
        "Election Controls"
      ),
      
      selectInput(
        "race_type",
        "Election type",
        choices = c(
          "Senate" = "senate",
          "Governor" = "governor"
        ),
        selected = "senate"
      ),
      
      textOutput("selection"),
      
      actionButton(
        "back",
        "← All states",
        width = "100%"
      ),
      
      conditionalPanel(
        condition = "output.state_selected == true",
        
        hr(),
        
        div(
          class = "section-heading",
          "State Prior"
        ),
        
        numericInput(
          "prior_mean",
          "Prior mean (percentage points)",
          value = 0,
          step = 0.5
        ),
        
        numericInput(
          "prior_variance",
          "Prior variance",
          value = 25,
          min = 0.0001,
          step = 1
        ),
        
        actionButton(
          "save_prior",
          "Save prior",
          width = "100%"
        ),
        
        hr(),
        
        div(
          class = "section-heading",
          "County Results"
        ),
        
        selectizeInput(
          "county_select",
          "Search for a county",
          choices = NULL,
          options = list(
            placeholder = "Search county...",
            maxOptions = 1000
          )
        ),
        
        uiOutput("county_inputs"),
        
        actionButton(
          "save_county_results",
          "Save county results",
          width = "100%"
        ),
        
        textOutput("county_save_status")
      ),
      
      hr(),
      
      div(
        class = "section-heading",
        "Map Legend"
      ),
      
      tags$div(
        style = "font-size:11px;",
        tags$span(
          style = "color:#2166AC;font-weight:bold;",
          "■"
        ),
        " Democratic lead"
      ),
      
      tags$div(
        style = "font-size:11px;",
        tags$span(
          style = "color:#B2182B;font-weight:bold;",
          "■"
        ),
        " Republican lead"
      ),
      
      tags$div(
        style = "font-size:11px;",
        tags$span(
          style = "color:#777777;font-weight:bold;",
          "■"
        ),
        " Tie"
      ),
      
      tags$div(
        style = "font-size:11px;",
        tags$span(
          style = "color:#D3D3D3;font-weight:bold;",
          "■"
        ),
        " No results"
      ),
      
      tags$p(
        class = "small-note",
        "Darker colors indicate a higher estimated county reporting percentage."
      )
    ),
    
    # --------------------------------------------------------
    # CENTER: MAP
    # --------------------------------------------------------
    
    column(
      width = 6,
      class = "map-panel",
      
      leafletOutput("map")
    ),
    
    # --------------------------------------------------------
    # RIGHT SIDEBAR: CURRENT RESULTS
    # --------------------------------------------------------
    
    column(
      width = 3,
      class = "right-panel",
      
      div(
        class = "panel-heading",
        "Current Election Results"
      ),
      
      uiOutput("right_state_name"),
      
      div(
        class = "section-heading",
        "Statewide Reporting"
      ),
      
      numericInput(
        "state_reported",
        "Estimated reporting (%)",
        value = 0,
        min = 0,
        max = 100,
        step = 1
      ),
      
      actionButton(
        "save_state_reporting",
        "Save reporting estimate",
        width = "100%"
      ),
      
      hr(),
      
      uiOutput("results_summary"),
      
      div(
        class = "small-note",
        "Results are projections based on the county data entered in this application. They are not a live official election feed."
      )
    )
  )
)

# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {
  
  selected_state <- reactiveVal(NULL)
  
  app_data <- reactiveVal(saved_data)
  
  county_form <- reactiveVal(NULL)
  
  save_app_data <- function() {
    saveRDS(app_data(), data_file)
  }
  
  # ----------------------------------------------------------
  # ELECTION TYPE AND STATE
  # ----------------------------------------------------------
  
  included_states <- reactive({
    
    if (input$race_type == "senate") {
      senate_states
    } else {
      governor_states
    }
    
  })
  
  state_key <- reactive({
    
    req(selected_state())
    
    paste(
      input$race_type,
      selected_state(),
      sep = "_"
    )
    
  })
  
  map_states <- reactive({
    
    states |>
      mutate(
        included = state_abbv %in% included_states()
      )
    
  })
  
  output$state_selected <- reactive({
    !is.null(selected_state())
  })
  
  outputOptions(
    output,
    "state_selected",
    suspendWhenHidden = FALSE
  )
  
  output$selection <- renderText({
    
    if (is.null(selected_state())) {
      "Select a colored state on the map."
    } else {
      paste("Selected:", selected_state())
    }
    
  })
  
  output$right_state_name <- renderUI({
    
    if (is.null(selected_state())) {
      return(
        tags$p(
          "Select a state to view its results.",
          class = "small-note"
        )
      )
    }
    
    state_name <- states |>
      filter(state_abbv == selected_state()) |>
      pull(state_name) |>
      first()
    
    tags$h4(state_name)
    
  })
  
  # ----------------------------------------------------------
  # SELECTED STATE COUNTIES
  # ----------------------------------------------------------
  
  state_counties <- reactive({
    
    req(selected_state())
    
    state_fp <- states |>
      filter(state_abbv == selected_state()) |>
      pull(state_fips) |>
      first()
    
    counties |>
      filter(state_fips == state_fp) |>
      arrange(county_name)
    
  })
  
  # ----------------------------------------------------------
  # LOAD STATE PRIOR
  # ----------------------------------------------------------
  
  observeEvent(
    list(selected_state(), input$race_type),
    {
      
      req(selected_state())
      
      prior <- app_data()$priors[[state_key()]]
      
      if (is.null(prior)) {
        prior <- list(
          mean = 0,
          variance = 25
        )
      }
      
      updateNumericInput(
        session,
        "prior_mean",
        value = prior$mean
      )
      
      updateNumericInput(
        session,
        "prior_variance",
        value = prior$variance
      )
      
    },
    ignoreInit = TRUE
  )
  
  # ----------------------------------------------------------
  # SAVE STATE PRIOR
  # ----------------------------------------------------------
  
  observeEvent(input$save_prior, {
    
    req(selected_state())
    
    req(
      is.finite(input$prior_mean),
      is.finite(input$prior_variance),
      input$prior_variance > 0
    )
    
    updated <- app_data()
    
    updated$priors[[state_key()]] <- list(
      mean = input$prior_mean,
      variance = input$prior_variance
    )
    
    app_data(updated)
    save_app_data()
    
    showNotification("State prior saved.")
    
  })
  
  # ----------------------------------------------------------
  # LOAD STATE REPORTING ESTIMATE
  # ----------------------------------------------------------
  
  observeEvent(
    list(selected_state(), input$race_type),
    {
      
      req(selected_state())
      
      estimate <- app_data()$state_reporting[[state_key()]]
      
      updateNumericInput(
        session,
        "state_reported",
        value = if (is.null(estimate)) 0 else estimate
      )
      
    },
    ignoreInit = TRUE
  )
  
  # ----------------------------------------------------------
  # SAVE STATE REPORTING ESTIMATE
  # ----------------------------------------------------------
  
  observeEvent(input$save_state_reporting, {
    
    req(selected_state())
    
    req(
      is.finite(input$state_reported),
      input$state_reported >= 0,
      input$state_reported <= 100
    )
    
    updated <- app_data()
    
    updated$state_reporting[[state_key()]] <-
      input$state_reported
    
    app_data(updated)
    save_app_data()
    
    showNotification("State reporting estimate saved.")
    
  })
  
  # ----------------------------------------------------------
  # COUNTY SELECTOR
  # ----------------------------------------------------------
  
  observeEvent(selected_state(), {
    
    req(selected_state())
    
    county_data <- state_counties()
    
    choices <- setNames(
      as.character(county_data$county_fips),
      as.character(county_data$county_name)
    )
    
    updateSelectizeInput(
      session,
      "county_select",
      choices = choices,
      selected = character(0),
      server = TRUE
    )
    
  }, ignoreInit = TRUE)
  
  # ----------------------------------------------------------
  # LOAD SELECTED COUNTY
  # ----------------------------------------------------------
  
  observeEvent(
    list(selected_state(), input$county_select),
    {
      
      req(selected_state(), input$county_select)
      
      fips <- as.character(input$county_select)
      
      saved_results <- app_data()$county_results[[state_key()]]
      
      result <- if (is.null(saved_results)) {
        NULL
      } else {
        saved_results[[fips]]
      }
      
      if (is.null(result)) {
        result <- list(
          dem = 0,
          rep = 0,
          total = 0,
          reported = 0
        )
      }
      
      county_form(list(
        fips = fips,
        dem = result$dem,
        rep = result$rep,
        total = result$total,
        reported = result$reported
      ))
      
    },
    ignoreInit = TRUE
  )
  
  # ----------------------------------------------------------
  # COUNTY INPUTS
  # ----------------------------------------------------------
  
  output$county_inputs <- renderUI({
    
    county <- county_form()
    
    req(county)
    
    county_name <- state_counties() |>
      filter(
        as.character(county_fips) == county$fips
      ) |>
      pull(county_name) |>
      first()
    
    tagList(
      
      tags$div(
        style = "font-weight:600;font-size:13px;margin-bottom:5px;",
        county_name
      ),
      
      numericInput(
        "county_dem",
        "Democratic votes",
        value = county$dem,
        min = 0,
        step = 1
      ),
      
      numericInput(
        "county_rep",
        "Republican votes",
        value = county$rep,
        min = 0,
        step = 1
      ),
      
      numericInput(
        "county_total",
        "Total votes counted",
        value = county$total,
        min = 0,
        step = 1
      ),
      
      numericInput(
        "county_reported",
        "County reporting (%)",
        value = county$reported,
        min = 0,
        max = 100,
        step = 1
      )
      
    )
    
  })
  
  # ----------------------------------------------------------
  # SAVED COUNTY RESULTS
  # ----------------------------------------------------------
  
  saved_county_results <- reactive({
    
    req(selected_state())
    
    results <- app_data()$county_results[[state_key()]]
    
    if (is.null(results) || length(results) == 0) {
      return(data.frame())
    }
    
    bind_rows(
      lapply(names(results), function(fips) {
        
        result <- results[[fips]]
        
        data.frame(
          county_fips = as.character(fips),
          dem = result$dem,
          rep = result$rep,
          total = result$total,
          reported = result$reported
        )
        
      })
    )
    
  })
  
  # ----------------------------------------------------------
  # SAVE COUNTY RESULTS
  # ----------------------------------------------------------
  
  observeEvent(input$save_county_results, {
    
    req(selected_state(), input$county_select)
    
    values <- list(
      dem = input$county_dem,
      rep = input$county_rep,
      total = input$county_total,
      reported = input$county_reported
    )
    
    valid <- all(vapply(
      values,
      function(x) {
        length(x) == 1 &&
          !is.null(x) &&
          is.finite(x)
      },
      logical(1)
    ))
    
    if (!valid) {
      showNotification(
        "Please enter valid numeric values.",
        type = "error"
      )
      return()
    }
    
    if (
      values$dem < 0 ||
      values$rep < 0 ||
      values$total < 0 ||
      values$reported < 0 ||
      values$reported > 100
    ) {
      showNotification(
        "Votes must be nonnegative and reporting must be between 0 and 100.",
        type = "error"
      )
      return()
    }
    
    if (values$dem + values$rep > values$total) {
      showNotification(
        "Democratic and Republican votes cannot exceed total votes.",
        type = "error"
      )
      return()
    }
    
    updated <- app_data()
    
    if (is.null(updated$county_results[[state_key()]])) {
      updated$county_results[[state_key()]] <- list()
    }
    
    updated$county_results[[state_key()]][[
      as.character(input$county_select)
    ]] <- values
    
    app_data(updated)
    save_app_data()
    
    county_form(c(
      list(fips = as.character(input$county_select)),
      values
    ))
    
    output$county_save_status <- renderText({
      "County results saved."
    })
    
    draw_counties()
    
    showNotification("County results saved.")
    
  })
  
  # ----------------------------------------------------------
  # STATEWIDE PROJECTION
  # ----------------------------------------------------------
  
  statewide_projection <- reactive({
    
    votes <- saved_county_results()
    
    if (nrow(votes) == 0) {
      return(NULL)
    }
    
    votes <- votes |>
      filter(
        is.finite(dem),
        is.finite(rep),
        is.finite(total),
        is.finite(reported),
        dem >= 0,
        rep >= 0,
        total > 0,
        dem + rep <= total,
        reported > 0,
        reported <= 100
      ) |>
      mutate(
        reporting_fraction = reported / 100,
        projected_dem = dem / reporting_fraction,
        projected_rep = rep / reporting_fraction,
        projected_total = total / reporting_fraction
      )
    
    if (nrow(votes) == 0) {
      return(NULL)
    }
    
    total_dem <- sum(votes$projected_dem)
    total_rep <- sum(votes$projected_rep)
    total_votes <- sum(votes$projected_total)
    
    list(
      dem = total_dem,
      rep = total_rep,
      total = total_votes,
      margin = 100 * (total_rep - total_dem) / total_votes,
      counties = nrow(votes)
    )
    
  })
  
  # ----------------------------------------------------------
  # RIGHT SIDEBAR RESULTS
  # ----------------------------------------------------------
  
  output$results_summary <- renderUI({
    
    result <- statewide_projection()
    
    if (is.null(result)) {
      
      return(
        tags$p(
          "Enter and save county results to calculate a statewide projection.",
          class = "small-note"
        )
      )
      
    }
    
    margin_class <- if (result$margin > 0) {
      "rep-text"
    } else if (result$margin < 0) {
      "dem-text"
    } else {
      ""
    }
    
    tagList(
      
      div(
        class = "result-card",
        
        div(
          class = "result-label",
          "Projected Republican margin"
        ),
        
        div(
          class = paste("result-value", margin_class),
          paste0(
            if (result$margin > 0) "+" else "",
            sprintf("%.2f", result$margin),
            " pp"
          )
        ),
        
        div(
          class = "result-detail",
          "Republican votes minus Democratic votes, as a percentage of projected total votes."
        )
      ),
      
      div(
        class = "result-card",
        
        div(
          class = "result-label",
          "Projected Democratic votes"
        ),
        
        div(
          class = "result-value dem-text",
          format(round(result$dem), big.mark = ",")
        )
      ),
      
      div(
        class = "result-card",
        
        div(
          class = "result-label",
          "Projected Republican votes"
        ),
        
        div(
          class = "result-value rep-text",
          format(round(result$rep), big.mark = ",")
        )
      ),
      
      div(
        class = "result-card",
        
        div(
          class = "result-label",
          "Projected total votes"
        ),
        
        div(
          class = "result-value",
          format(round(result$total), big.mark = ",")
        )
      ),
      
      div(
        class = "result-card",
        
        div(
          class = "result-label",
          "Counties included"
        ),
        
        div(
          class = "result-value",
          result$counties
        )
      )
      
    )
    
  })
  
  # ----------------------------------------------------------
  # COLOR BLENDING FUNCTION
  # ----------------------------------------------------------
  
  blend_color <- function(base_color, intensity) {
    
    if (
      is.na(intensity) ||
      intensity <= 0
    ) {
      return("#D3D3D3")
    }
    
    intensity <- max(0, min(1, intensity))
    
    rgb_values <- grDevices::colorRamp(
      c("#FFFFFF", base_color)
    )(intensity)
    
    grDevices::rgb(
      red = rgb_values[1],
      green = rgb_values[2],
      blue = rgb_values[3],
      maxColorValue = 255
    )
    
  }
  
  # ----------------------------------------------------------
  # BUILD COUNTY MAP DATA
  # ----------------------------------------------------------
  
  get_county_map_data <- function() {
    
    county_data <- state_counties()
    
    results <- app_data()$county_results[[state_key()]]
    
    if (is.null(results) || length(results) == 0) {
      
      result_data <- data.frame(
        county_fips = character(),
        dem = numeric(),
        rep = numeric(),
        total = numeric(),
        reported = numeric()
      )
      
    } else {
      
      result_data <- bind_rows(
        lapply(names(results), function(fips) {
          
          result <- results[[fips]]
          
          data.frame(
            county_fips = as.character(fips),
            dem = result$dem,
            rep = result$rep,
            total = result$total,
            reported = result$reported
          )
          
        })
      )
      
    }
    
    county_data <- county_data |>
      mutate(
        county_fips = as.character(county_fips)
      ) |>
      left_join(
        result_data,
        by = "county_fips"
      )
    
    # Determine current leader
    
    county_data$leader <- "None"
    
    has_results <- (
      !is.na(county_data$total) &
        county_data$total > 0
    )
    
    county_data$leader[
      has_results &
        county_data$rep > county_data$dem
    ] <- "Republican"
    
    county_data$leader[
      has_results &
        county_data$dem > county_data$rep
    ] <- "Democratic"
    
    county_data$leader[
      has_results &
        county_data$dem == county_data$rep
    ] <- "Tie"
    
    # Base party colors
    
    county_data$base_color <- "#D3D3D3"
    
    county_data$base_color[
      county_data$leader == "Republican"
    ] <- "#B2182B"
    
    county_data$base_color[
      county_data$leader == "Democratic"
    ] <- "#2166AC"
    
    county_data$base_color[
      county_data$leader == "Tie"
    ] <- "#777777"
    
    # Calculate reporting intensity
    
    county_data$intensity <- 0
    
    valid_reporting <- (
      has_results &
        !is.na(county_data$reported)
    )
    
    county_data$intensity[valid_reporting] <-
      pmax(
        0,
        pmin(
          100,
          county_data$reported[valid_reporting]
        )
      ) / 100
    
    # IMPORTANT: calculate plain character hex colors.
    # Do not use a palette expression inside Leaflet.
    
    county_data$fill_color <- vapply(
      seq_len(nrow(county_data)),
      function(i) {
        
        if (county_data$leader[i] == "None") {
          return("#D3D3D3")
        }
        
        blend_color(
          county_data$base_color[i],
          county_data$intensity[i]
        )
        
      },
      character(1)
    )
    
    county_data
    
  }
  
  # ----------------------------------------------------------
  # DRAW COUNTY MAP
  # ----------------------------------------------------------
  
  draw_counties <- function() {
    
    county_map <- get_county_map_data()
    
    leafletProxy("map") |>
      clearShapes() |>
      addPolygons(
        
        data = county_map,
        
        layerId = ~county_fips,
        
        label = ~paste0(
          county_name,
          " | ",
          leader,
          " | Reporting: ",
          ifelse(
            is.na(reported),
            "N/A",
            paste0(reported, "%")
          )
        ),
        
        popup = ~paste0(
          "<b>", county_name, "</b>",
          "<br>Leader: ", leader,
          "<br>Democratic votes: ",
          ifelse(is.na(dem), 0, dem),
          "<br>Republican votes: ",
          ifelse(is.na(rep), 0, rep),
          "<br>Total votes counted: ",
          ifelse(is.na(total), 0, total),
          "<br>Reporting: ",
          ifelse(
            is.na(reported),
            "Not entered",
            paste0(reported, "%")
          )
        ),
        
        fillColor = county_map$fill_color,
        fillOpacity = 1,
        
        color = "#FFFFFF",
        weight = 1,
        
        highlightOptions = highlightOptions(
          weight = 2,
          color = "#222222",
          fillOpacity = 1,
          bringToFront = TRUE
        )
        
      )
    
  }
  
  # ----------------------------------------------------------
  # DRAW NATIONAL MAP
  # ----------------------------------------------------------
  
  draw_states <- function() {
    
    leafletProxy("map") |>
      clearShapes() |>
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
        zoom = 4
      )
    
  }
  
  # ----------------------------------------------------------
  # INITIAL MAP
  # ----------------------------------------------------------
  
  output$map <- renderLeaflet({
    
    leaflet(
      options = leafletOptions(
        dragging = FALSE,
        zoomControl = FALSE,
        scrollWheelZoom = FALSE,
        doubleClickZoom = FALSE,
        touchZoom = FALSE,
        boxZoom = FALSE,
        keyboard = FALSE
      )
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
        weight = 1
        
      ) |>
      setView(
        lng = -96,
        lat = 38.5,
        zoom = 4
      )
    
  })
  
  # ----------------------------------------------------------
  # CHANGE ELECTION TYPE
  # ----------------------------------------------------------
  
  observeEvent(input$race_type, {
    
    selected_state(NULL)
    county_form(NULL)
    
    draw_states()
    
  }, ignoreInit = TRUE)
  
  # ----------------------------------------------------------
  # CLICK STATE
  # ----------------------------------------------------------
  
  observeEvent(input$map_shape_click, {
    
    click <- input$map_shape_click
    
    req(click$id)
    
    if (!(click$id %in% included_states())) {
      return()
    }
    
    if (!is.null(selected_state())) {
      return()
    }
    
    selected_state(click$id)
    
    state_fp <- states |>
      filter(state_abbv == click$id) |>
      pull(state_fips) |>
      first()
    
    state_counties_data <- counties |>
      filter(state_fips == state_fp)
    
    if (nrow(state_counties_data) == 0) {
      
      selected_state(NULL)
      
      showNotification(
        "No counties found for this state.",
        type = "warning"
      )
      
      return()
    }
    
    bbox <- st_bbox(state_counties_data)
    
    draw_counties()
    
    leafletProxy("map") |>
      fitBounds(
        lng1 = bbox[["xmin"]],
        lat1 = bbox[["ymin"]],
        lng2 = bbox[["xmax"]],
        lat2 = bbox[["ymax"]]
      )
    
  })
  
  # ----------------------------------------------------------
  # BACK TO NATIONAL MAP
  # ----------------------------------------------------------
  
  observeEvent(input$back, {
    
    selected_state(NULL)
    county_form(NULL)
    
    draw_states()
    
  })
  
}

# ============================================================
# RUN APP
# ============================================================

shinyApp(ui, server)
