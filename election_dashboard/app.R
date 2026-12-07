
library(shiny)
library(leaflet)
library(sf)
library(dplyr)
library(urbnmapr)
library(stringr)
library(htmltools)

source("../dslc_documentation/functions/wrangling_functions.R")
source("../dslc_documentation/functions/bayesian_functions.R")
source("election_dashboard_functions.R")

county_2026_predictors <- prepare_county_2026_predictors(
  filepath = "../data_list_file_cache.rds"
)

# Re-estimated coefficients for the logit-transformed county-swing model.
model_parameters <- list(
  alpha = -0.005298279,
  beta = 0.009040834,
  gamma = 0.001364005,
  sigma = 0.003839593
)

# ============================================================
# FEASIBLE POSTERIOR TRUNCATION
# ============================================================

truncate_election_posterior <- function(
    posterior_mean,
    posterior_variance,
    percent_remaining,
    current_total,
    current_dem,
    current_rep
) {
  
  if (
    !is.finite(posterior_mean) ||
    !is.finite(posterior_variance) ||
    posterior_variance < 0 ||
    !is.finite(percent_remaining) ||
    percent_remaining < 0 ||
    percent_remaining > 100 ||
    !is.finite(current_total) ||
    current_total <= 0 ||
    !is.finite(current_dem) ||
    !is.finite(current_rep) ||
    current_dem < 0 ||
    current_rep < 0 ||
    current_dem + current_rep > current_total
  ) {
    stop("Invalid inputs to truncate_election_posterior().")
  }
  
  current_margin <- 100 * (
    current_rep - current_dem
  ) / current_total
  
  # No votes remain: the final margin is known exactly.
  if (percent_remaining == 0) {
    return(list(
      mean = current_margin,
      variance = 0,
      lower_99 = current_margin,
      upper_99 = current_margin,
      republican_win_probability = as.numeric(current_margin > 0) +
        0.5 * as.numeric(current_margin == 0),
      lower_bound = current_margin,
      upper_bound = current_margin
    ))
  }
  
  # Estimate remaining votes.
  p_remaining <- percent_remaining / 100
  
  remaining_votes <- current_total *
    p_remaining / (1 - p_remaining)
  
  final_total <- current_total + remaining_votes
  
  # Calculate mathematically possible statewide margins.
  lower_bound <- 100 * (
    current_rep - current_dem - remaining_votes
  ) / final_total
  
  upper_bound <- 100 * (
    current_rep - current_dem + remaining_votes
  ) / final_total
  
  # Handle a zero-variance posterior.
  if (posterior_variance == 0) {
    
    constrained_mean <- min(
      max(posterior_mean, lower_bound),
      upper_bound
    )
    
    return(list(
      mean = constrained_mean,
      variance = 0,
      lower_99 = constrained_mean,
      upper_99 = constrained_mean,
      republican_win_probability = as.numeric(constrained_mean > 0) +
        0.5 * as.numeric(constrained_mean == 0),
      lower_bound = lower_bound,
      upper_bound = upper_bound
    ))
  }
  
  posterior_sd <- sqrt(posterior_variance)
  
  a <- (lower_bound - posterior_mean) / posterior_sd
  b <- (upper_bound - posterior_mean) / posterior_sd
  
  Z <- pnorm(b) - pnorm(a)
  
  if (!is.finite(Z) || Z < 1e-12) {
    stop("Posterior has negligible probability within feasible bounds.")
  }
  
  phi_a <- dnorm(a)
  phi_b <- dnorm(b)
  
  # Truncated posterior mean.
  truncated_mean <- posterior_mean +
    posterior_sd * (phi_a - phi_b) / Z
  
  # Truncated posterior variance.
  truncated_variance <- posterior_variance * (
    1 +
      (a * phi_a - b * phi_b) / Z -
      ((phi_a - phi_b) / Z)^2
  )
  
  truncated_variance <- max(0, truncated_variance)
  
  # 99% credible interval of the truncated distribution.
  lower_99 <- posterior_mean +
    posterior_sd * qnorm(
      pnorm(a) + 0.005 * Z
    )
  
  upper_99 <- posterior_mean +
    posterior_sd * qnorm(
      pnorm(a) + 0.995 * Z
    )
  
  # Probability that the final Republican-minus-Democratic margin is positive.
  republican_win_probability <- if (upper_bound <= 0) {
    0
  } else if (lower_bound >= 0) {
    1
  } else {
    (pnorm(b) - pnorm((0 - posterior_mean) / posterior_sd)) / Z
  }
  
  list(
    mean = truncated_mean,
    variance = truncated_variance,
    lower_99 = lower_99,
    upper_99 = upper_99,
    republican_win_probability = min(1, max(0, republican_win_probability)),
    lower_bound = lower_bound,
    upper_bound = upper_bound
  )
}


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
  "AL", "AK", "AR", "AZ", "CA", "CO", "CT", 
  "FL", "GA", "HI", "ID", "IL", "IA", "KS", 
  "ME", "MA", "MI", "MN", "NE", "NV", "NH", 
  "NM", "NY", "OH", "OK", "OR", "PA", "RI", 
  "SC", "SD", "TN", "TX", "VT", "WI", "WY"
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
    state_reporting = list(),
    state_results = list()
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

if (is.null(saved_data$state_results)) {
  saved_data$state_results <- list()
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

      /* County hover tooltip */
      .county-tooltip {
        max-width: 350px !important;
        width: max-content !important;
        white-space: normal !important;
        overflow-wrap: break-word;
        background: white;
        border: 1px solid #999;
        border-radius: 4px;
        padding: 7px;
        box-shadow: 0 1px 4px rgba(0,0,0,0.2);
      }

      .vote-totals {
        display: grid;
        grid-template-columns: 1fr 1fr 1fr;
        gap: 5px;
        background: white;
        border: 1px solid #ddd;
        border-radius: 5px;
        padding: 9px 5px;
        margin-bottom: 8px;
      }

      .vote-total-item {
        min-width: 0;
        text-align: center;
      }

      .vote-total-item .result-label {
        font-size: 10px;
      }

      .vote-total-item .result-value {
        font-size: 14px;
        overflow-wrap: anywhere;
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
          "Prior mean final statewide margin (percentage points)",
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
      ),
      
      actionButton(
        "save_current_election_results",
        "Save current election results",
        width = "100%"
      ),
      
      textOutput("snapshot_save_status")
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
        "Manual State Results"
      ),
      
      numericInput(
        "state_dem",
        "Democratic votes",
        value = 0,
        min = 0,
        step = 1
      ),
      
      numericInput(
        "state_rep",
        "Republican votes",
        value = 0,
        min = 0,
        step = 1
      ),
      
      numericInput(
        "state_total",
        "Total votes",
        value = 0,
        min = 0,
        step = 1
      ),
      
      numericInput(
        "state_reported",
        "Expected votes counted (%)",
        value = 0,
        min = 0,
        max = 100,
        step = 1
      ),
      
      actionButton(
        "save_state_results",
        "Save state results",
        width = "100%"
      ),
      
      hr(),
      
      div(
        class = "section-heading",
        "Current Results"
      ),
      
      uiOutput("results_summary"),
      
      hr(),
      
      div(
        class = "section-heading",
        "Election Forecast"
      ),
      
      uiOutput("forecast_summary")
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
  # SAVE A TIMESTAMPED CSV SNAPSHOT OF ALL CURRENT RESULTS
  # ----------------------------------------------------------
  
  observeEvent(input$save_current_election_results, {
    
    current_data <- app_data()
    county_results <- current_data$county_results
    
    manual_state_results <- current_data$state_results
    has_county_results <- !is.null(county_results) && length(county_results) > 0
    has_state_results <- !is.null(manual_state_results) && length(manual_state_results) > 0
    
    if (!has_county_results && !has_state_results) {
      showNotification(
        "There are no saved election results to export yet.",
        type = "warning"
      )
      output$snapshot_save_status <- renderText({
        "No saved county results to export."
      })
      return()
    }
    
    snapshot_time <- Sys.time()
    captured_at <- format(
      snapshot_time,
      format = "%Y-%m-%d %H:%M:%S %Z"
    )
    
    snapshot_rows <- list()
    
    for (key in names(county_results)) {
      county_state_results <- county_results[[key]]
      
      if (is.null(county_state_results) || length(county_state_results) == 0) {
        next
      }
      
      race_type <- sub("_.*$", "", key)
      state_code <- sub("^[^_]+_", "", key)
      state_reported <- current_data$state_reporting[[key]]
      prior <- current_data$priors[[key]]
      
      for (fips in names(county_state_results)) {
        result <- county_state_results[[fips]]
        
        snapshot_rows[[length(snapshot_rows) + 1L]] <- data.frame(
          captured_at = captured_at,
          record_type = if (identical(as.character(fips), "NA")) "state_manual" else "county",
          race_type = race_type,
          state_code = state_code,
          county_fips = if (identical(as.character(fips), "NA")) "NA" else str_pad(as.character(fips), 5, "left", "0"),
          dem = result$dem,
          rep = result$rep,
          total = result$total,
          reported = if (identical(as.character(fips), "NA")) NA_real_ else result$reported,
          state_reported = if (identical(as.character(fips), "NA")) result$reported else if (is.null(state_reported)) NA_real_ else state_reported,
          prior_mean = if (is.null(prior$mean)) NA_real_ else prior$mean,
          prior_variance = if (is.null(prior$variance)) NA_real_ else prior$variance,
          stringsAsFactors = FALSE
        )
      }
    }
    
    # Older data files may contain statewide results only in state_results.
    # Export those here only when the canonical FIPS="NA" row is absent.
    if (has_state_results) {
      for (key in names(manual_state_results)) {
        state_records <- county_results[[key]]
        if (!is.null(state_records) && !is.null(state_records[["NA"]])) next
        result <- manual_state_results[[key]]
        race_type <- sub("_.*$", "", key)
        state_code <- sub("^[^_]+_", "", key)
        prior <- current_data$priors[[key]]
        snapshot_rows[[length(snapshot_rows) + 1L]] <- data.frame(
          captured_at = captured_at,
          record_type = "state_manual",
          race_type = race_type,
          state_code = state_code,
          county_fips = "NA",
          dem = result$dem,
          rep = result$rep,
          total = result$total,
          reported = NA_real_,
          state_reported = result$reported,
          prior_mean = if (is.null(prior$mean)) NA_real_ else prior$mean,
          prior_variance = if (is.null(prior$variance)) NA_real_ else prior$variance,
          stringsAsFactors = FALSE
        )
      }
    }
    
    if (length(snapshot_rows) == 0) {
      showNotification(
        "There are no saved election results to export yet.",
        type = "warning"
      )
      output$snapshot_save_status <- renderText({
        "No saved county results to export."
      })
      return()
    }
    
    snapshot <- dplyr::bind_rows(snapshot_rows)
    
    tryCatch({
      # The app runs from ROOT/election_dashboard, so history is local to app.R.
      history_dir <- file.path(getwd(), "history")
      if (!dir.exists(history_dir)) {
        dir.create(history_dir, recursive = TRUE, showWarnings = FALSE)
      }
      
      if (!dir.exists(history_dir)) {
        stop("Could not create the history directory.")
      }
      
      # Hyphens make the timestamp sortable and easy to parse in the filename.
      timestamp <- format(snapshot_time, "%Y-%m-%d_%H-%M-%S")
      filename <- file.path(
        history_dir,
        paste0("election_snapshot_", timestamp, ".csv")
      )
      
      # Avoid overwriting a snapshot if the button is clicked twice in one second.
      suffix <- 1L
      while (file.exists(filename)) {
        filename <- file.path(
          history_dir,
          paste0("election_snapshot_", timestamp, "_", suffix, ".csv")
        )
        suffix <- suffix + 1L
      }
      
      write.csv(snapshot, filename, row.names = FALSE, na = "")
      output$snapshot_save_status <- renderText({
        paste0(
          "Snapshot saved: history/",
          basename(filename),
          " (",
          nrow(snapshot),
          " records)"
        )
      })
      showNotification(
        paste("Current election results saved to", basename(filename)),
        type = "message"
      )
    }, error = function(e) {
      output$snapshot_save_status <- renderText({
        paste("Could not save snapshot:", conditionMessage(e))
      })
      showNotification(
        paste("Could not save election snapshot:", conditionMessage(e)),
        type = "error"
      )
    })
    
  })
  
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
  # LOAD MANUAL STATE RESULTS
  # ----------------------------------------------------------
  
  observeEvent(
    list(selected_state(), input$race_type),
    {
      req(selected_state())
      
      state_records <- app_data()$county_results[[state_key()]]
      result <- if (!is.null(state_records)) state_records[["NA"]] else NULL
      if (is.null(result)) {
        result <- app_data()$state_results[[state_key()]]
      }
      
      updateNumericInput(session, "state_dem",
                         value = if (is.null(result)) 0 else result$dem)
      updateNumericInput(session, "state_rep",
                         value = if (is.null(result)) 0 else result$rep)
      updateNumericInput(session, "state_total",
                         value = if (is.null(result)) 0 else result$total)
      updateNumericInput(session, "state_reported",
                         value = if (is.null(result)) 0 else result$reported)
    },
    ignoreInit = TRUE
  )
  
  
  # ----------------------------------------------------------
  # SAVE MANUAL STATE RESULTS
  # ----------------------------------------------------------
  
  observeEvent(input$save_state_results, {
    req(selected_state())
    
    values <- list(
      dem = input$state_dem,
      rep = input$state_rep,
      total = input$state_total,
      reported = input$state_reported
    )
    
    valid <- all(vapply(values, function(x) {
      length(x) == 1 && !is.null(x) && is.finite(x)
    }, logical(1)))
    
    if (!valid || values$dem < 0 || values$rep < 0 ||
        values$total <= 0 || values$reported < 0 ||
        values$reported > 100 || values$dem + values$rep > values$total) {
      showNotification(
        "Enter nonnegative vote totals, ensure Democratic plus Republican votes do not exceed total votes, and enter reporting from 0 to 100%.",
        type = "error"
      )
      return()
    }
    
    updated <- app_data()
    # Store statewide results alongside county records, using FIPS "NA"
    # to distinguish the state-level record from individual counties.
    if (is.null(updated$county_results[[state_key()]])) {
      updated$county_results[[state_key()]] <- list()
    }
    updated$county_results[[state_key()]][["NA"]] <- values
    
    # Keep the legacy state_results entry for compatibility with older
    # app data files, and retain the reporting estimate used by the forecast.
    updated$state_results[[state_key()]] <- values
    updated$state_reporting[[state_key()]] <- values$reported
    
    app_data(updated)
    save_app_data()
    showNotification("Manual state results saved.")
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
      
      fips <- str_pad(
        as.character(input$county_select),
        5,
        "left",
        "0"
      )
      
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
      
      draw_counties()
      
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
      mutate(
        county_fips = str_pad(
          as.character(county_fips), 5, "left", "0"
        )
      ) |>
      filter(
        county_fips == county$fips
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
    if (!is.null(results)) {
      results <- results[names(results) != "NA"]
    }
    
    if (is.null(results) || length(results) == 0) {
      return(
        data.frame(
          county_fips = character(),
          dem = numeric(),
          rep = numeric(),
          total = numeric(),
          reported = numeric()
        )
      )
    }
    
    bind_rows(
      lapply(names(results), function(fips) {
        
        result <- results[[fips]]
        
        data.frame(
          county_fips = str_pad(
            as.character(fips), 5, "left", "0"
          ),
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
    
    fips <- str_pad(
      as.character(input$county_select),
      5,
      "left",
      "0"
    )
    
    updated$county_results[[state_key()]][[fips]] <- values
    
    app_data(updated)
    save_app_data()
    
    county_form(c(
      list(fips = fips),
      values
    ))
    
    output$county_save_status <- renderText({
      "County results saved."
    })
    
    draw_counties()
    
    showNotification("County results saved.")
    
  })
  
  
  # ----------------------------------------------------------
  # CURRENT STATEWIDE RESULTS
  # ----------------------------------------------------------
  
  current_results <- reactive({
    
    # The statewide current result is entered directly by the user.
    # County results are kept separately for the map and model inputs,
    # but are never summed to create the statewide current result.
    state_records <- app_data()$county_results[[state_key()]]
    manual_state <- if (!is.null(state_records)) state_records[["NA"]] else NULL
    if (is.null(manual_state)) {
      manual_state <- app_data()$state_results[[state_key()]]
    }
    
    if (is.null(manual_state)) {
      return(NULL)
    }
    
    list(
      dem = manual_state$dem,
      rep = manual_state$rep,
      total = manual_state$total,
      margin = 100 * (manual_state$rep - manual_state$dem) / manual_state$total,
      reported = manual_state$reported,
      counties = NA_integer_,
      source = "manual"
    )
    
  })
  
  
  # ----------------------------------------------------------
  # STATE FORECAST
  # ----------------------------------------------------------
  
  state_forecast <- reactive({
    
    req(selected_state())
    
    # The dashboard prior is entered on the final statewide-margin
    # scale. The Bayesian model, however, places its prior on statewide
    # swing, so the prior mean is shifted by the previous statewide
    # presidential margin before updating the posterior.
    prior <- app_data()$priors[[state_key()]]
    
    if (is.null(prior)) {
      prior <- list(
        mean = 0,
        variance = 25
      )
    }
    
    prior_sd <- sqrt(prior$variance)
    
    prior_forecast <- list(
      mean = prior$mean,
      variance = prior$variance,
      lower_99 = prior$mean + prior_sd * qnorm(0.005),
      upper_99 = prior$mean + prior_sd * qnorm(0.995),
      republican_win_probability = if (prior_sd == 0) {
        as.numeric(prior$mean > 0) +
          0.5 * as.numeric(prior$mean == 0)
      } else {
        pnorm(prior$mean / prior_sd)
      },
      n_reporting = 0,
      is_prior_only = TRUE
    )
    
    votes <- saved_county_results()
    
    if (is.null(votes) || nrow(votes) == 0) {
      return(prior_forecast)
    }
    
    votes <- votes |>
      mutate(
        county_fips = str_pad(
          as.character(county_fips), 5, "left", "0"
        )
      ) |>
      filter(
        is.finite(dem),
        is.finite(rep),
        is.finite(total),
        dem >= 0,
        rep >= 0,
        total > 0,
        dem + rep <= total
      ) |>
      mutate(
        county_margin = 100 * (rep - dem) / total
      )
    
    if (nrow(votes) == 0) return(prior_forecast)
    
    predictors <- county_2026_predictors |>
      transmute(
        county_fips = str_pad(
          as.character(fips), 5, "left", "0"
        ),
        previous_presidential_margin,
        previous_statewide_presidential_margin,
        previous_cycle_relative_state_shift,
        previous_presidential_county_weight
      )
    
    forecast_data <- votes |>
      left_join(predictors, by = "county_fips") |>
      filter(
        is.finite(county_margin),
        is.finite(previous_presidential_margin),
        is.finite(previous_statewide_presidential_margin),
        is.finite(previous_cycle_relative_state_shift),
        is.finite(previous_presidential_county_weight),
        is.finite(reported),
        reported >= 90,
        reported <= 100,
        previous_presidential_county_weight > 0
      )
    
    if (nrow(forecast_data) == 0) return(prior_forecast)
    
    previous_statewide_margin <- unique(
      forecast_data$previous_statewide_presidential_margin
    )
    
    if (length(previous_statewide_margin) != 1) {
      return(prior_forecast)
    }
    
    # update_state_posterior() computes county swing internally as
    # county_margin - previous_presidential_margin, then applies
    # qlogis((county_swing + 200) / 400). The predictors remain in
    # percentage points and the function returns a statewide margin.
    forecast <- update_state_posterior_t(
      county_margin = forecast_data$county_margin,
      previous_presidential_margin =
        forecast_data$previous_presidential_margin,
      previous_statewide_presidential_margin =
        previous_statewide_margin,
      previous_cycle_relative_state_shift =
        forecast_data$previous_cycle_relative_state_shift,
      county_weight =
        forecast_data$previous_presidential_county_weight,
      weighted = TRUE,
      parameters = model_parameters,
      priors = list(
        mu_p = prior$mean - previous_statewide_margin,
        tau_p = prior_sd
      )
    )
    
    # Apply feasibility constraints only when current vote totals
    # and a statewide reporting estimate are both available.
    current <- current_results()
    
    if (is.null(current)) return(prior_forecast)
    
    state_reported <- app_data()$state_reporting[[state_key()]]
    state_records <- app_data()$county_results[[state_key()]]
    manual_state <- if (!is.null(state_records)) state_records[["NA"]] else NULL
    if (is.null(manual_state)) {
      manual_state <- app_data()$state_results[[state_key()]]
    }
    if (!is.null(manual_state)) {
      state_reported <- manual_state$reported
    }
    
    if (
      is.null(state_reported) ||
      !is.finite(state_reported) ||
      state_reported < 0 ||
      state_reported > 100
    ) {
      return(prior_forecast)
    }
    
    constrained_forecast <- truncate_election_posterior(
      posterior_mean = forecast$mean,
      posterior_variance = forecast$variance,
      percent_remaining = 100 - state_reported,
      current_total = current$total,
      current_dem = current$dem,
      current_rep = current$rep
    )
    
    constrained_forecast$n_reporting <- forecast$n_reporting
    constrained_forecast$is_prior_only <- FALSE
    
    constrained_forecast
    
  })
  
  
  # ----------------------------------------------------------
  # RIGHT SIDEBAR: CURRENT RESULTS
  # ----------------------------------------------------------
  
  output$results_summary <- renderUI({
    
    result <- current_results()
    
    if (is.null(result)) {
      return(
        tags$p(
          "Enter Democratic votes, Republican votes, total votes, and expected reporting percentage above, then select Save state results.",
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
          "Current Statewide Electoral Margin (Manual)"
        ),
        
        div(
          class = paste("result-value", margin_class),
          paste0(
            if (result$margin > 0) "+" else "",
            sprintf("%.2f", result$margin),
            " pp"
          )
        )
      ),
      
      div(
        class = "vote-totals",
        
        div(
          class = "vote-total-item",
          
          div(class = "result-label", "Democratic"),
          
          div(
            class = "result-value dem-text",
            format(round(result$dem), big.mark = ",")
          )
        ),
        
        div(
          class = "vote-total-item",
          
          div(class = "result-label", "Republican"),
          
          div(
            class = "result-value rep-text",
            format(round(result$rep), big.mark = ",")
          )
        ),
        
        div(
          class = "vote-total-item",
          
          div(class = "result-label", "Total"),
          
          div(
            class = "result-value",
            format(round(result$total), big.mark = ",")
          )
        )
      )
    )
    
  })
  
  
  # ----------------------------------------------------------
  # ELECTION FORECAST
  # ----------------------------------------------------------
  
  output$forecast_summary <- renderUI({
    
    forecast <- state_forecast()
    
    if (is.null(forecast)) {
      return(
        tags$p(
          "Save manual statewide results, including the expected reporting percentage, to apply the current-results feasibility constraint. County results can still inform the model, but do not determine the displayed statewide current result.",
          class = "small-note"
        )
      )
    }
    
    margin_class <- if (forecast$mean > 0) {
      "rep-text"
    } else if (forecast$mean < 0) {
      "dem-text"
    } else {
      ""
    }
    
    tagList(
      
      div(
        class = "result-card",
        
        div(
          class = "result-label",
          if (isTRUE(forecast$is_prior_only)) {
            "Prior Expected Republican Margin"
          } else {
            "Forecast Republican Margin"
          }
        ),
        
        div(
          class = paste("result-value", margin_class),
          
          paste0(
            if (forecast$mean > 0) "+" else "",
            sprintf("%.2f", forecast$mean),
            " pp"
          )
        ),
        
        div(
          class = "result-detail",
          if (isTRUE(forecast$is_prior_only)) {
            "Based on the saved state prior only; no county results or statewide reporting estimate are being used."
          } else {
            "Bayesian posterior constrained by the mathematically possible statewide margins."
          }
        )
      ),
      
      div(
        class = "result-card",
        
        div(
          class = "result-label",
          "99% Credible Interval"
        ),
        
        div(
          class = "result-value",
          
          paste0(
            sprintf("%.2f", forecast$lower_99),
            " to ",
            sprintf("%.2f", forecast$upper_99),
            " pp"
          )
        )
      ),
      
      div(
        class = "result-card",
        
        div(
          class = "result-label",
          if (forecast$republican_win_probability > 0.5) {
            "Republican Chance of Winning"
          } else if (forecast$republican_win_probability < 0.5) {
            "Democratic Chance of Winning"
          } else {
            "Chance of Either Party Winning"
          }
        ),
        
        div(
          class = paste(
            "result-value",
            if (forecast$republican_win_probability > 0.5) {
              "rep-text"
            } else if (forecast$republican_win_probability < 0.5) {
              "dem-text"
            } else {
              ""
            }
          ),
          sprintf(
            "%.1f%%",
            100 * max(
              forecast$republican_win_probability,
              1 - forecast$republican_win_probability
            )
          )
        ),
        
        div(
          class = "result-detail",
          if (isTRUE(forecast$is_prior_only)) {
            "Calculated from the saved prior distribution before incorporating election results."
          } else {
            "Calculated from the constrained posterior probability that the final statewide margin favors each party."
          }
        )
      ),
      
      div(
        class = "result-detail",
        if (isTRUE(forecast$is_prior_only)) {
          "Prior-only estimate — awaiting sufficient county results and statewide reporting information."
        } else {
          paste("Reporting counties used:", forecast$n_reporting)
        }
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
  # COUNTY DESCRIPTION
  # ----------------------------------------------------------
  
  describe_county <- function(county) {
    
    # County type
    county_type <- if (
      is.na(county$county_type) ||
      county$county_type == ""
    ) {
      "unclassified"
    } else {
      as.character(county$county_type)
    }
    
    # Race classification
    if (isTRUE(county$majority_white)) {
      race <- "majority White"
    } else if (isTRUE(county$majority_black)) {
      race <- "majority Black"
    } else if (isTRUE(county$majority_hispanic)) {
      race <- "majority Hispanic"
    } else if (isTRUE(county$majority_american_indian)) {
      race <- "majority American Indian"
    } else if (isTRUE(county$plurality_white)) {
      race <- "plurality White"
    } else {
      race <- "no racial majority or White plurality"
    }
    
    # College education classification
    college_edu <- if (isTRUE(county$majority_college)) {
      "a majority college-educated population"
    } else {
      "no majority college-educated population"
    }
    
    # Previous presidential winner
    previous_margin <- county$previous_presidential_margin
    
    if (is.na(previous_margin)) {
      previous_result <- "with no available 2024 presidential result"
    } else if (previous_margin > 0) {
      previous_result <- paste0(
        "that voted for Donald Trump by ",
        sprintf("%.2f", previous_margin),
        " percentage points in 2024"
      )
    } else if (previous_margin < 0) {
      previous_result <- paste0(
        "that voted for Kamala Harris by ",
        sprintf("%.2f", abs(previous_margin)),
        " percentage points in 2024"
      )
    } else {
      previous_result <- "that was tied in the 2024 presidential election"
    }
    
    paste0(
      "A ", county_type, " county with ",
      race, " residents and ",
      college_edu, ", ",
      previous_result, "."
    )
    
  }
  
  
  # ----------------------------------------------------------
  # BUILD COUNTY MAP DATA
  # ----------------------------------------------------------
  
  get_county_map_data <- function() {
    
    county_data <- state_counties()
    
    results <- app_data()$county_results[[state_key()]]
    if (!is.null(results)) {
      results <- results[names(results) != "NA"]
    }
    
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
            county_fips = str_pad(
              as.character(fips), 5, "left", "0"
            ),
            dem = result$dem,
            rep = result$rep,
            total = result$total,
            reported = result$reported
          )
          
        })
      )
      
    }
    
    # Normalize county FIPS before joining.
    county_data <- county_data |>
      mutate(
        county_fips = str_pad(
          as.character(county_fips), 5, "left", "0"
        )
      ) |>
      left_join(
        result_data,
        by = "county_fips"
      )
    
    
    # Attach historical county characteristics.
    demographic_data <- county_2026_predictors |>
      mutate(
        county_fips = str_pad(
          as.character(fips),
          width = 5,
          side = "left",
          pad = "0"
        )
      ) |>
      select(
        county_fips,
        county_type,
        majority_65_plus,
        majority_white,
        majority_black,
        majority_hispanic,
        majority_american_indian,
        plurality_white,
        majority_college,
        previous_presidential_margin
      )
    
    county_data <- county_data |>
      left_join(
        demographic_data,
        by = "county_fips"
      )
    
    # Generate demographic descriptions.
    county_data$county_description <- vapply(
      seq_len(nrow(county_data)),
      function(i) {
        describe_county(
          as.list(sf::st_drop_geometry(county_data[i, ]))
        )
      },
      character(1)
    )
    
    
    # Determine current leader.
    county_data$leader <- "None"
    
    has_results <- (
      !is.na(county_data$total) &
        county_data$total > 0 &
        is.finite(county_data$total) &
        is.finite(county_data$dem) &
        is.finite(county_data$rep) &
        county_data$dem >= 0 &
        county_data$rep >= 0 &
        county_data$dem + county_data$rep <= county_data$total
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
    
    
    # Calculate current county margin.
    county_data$current_margin <- NA_real_
    
    county_data$current_margin[has_results] <-
      100 * (
        county_data$rep[has_results] -
          county_data$dem[has_results]
      ) / county_data$total[has_results]
    
    
    # Base party colors.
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
    
    
    # Calculate reporting intensity.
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
    
    # Normalize selected county FIPS.
    selected_fips <- if (is.null(input$county_select)) {
      NA_character_
    } else {
      str_pad(
        as.character(input$county_select),
        5,
        "left",
        "0"
      )
    }
    
    county_map <- county_map |>
      mutate(
        selected = county_fips == selected_fips
      )
    
    
    # ----------------------------------------------------------
    # BUILD COLORED HOVER LABELS
    # ----------------------------------------------------------
    
    hover_labels <- lapply(
      seq_len(nrow(county_map)),
      function(i) {
        
        county_name <- htmlEscape(
          as.character(county_map$county_name[i])
        )
        
        county_description <- htmlEscape(
          as.character(county_map$county_description[i])
        )
        
        leader <- county_map$leader[i]
        
        reported <- county_map$reported[i]
        
        margin <- county_map$current_margin[i]
        
        if (is.na(margin)) {
          
          margin_html <- paste0(
            "<span style='color:#777777;font-weight:bold;'>",
            "No current results",
            "</span>"
          )
          
        } else {
          
          margin_color <- if (margin > 0) {
            "#B2182B"
          } else if (margin < 0) {
            "#2166AC"
          } else {
            "#777777"
          }
          
          margin_text <- paste0(
            if (margin > 0) "+" else "",
            sprintf("%.2f", margin),
            " pp"
          )
          
          margin_html <- paste0(
            "<span style='color:", margin_color,
            ";font-weight:bold;'>",
            margin_text,
            "</span>"
          )
          
        }
        
        reporting_text <- if (
          is.na(reported)
        ) {
          "N/A"
        } else {
          paste0(reported, "%")
        }
        
        htmltools::HTML(
          paste0(
            "<strong>", county_name, "</strong>",
            "<br>",
            county_description,
            "<br><br>",
            "<strong>Current Margin:</strong> ",
            margin_html,
            "<br>",
            "<strong>Current Leader:</strong> ",
            htmlEscape(leader),
            "<br>",
            "<strong>Reporting:</strong> ",
            reporting_text
          )
        )
        
      }
    )
    
    
    leafletProxy("map") |>
      clearShapes() |>
      addPolygons(
        
        data = county_map,
        
        layerId = ~county_fips,
        
        # One consolidated tooltip per county.
        label = hover_labels,
        
        labelOptions = labelOptions(
          direction = "auto",
          textsize = "12px",
          opacity = 0.95,
          sticky = TRUE,
          className = "county-tooltip"
        ),
        
        popup = ~paste0(
          "<b>", htmlEscape(county_name), "</b>",
          "<br>Leader: ", htmlEscape(leader),
          "<br>Current margin: ",
          ifelse(
            is.na(current_margin),
            "No current results",
            paste0(
              ifelse(current_margin > 0, "+", ""),
              sprintf("%.2f", current_margin),
              " pp"
            )
          ),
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
        
        color = ifelse(
          county_map$selected,
          "#FFD700",
          "#FFFFFF"
        ),
        
        weight = ifelse(
          county_map$selected,
          3,
          1
        ),
        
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
        weight = 1
        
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
