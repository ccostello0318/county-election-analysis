library(shiny)
library(dplyr)
library(ggplot2)

data_list <- readRDS("../data_list_file_cache.rds")

county_data <- combine_results(
  data_list,
  use_percent_for_elections = TRUE,
  transform = "none",
  categories = TRUE,
  years = c(2020:2024)
)|> filter(
  !(state_name %in% c("Alaska", "Connecticut", "District of Columbia", "Hawaii"))
)

# Identify the available demographic attributes.
demographic_attributes <- c(
  "majority_65_plus",
  "majority_white",
  "majority_black",
  "majority_hispanic",
  "majority_american_indian",
  "plurality_white",
  "majority_college"
)

demographic_labels <- c(
  "Majority age 65+" = "majority_65_plus",
  "Majority White" = "majority_white",
  "Majority Black" = "majority_black",
  "Majority Hispanic" = "majority_hispanic",
  "Majority American Indian" = "majority_american_indian",
  "Plurality White" = "plurality_white",
  "Majority college educated" = "majority_college"
)

ui <- fluidPage(
  titlePanel("County Election Margin Explorer"),
  
  sidebarLayout(
    sidebarPanel(
      h4("County attributes"),
      
      checkboxGroupInput(
        "demographics",
        "Demographics",
        choices = demographic_labels,
        selected = character(0)
      ),
      
      checkboxGroupInput(
        "county_type",
        "County type",
        choices = c(
          "Rural" = "rural",
          "Suburban" = "suburban",
          "Urban" = "urban"
        ),
        selected = character(0)
      ),
      
      hr(),
      
      h4("Election selection"),
      
      checkboxGroupInput(
        "years",
        "Election year",
        choices = c("2020", "2022", "2024"),
        selected = c("2020", "2022", "2024")
      ),
      
      checkboxGroupInput(
        "offices",
        "Office",
        choices = c(
          "President" = "US PRESIDENT",
          "Governor" = "GOVERNOR",
          "Senate" = "US SENATE"
        ),
        selected = c("US PRESIDENT", "GOVERNOR", "US SENATE")
      ),
      
      hr(),
      
      sliderInput(
        "bins",
        "Number of histogram bins",
        min = 10,
        max = 60,
        value = 30
      ),
      
      actionButton("reset", "Reset filters")
    ),
    
    mainPanel(
      h3("Distribution of county margins"),
      
      plotOutput("margin_plot", height = "500px"),
      
      hr(),
      
      h4("Summary statistics"),
      tableOutput("summary_table")
    )
  )
)

server <- function(input, output, session) {
  
  # Reset the selections to their initial values.
  observeEvent(input$reset, {
    updateCheckboxGroupInput(
      session, "demographics",
      selected = character(0)
    )
    
    updateCheckboxGroupInput(
      session, "county_type",
      selected = character(0)
    )
    
    updateCheckboxGroupInput(
      session, "years",
      selected = c("2020", "2022", "2024")
    )
    
    updateCheckboxGroupInput(
      session, "offices",
      selected = c("PRESIDENT", "GOVERNOR", "US SENATE")
    )
    
    updateSliderInput(session, "bins", value = 30)
  })
  
  # Apply election filters and identify matching counties.
  filtered_data <- reactive({
    
    req(length(input$years) > 0, length(input$offices) > 0)
    
    data <- county_data |>
      filter(
        as.character(year) %in% input$years,
        toupper(office) %in% input$offices,
        !is.na(margin)
      )
    
    # Each selected demographic must be TRUE.
    for (attribute in input$demographics) {
      if (!attribute %in% names(data)) {
        stop(paste("Column not found:", attribute))
      }
      
      data <- data[
        !is.na(data[[attribute]]) & data[[attribute]],
        ,
        drop = FALSE
      ]
    }
    
    # If any county types are selected, retain those types.
    if (length(input$county_type) > 0) {
      data <- data |>
        filter(tolower(county_type) %in% input$county_type)
    }
    
    data
  })
  
  # Use FIPS to mark counties consistently across elections.
  # A county is highlighted if it satisfies the selected
  # attributes in at least one selected election row.
  plot_data <- reactive({
    
    selected_data <- filtered_data()
    
    all_data <- county_data |>
      filter(
        as.character(year) %in% input$years,
        toupper(office) %in% input$offices,
        !is.na(margin)
      )
    
    matching_fips <- unique(selected_data$fips)
    
    all_data |>
      mutate(
        matches = fips %in% matching_fips
      )
  })
  
  output$margin_plot <- renderPlot({
    
    data <- plot_data()
    
    validate(
      need(nrow(data) > 0, "No election observations match these selections.")
    )
    
    ggplot(data, aes(x = margin)) +
      geom_histogram(
        aes(fill = matches),
        bins = input$bins,
        color = "white",
        linewidth = 0.25
      ) +
      scale_fill_manual(
        values = c(
          "FALSE" = "grey75",
          "TRUE" = "#D94A4A"
        ),
        breaks = c(FALSE, TRUE),
        labels = c("All other counties", "Matching counties"),
        name = NULL
      ) +
      geom_vline(
        xintercept = 0,
        linetype = "dashed",
        color = "black",
        linewidth = 0.7
      ) +
      labs(
        x = "Republican − Democratic margin (percentage points)",
        y = "Number of county-election observations",
        title = "County election margin distribution",
        subtitle = paste(
          length(unique(data$fips)), "counties;",
          nrow(data), "county-election observations"
        )
      ) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "top",
        plot.title = element_text(face = "bold")
      )
  })
  
  output$summary_table <- renderTable({
    
    data <- plot_data()
    
    data |>
      group_by(matches) |>
      summarise(
        Observations = n(),
        Counties = n_distinct(fips),
        Mean_margin = mean(margin, na.rm = TRUE),
        Median_margin = median(margin, na.rm = TRUE),
        SD_margin = sd(margin, na.rm = TRUE),
        .groups = "drop"
      ) |>
      mutate(
        Group = ifelse(matches, "Matching counties", "Other counties")
      ) |>
      select(
        Group, Observations, Counties,
        Mean_margin, Median_margin, SD_margin
      ) |>
      mutate(
        across(
          c(Mean_margin, Median_margin, SD_margin),
          ~ round(.x, 2)
        )
      )
  }, striped = TRUE, bordered = TRUE)
  
}

shinyApp(ui = ui, server = server)