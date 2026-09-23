library(tidyverse)
library(readxl)
library(mdsr)
library(DBI)
library(RSQLite)

setup_data <- function(con) {
  
  # ------------------
  # Naming Keys
  cat("Initializing...", flush = TRUE)
  
  imprace_key <- data.frame(
    IMPRACE = seq(1, 31),
    NAME = c("White", "Black", "American Indian/Alaskan Native", "Asian", "Pacific Islander", rep("Mixed", 26))
  )
  origin_key <- data.frame(
    ORIGIN = c(1, 2),
    NAME = c("Non-Hispanic", "Hispanic")
  )
  sex_key <- data.frame(
    SEX = c(1, 2),
    NAME = c("Male", "Female")
  )
  
  # Write keys into the database
  dbWriteTable(con, "imprace_key", imprace_key, overwrite = TRUE)
  dbWriteTable(con, "origin_key", origin_key, overwrite = TRUE)
  dbWriteTable(con, "sex_key", sex_key, overwrite = TRUE)
  
  # ----------------------------------------------------
  #
  # SQL QUERY
  #
  # ---------------------------------------------------
  cat("Querying Demographic Data...", flush = TRUE)
  
  demographic_data <- dbGetQuery(con,
             "
            SELECT
                d.STNAME,
                d.CTYNAME,
                
                -- get the FIPS code, must be five digits long
                printf('%02d%03d', d.STATE, d.COUNTY) AS FIPS,
                
                -- group the ages together
                CASE
                    WHEN d.AGE BETWEEN 0 AND 17 THEN 'Age_0_17'
                    WHEN d.AGE BETWEEN 18 AND 29 THEN 'Age_18_29'
                    WHEN d.AGE BETWEEN 30 AND 64 THEN 'Age_30_64'
                    WHEN d.AGE >= 65 THEN 'Age_65_PLUS'
                END AS AGE_GROUP,
                
                -- if origin is Hispanic, use that as the race
                CASE
                    WHEN d.ORIGIN = 1 THEN r.NAME
                    WHEN d.ORIGIN = 2 THEN o.NAME
                END AS RACE,
                
                s.NAME AS SEX,
                SUM(d.RESPOP) AS COUNT
                
            FROM `2020_demographics` AS d
            
            -- Add names to RACE, ORIGIN, and SEX
            JOIN `imprace_key` AS r
                ON r.IMPRACE = d.IMPRACE
            JOIN `origin_key` AS o
                ON o.ORIGIN = d.ORIGIN
            JOIN `sex_key` AS s
                ON s.SEX = d.SEX
            WHERE COUNTY != 0
            
            GROUP BY
                d.STNAME,
                d.CTYNAME,
                FIPS,
                AGE_GROUP,
                RACE,
                s.NAME
           ")
  # ------------------------------------------
  # Population
  cat("Formating Population Data...", flush = TRUE)    
  
  population_data <- demographic_data |>
    group_by(STNAME, CTYNAME, FIPS) |>
    summarise(
      population = sum(COUNT),
      .groups = "drop"
    )
    
  # ------------------------------------------
  # AGE

  cat("Formating Age Data...", flush = TRUE)  
  
  
  # Get the proportion of each age group
  age_data <- demographic_data |>
    group_by(STNAME, CTYNAME, FIPS, AGE_GROUP) |>
    summarise(
      COUNT = sum(COUNT),
      .groups = "drop"
    ) |>
    group_by(FIPS) |>
    mutate(
      PROPORTION = COUNT / sum(COUNT)
    ) |>
    ungroup() |>
    select(STNAME, CTYNAME, FIPS, AGE_GROUP, PROPORTION) |>
    pivot_wider(
      names_from = AGE_GROUP,
      values_from = PROPORTION,
      values_fill = NA
    ) |>
    
  # Reorder the columns
    relocate(
      FIPS,
      STNAME,
      CTYNAME,
      Age_0_17,
      Age_18_29,
      Age_30_64,
      Age_65_PLUS
    ) |>
    
  # Order by FIPS
    arrange(FIPS)

  # ------------------------------------------
  # RACE  

  cat("Formating Race Data...", flush = TRUE)  
  
  # Get the proportion of each race group
  race_data <- demographic_data |>
    group_by(STNAME, CTYNAME, FIPS, RACE) |>
    summarise(
      COUNT = sum(COUNT),
      .groups = "drop"
    ) |>
    group_by(FIPS) |>
    mutate(
      PROPORTION = COUNT / sum(COUNT)
    ) |>
    ungroup() |>
    select(STNAME, CTYNAME, FIPS, RACE, PROPORTION) |>
    pivot_wider(
      names_from = RACE,
      values_from = PROPORTION,
      values_fill = NA
    ) |>
    
  # Reorder the columns
    relocate(
      FIPS,
      STNAME,
      CTYNAME,
      White,
      Black,
      Hispanic,
      Asian,
      `American Indian/Alaskan Native`,
      `Pacific Islander`,
      Mixed
    ) |>
    
  # Order by FIPS
    arrange(FIPS)
  
  # ------------------------------------------
  # SEX  

  cat("Formating Sex Data...", flush = TRUE)  
    
  # Get the proportion of each race group
  sex_data <- demographic_data |>
    group_by(STNAME, CTYNAME, FIPS, SEX) |>
    summarise(
      COUNT = sum(COUNT),
      .groups = "drop"
    ) |>
    group_by(FIPS) |>
    mutate(
      PROPORTION = COUNT / sum(COUNT)
    ) |>
    ungroup() |>
    select(STNAME, CTYNAME, FIPS, SEX, PROPORTION) |>
    pivot_wider(
      names_from = SEX,
      values_from = PROPORTION,
      values_fill = NA
    ) |>
    
    # Reorder the columns
    relocate(
      FIPS,
      STNAME,
      CTYNAME,
      Male,
      Female
    ) |>
    
    # Order by FIPS
    arrange(FIPS)
  
  # ------------------------------
  #        EDUCATION DATA
  # ------------------------------
  
  cat("Formating Education Data...", flush = TRUE)  
  
  education_data <- read.csv("data/Education2023.csv")
  
  education_data <- education_data |> 
    
    # select appropriate education attributes
    filter(
      Attribute %in% c("Percent of adults who are not high school graduates, 2019-23",
                       "Percent of adults who are high school graduates (or equivalent), 2019-23",
                       "Percent of adults completing some college or associate degree, 2019-23",
                       "Percent of adults with a bachelor's degree or higher, 2019-23"
      )
    ) |>
    
    # Fix the FIPS code to be 5 digits long
    mutate(`FIPS.Code` = sprintf("%05d", as.numeric(`FIPS.Code`))) |>
    
    # Remove statewide/countrywide data
    filter(!(Area.name %in% c("United States", state.name))) |>
    
    # Remove DC and Puerto Rico
    filter(!(State %in% c("DC", "PR"))) |>
  
    # rename some columns for consistency
    rename(
      FIPS = `FIPS.Code`,
      STNAME = State,
      CTYNAME = Area.name,
      EDUCATION = Attribute
      ) |>
    group_by(STNAME, CTYNAME, FIPS, EDUCATION) |>
    
    # change values from 0-100 to 0-1
    summarise(
      COUNT = sum(Value) / 100,
      .groups = "drop"
      ) |> 
    pivot_wider(
      names_from = EDUCATION,
      values_from = COUNT,
      values_fill = NA
    ) |>
    
    # rename education level columns
    rename(
      less_than_hs = "Percent of adults who are not high school graduates, 2019-23",
      high_school = "Percent of adults who are high school graduates (or equivalent), 2019-23",
      some_college = "Percent of adults completing some college or associate degree, 2019-23",
      bachelors_plus = "Percent of adults with a bachelor's degree or higher, 2019-23"
    ) |>
    
    # reorder the columns
    relocate(
      FIPS,
      STNAME,
      CTYNAME,
      less_than_hs,
      high_school,
      some_college,
      bachelors_plus
    ) |>
    
  # Order by FIPS
    arrange(FIPS)

    # ------------------------------
    #       EMPLOYMENT DATA
    # ------------------------------

  cat("Formating Income Data...", flush = TRUE)  
        
  employment_data <- read.csv("data/Unemployment2023.csv")
    
  employment_data <- employment_data |>

    # Fix the FIPS code to be 5 digits long
    mutate(`FIPS_Code` = sprintf("%05d", as.numeric(`FIPS_Code`))) |>
    
    # Remove statewide/countrywide data
    filter(!(Area_Name %in% c("United States", state.name))) |>
    
    # Remove DC and Puerto Rico
    filter(!(State %in% c("DC", "PR"))) |>
    filter(Attribute == "Median_Household_Income_2022") |>
    
    # Rename columns
    rename(
      FIPS = FIPS_Code,
      STNAME = State,
      CTYNAME = Area_Name,
      Median_Household_Income = Value
      ) |>
    select(FIPS, STNAME, CTYNAME, Median_Household_Income)
   
  # -------------------------------------------- 
  # Election Results
  
  cat("Formating Election Data...", flush = TRUE)  
  
  election_pres_2020 <- read.csv("data/election_data/2020/2020_US_County_Level_Presidential_Results.csv")
  election_pres_2024 <- read.csv("data/election_data/2024/2024_US_County_Level_Presidential_Results.csv")
  
  elect1 <- format_election_results(election_pres_2020)
  elect2 <- format_election_results(election_pres_2024)
  
  result <- list(
    population_data = population_data,
    age_data = age_data,
    race_data = race_data,
    education_data = education_data,
    employment_data = employment_data,
    sex_data = sex_data,
    election_data = list(pres_2020 = elect1, pres_2024 = elect2)
  )
  
  
  return(result)
}

format_election_results <- function(df) {
  df <- df |>
    # Ignore DC for Presidential Elections
    filter(state_name != "District of Columbia") |>
    
    # Ensure FIPS code is 5 digits long
    mutate(county_fips = sprintf("%05d", county_fips)) |>
    
    # Rename columns
    rename(
      STNAME = state_name,
      CTYNAME = county_name,
      FIPS = county_fips,
      total = total_votes,
      margin = per_point_diff
      ) |>
    
    # Select appropriate columns
    select(STNAME, CTYNAME, FIPS, total, diff, margin) |>
    
    # Relocate columns
    relocate(FIPS, STNAME, CTYNAME, total, diff, margin) |>
    
    # Get state margin
    group_by(STNAME) |>
    mutate(state_margin = sum(diff) / sum(total)) |>
    ungroup() |>
    
    # Get relative margin for each county (relative to its state)
    mutate(relative_state_margin = margin - state_margin)
  
  return(df)
}

download_data <- function(url) {
  # increase timeout to 10 minutes per url
  options(timeout = 600)
  
  # create temp file
  tmp <- tempfile(fileext = ".csv")
  
  # download file using libcurl method
  download.file(
    url,
    tmp,
    method = "libcurl",
    mode = "wb"
  )
  
  data <- read.csv(tmp)
  
  # remove temp file
  unlink(tmp)
  
  return(data)
}

get_election_data <- function(csv_urls = c(), csv_files = c()) {
  election_result <- list() 
  
  # Marks whether a data source is a URL or file directory
  sources <- c(
    lapply(csv_files, function(x) list(type = "file", value = x)),
    lapply(csv_urls, function(x) list(type = "url", value = x))
  )
  
  for (source in sources) {
    print(source)
    if (source$type == "url") {
      data <- download_data(source$value)
    } else {
      data <- read.csv(source$value)
    }
    
    # fix formatting issue
    
    data <- data |> mutate(
      office = if_else(
        office == "GOVERNOR AND LIEUTENANT GOVERNOR",
        "GOVERNOR",
        office
      )
    )
    
    # Only look at US SENATE and GOVERNOR races
    data <- data |> filter(office %in% c("US SENATE", "GOVERNOR"))
    
    
    # Get election year and office name
    
    # If column "year" exists, use it. Otherwise get from a "Date" column.
    # Ignores upper/lower case.
    
    if ("year" %in% tolower(names(data))) {
      election_year <- data[[which(tolower(names(data)) == "year")]][1]
    } else if ("date" %in% tolower(names(data))) {
      election_date <- data[[which(tolower(names(data)) == "date")]][1]
      election_year <- year(election_date)
    }
    
    # If a column uses "candidatevotes" to denote votes rather than "votes," change it to "votes"
    if ("candidatevotes" %in% names(data)) {
      names(data)[names(data) == "candidatevotes"] <- "votes"
    }
    
    office <- data$office[1]
    election_name <- paste(election_year, office)
    
    
    
    data <- data |>
      # Only want result totals
      filter(mode == "TOTAL") |>
      
      # Only want data for counties
      filter(!is.na(county_fips)) |>
      
      # Force FIPS to be 5 digits
      mutate(county_fips = sprintf("%05d", county_fips)) |>
      
      # Replace empty string in party_simplified with NA
      mutate(
        party_simplified = na_if(party_simplified, ""),
        
        # * means votes withheld due to privacy considerations w/ low turnout, replace with NA
        # since the number of voters is so small, we can ignore them.
        votes = na_if(as.character(votes), "*"),
        
        # ensure "votes" is are numeric
        votes = as.numeric(votes)) |>
      
      # Select and group by appropriate counties and simplified parties, get vote totals per county
      select(county_fips, state, county_name, office, party_simplified, votes) |> 
      group_by(county_fips, state, county_name, office, party_simplified) |> 
      summarise(
        votes = sum(as.numeric(votes), na.rm = TRUE),
        suppressed = any(is.na(votes)),
        .groups = "drop") |> 
      ungroup() |>
      
      # Create wide table
      pivot_wider(names_from = party_simplified, values_from = votes, values_fill = 0)
    
    
    # Now add total, diff, margin, state_margin, and relative_state_margin
    
    # Get party cols
    party_cols <- 5:ncol(data)
    
    data <- data |>
      mutate(
        total = rowSums(data[, party_cols], na.rm = TRUE),
        diff = REPUBLICAN - DEMOCRAT,
        margin = diff / total
      ) |>
      group_by(state) |>
      mutate(
        state_margin = sum(diff, na.rm = TRUE) / sum(total, na.rm = TRUE)
      ) |>
      ungroup() |>
      mutate(
        relative_state_margin = margin - state_margin
      )
    
    # deterministic ordering
    data <- data |> arrange(county_fips)
    
    
    election_result[[election_name]] <- data
    
  }
  
  
  return(election_result)
}

relative_percentile_by_state <- function(df) {
  # Find columns to be transformed
  cols <- names(df)[4:ncol(df)]
  
  # Percentile, but subtract 0.5 so that 0 corresponds to median
  # and + corresponds to larger than median and vice versa
  result <- df |>
    group_by(STNAME) |>
    mutate(
      across(
        cols,
        ~ percent_rank(.x) - 0.5
      )
    ) |>
    ungroup()
  
  return(result)
}

relative_z_score_by_state <- function(df) {
  # Find columns to be transformed
  cols <- names(df)[4:ncol(df)]
  
  # Find the z-score of each demographic relative to the state
  # Might be better than percentile. Will track how extreme the point is as well.
  result <- df |>
    group_by(STNAME) |>
    mutate(
      across(
        cols,
        ~ (.x - mean(.x)) / sd(.x)
      )
    ) |>
    ungroup()
  
  return(result)
}

centered_median_by_state <- function(df) {
  # Find columns to be transformed
  cols <- names(df)[4:ncol(df)]
  
  # Center raw data by median of the state
  result <- df |>
    group_by(STNAME) |>
    mutate(
      across(
        cols,
        ~ .x - median(.x)
      )
    ) |>
    ungroup()
  
  return(result)  
}

combine_results <- function(data_list, years = c(2020:2024), transform = "none", presidential = TRUE, governor = TRUE, senate = TRUE) {
  # Transform data into percentile
  if (transform == "percentile") {
    for (i in 1:(length(data_list) -1 )) {
      data_list[[i]] <- relative_percentile_by_state(data_list[[i]])
    }
  }
  if (transform == "z_score") {
    for (i in 1:(length(data_list) -1 )) {
      data_list[[i]] <- relative_z_score_by_state(data_list[[i]])
    }    
  }
  if (transform == "median") {
    for (i in 1:(length(data_list) -1 )) {
      data_list[[i]] <- centered_median_by_state(data_list[[i]])
    }   
  }
  
  # Initialize list
  results <- data_list[["population_data"]]
  
  # Join the remaining list
  for (i in 2:(length(data_list) - 1)) {
    results <- results |>
      left_join(data_list[[i]][, -c(2, 3)], by = "FIPS")
  }
  
  # FOR TEMP USE ONLY! MAKE ACTUAL SOLUTION LATER!
  results <- results |>
    left_join(data_list[[length(data_list)]]$pres_2020[, -c(2, 3)], by = "FIPS")
    
  
  
  return(results)
}

