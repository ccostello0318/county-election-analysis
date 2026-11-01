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
    NAME = c("race_white", "race_black", "race_american_indian", "race_asian", "race_pacific_islander", rep("race_mixed", 26))
  )
  origin_key <- data.frame(
    ORIGIN = c(1, 2),
    NAME = c("race_non_hispanic", "race_hispanic")
  )
  sex_key <- data.frame(
    SEX = c(1, 2),
    NAME = c("sex_male", "sex_female")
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
                    WHEN d.AGE BETWEEN 0 AND 17 THEN 'age_0_17'
                    WHEN d.AGE BETWEEN 18 AND 29 THEN 'age_18_29'
                    WHEN d.AGE BETWEEN 30 AND 64 THEN 'age_30_64'
                    WHEN d.AGE >= 65 THEN 'age_65_plus'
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
      .groups = "drop") |>
    rename(
      state_name = STNAME,
      county_name = CTYNAME,
      fips = FIPS
    ) |>
    arrange(fips)
    
    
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
      PROPORTION = 100 * COUNT / sum(COUNT)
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
      age_0_17,
      age_18_29,
      age_30_64,
      age_65_plus
    ) |>
    
    # Rename columns
    rename(
      fips = FIPS,
      state_name = STNAME,
      county_name = CTYNAME,
    ) |>
    
  # Order by FIPS
    arrange(fips)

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
      PROPORTION = 100 * COUNT / sum(COUNT)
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
      race_white,
      race_black,
      race_hispanic,
      race_asian,
      race_american_indian,
      race_pacific_islander,
      race_mixed
    ) |>
  
  # Rename columns
    rename(
      fips = FIPS,
      state_name = STNAME,
      county_name = CTYNAME
    ) |>
  
  # Order by FIPS
    arrange(fips)
  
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
      PROPORTION = 100 * COUNT / sum(COUNT)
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
      sex_male,
      sex_female
    ) |>
    
    # Rename columns
    rename(
      fips = FIPS,
      state_name = STNAME,
      county_name = CTYNAME,
    ) |>
    
    # Order by FIPS
    arrange(fips)
  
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
      fips = `FIPS.Code`,
      state_name = State,
      county_name = Area.name,
      EDUCATION = Attribute
      ) |>
    group_by(state_name, county_name, fips, EDUCATION) |>
    
    # change values from 0-100 to 0-1
    summarise(
      COUNT = 100 * sum(Value) / 100,
      .groups = "drop"
      ) |> 
    pivot_wider(
      names_from = EDUCATION,
      values_from = COUNT,
      values_fill = NA
    ) |>
    
    # rename education level columns
    rename(
      edu_less_than_hs = "Percent of adults who are not high school graduates, 2019-23",
      edu_high_school = "Percent of adults who are high school graduates (or equivalent), 2019-23",
      edu_some_college = "Percent of adults completing some college or associate degree, 2019-23",
      edu_bachelors_plus = "Percent of adults with a bachelor's degree or higher, 2019-23"
    ) |>
    
    # reorder the columns
    relocate(
      fips,
      state_name,
      county_name,
      edu_less_than_hs,
      edu_high_school,
      edu_some_college,
      edu_bachelors_plus
    ) |>
    
  # Order by FIPS
    arrange(fips)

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
      fips = FIPS_Code,
      state_name = State,
      county_name = Area_Name,
      median_household_income = Value
      ) |>
    select(fips, state_name, county_name, median_household_income)
   
  # -------------------------------------------- 
  # Election Results
  
  cat("Formating Election Data...", flush = TRUE)  
  
  elections <- get_election_data(
    csv_urls  = c(
      "https://dataverse.harvard.edu/api/access/datafile/13730906"
    ),
    csv_files = c(
      "data/election_data/2020/2020_SENATE_precinct_general.csv",
      "data/election_data/2020/2020_STATE_precinct_general.csv",
      "data/election_data/2022/2022_SENATE_precinct_general.csv",
      "data/election_data/2022/2022_STATE_precinct_general.csv",
      "data/election_data/2024/2024_SENATE_precinct_general.csv"
    ))
  
  # -------------------------------------------
  #
  # AREA DATA
  #
  # -----------------------------------------
  
  area_data <- read.delim("data/2020_Gaz_counties_national.txt") |>
    mutate(GEOID = sprintf("%05d", as.numeric(GEOID))) |>
    rename(
      fips = GEOID,
      county_name = NAME,
      state_abb = USPS,
      land_sq_mi = ALAND_SQMI
    ) |>
    select(fips, state_abb, county_name, land_sq_mi)
  

  
  result <- list(
    population_data = population_data,
    age_data = age_data,
    race_data = race_data,
    education_data = education_data,
    employment_data = employment_data,
    sex_data = sex_data,
    area_data = area_data,
    election_data = elections
  )
  
  
  return(result)
}

format_pres_results <- function() {
  pres_list <- list()
  
  pres_data <- read.csv("data/election_data/2000_2024_PRESIDENTIAL_county_general.csv")
  
  pres_data <- pres_data |>
    
    # Rename columns
    rename(state_name = state, fips = county_fips, votes = candidatevotes, total = totalvotes) |>
    
    # Remove bad party names and statewide results
    filter(fips != "NA", party != "") |>
    
    # Make FIPS code 5 digits long
    mutate(fips = sprintf("%05d", fips)) |>
    
    # Group by year, county, and party
    group_by(year, fips, state_name, county_name, party) |>
    
    # Use TOTAL if it exists, otherwise choose one total from a voting method
    summarise(
      votes = if (any(mode == "TOTAL")) {
        sum(votes[mode == "TOTAL"], na.rm = TRUE)
      } else {
        sum(votes[mode != "TOTAL"], na.rm = TRUE)
      },
      total = if (any(mode == "TOTAL")) {
        first(total[mode == "TOTAL"])
      } else {
        first(total[mode != "TOTAL"])
      }
    ) |>
    
    # Wide table with party columns
    pivot_wider(names_from = party, values_from = votes) |>
    
    # Add a difference column
    mutate(diff = REPUBLICAN - DEMOCRAT) |>
    
    # Add a margin column
    mutate(margin = diff / total) |>
    
    # Get state margin
    group_by(year, state_name) |>
    mutate(state_margin = sum(diff, na.rm = TRUE) / sum(total, na.rm = TRUE)) |>
    ungroup()
  
  
  # Split into years
  
  for (e_year in c(2012, 2016, 2020, 2024)) {
    name <- paste(e_year, "US PRESIDENT")
    
    pres_list[[name]] <- pres_data |> filter(year == e_year) |>
      select(fips, state_name, county_name, total, diff, margin, state_margin)
  }
  
  return(pres_list)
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
    
    
    # NM data does not give party, but we know the candidates.
    # Also true for NJ 2024 Senate
    candidate_party <- c(
      "MICHELLE LUJAN GRISHAM" = "DEMOCRAT",
      "KAREN EVETTE BEDONIE" = "OTHER",
      "MARK V RONCHETTI" = "REPUBLICAN",
      "ANDY KIM" = "DEMOCRAT",
      "CURTIS BASHAW" = "REPUBLICAN",
      "KENNETH R KAPLAN" = "OTHER",
      "CHRISTINA KHALIL" = "OTHER",
      "PATRICIA G MOONEYHAM" = "OTHER"
    )    

    # Only look at US SENATE and GOVERNOR races
    data <- data |> filter(office %in% c("US SENATE", "GOVERNOR"))
    
    
    # Fix 2022 Senate Data
    

    
    data <- data |> mutate(
      party_simplified = if_else(
        party_detailed == "DEMOCRATIC",
        "DEMOCRAT",
        party_simplified
      )
    ) |>
    # For NM
    mutate(
      party_simplified = if_else(
        state == "NEW MEXICO" &
          office == "GOVERNOR" &
          year == 2022 &
          (is.na(party_simplified) | party_simplified == ""),
        candidate_party[candidate],
        party_simplified
      )
    ) |>
    # For NJ
      mutate(
        party_simplified = if_else(
          state == "NEW JERSEY" &
            office == "US SENATE" &
            year == 2024 &
            (is.na(party_simplified) | party_simplified == ""),
          candidate_party[candidate],
          party_simplified
        )
      )
    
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
    
    # Get office name
    office <- data$office[1]
    
    # For table name
    election_name <- paste(election_year, office)
    
    
    
    data <- data |>
      
      # Use result totals when TOTAL exists, otherwise use all other modes
      group_by(year, county_fips) |>
      filter(
        if (any(mode == "TOTAL")) {
          mode == "TOTAL"
        } else {
          mode != "TOTAL"
        }
      ) |>
      ungroup() |>
      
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
      )
    
    # Manual fix for fips 16077 in 2022 GOV election
    
    if (election_year == "2022" & office == "GOVERNOR") {
      index <- which(data$county_fips == "16077")
      
      data$total[index] <- 1411 + 297 + 30 + 210 + 24 + 4
      data$diff[index] <- 1411 - 297
      data$margin[index] <- data$diff[index] / data$total[index]      
    }
  
    # Manual fix for fips 18017	(Cass), 18027	(Daviess), 18105 (Monroe), and 18143 (Scott) in Indiana for 2022 Senate
    # SOURCE: WIKIPEDIA (sorry)
    
    if (election_year == "2022" & office == "US SENATE") {
      # CASS COUNTY
      index <- which(data$county_fips == "18017")
      
      data$total[index] <- 8588
      data$diff[index] <- 6250 - 2081
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # DAVIESS COUNTY
      index <- which(data$county_fips == "18027")
      
      data$total[index] <- 6987
      data$diff[index] <- 5754 - 1059
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # MONROE COUNTY
      index <- which(data$county_fips == "18105")
      
      data$total[index] <- 40236
      data$diff[index] <- 14286 - 24777
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # SCOTT COUNTY
      index <- which(data$county_fips == "18143")
      
      data$total[index] <- 6832
      data$diff[index] <- 4782 - 1864
      data$margin[index] <- data$diff[index] / data$total[index]
    }
    
    # Manual fix for 2024 results
    if (election_year == "2024" & office == "GOVERNOR") {
      # TIPPECANOE COUNTY IN GOV
      index <- which(data$county_fips == "18157")
      
      data$total[index] <- 63880
      data$diff[index] <- -2695
      data$margin[index] <- data$diff[index] / data$total[index]      
        
      # ESSEX COUNTY VT GOV
      index <- which(data$county_fips == "50009")
      
      data$total[index] <- 2773 + 375 + 220
      data$diff[index] <- 2773 - 375
      data$margin[index] <- data$diff[index] / data$total[index]       

    }
    if (election_year == "2024" & office == "US SENATE") {
      
      # WASHINGTON COUNTY NY SEN
      index <- which(data$county_fips == "36115")
      
      data$total[index] <- 27911
      data$diff[index] <- 2682
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # OTSEGO COUNTY NY SEN
      index <- which(data$county_fips == "36077")
      
      data$total[index] <- 27523
      data$diff[index] <- 611
      data$margin[index] <- data$diff[index] / data$total[index] 
      
      
      # ESSEX COUNTY NJ SEN
      index <- which(data$county_fips == "34013")
      
      data$total[index] <- 299887
      data$diff[index] <- -141160
      data$margin[index] <- data$diff[index] / data$total[index]
    }
    
        
    data <- data |> group_by(state) |>
      mutate(
        state_margin = sum(diff, na.rm = TRUE) / sum(total, na.rm = TRUE)
      ) |>
      ungroup() |>
      mutate(
        relative_state_margin = margin - state_margin
      ) |>
      select(
        county_fips,
        state,
        county_name,
        office,
        total,
        diff,
        margin,
        state_margin,
        relative_state_margin
      ) |>
      
    # rename columns
      rename(
        state_name = state,
        fips = county_fips)
      
    # deterministic ordering
    data <- data |> arrange(fips)
    
    
    election_result[[election_name]] <- data
  }
  
  pres_results <- format_pres_results()
  
  # Combine election results
  election_data <- c(
    election_result,
    pres_results
    )
  
  # Add previous presidential election margin and county weight
  original_election_data <- election_data
  election_names <- names(original_election_data)
  
  election_data <- lapply(
    election_names,
    function(election_name) {
      
      data <- original_election_data[[election_name]]
      
      current_year <- as.numeric(
        strsplit(election_name, " ")[[1]][1]
      )
      
      previous_years <- c(2016, 2020, 2024)
      previous_years <- previous_years[previous_years < current_year]
      
      if (length(previous_years) == 0) {
        data$previous_presidential_margin <- NA_real_
        data$previous_statewide_presidential_margin <- NA_real_
        data$previous_presidential_county_weight <- NA_real_
        return(data)
      }
      
      previous_year <- max(previous_years)
      previous_name <- paste(previous_year, "US PRESIDENT")
      
      if (!previous_name %in% names(original_election_data)) {
        data$previous_presidential_margin <- NA_real_
        data$previous_statewide_presidential_margin <- NA_real_
        data$previous_presidential_county_weight <- NA_real_
        return(data)
      }
      
      previous_presidential <- original_election_data[[previous_name]] |>
        group_by(state_name) |>
        mutate(
          previous_presidential_county_weight =
            total / sum(total, na.rm = TRUE)
        ) |>
        ungroup() |>
        select(
          fips,
          previous_presidential_margin = margin,
          previous_statewide_presidential_margin = state_margin,
          previous_presidential_county_weight
        )
      
      data |>
        left_join(previous_presidential, by = "fips")
    }
  )
  
  names(election_data) <- election_names
  
  return(election_data)
}

relative_percentile_by_state <- function(df) {
  # Find columns to be transformed
  cols <- names(df)[4:ncol(df)]
  
  # Percentile, but subtract 0.5 so that 0 corresponds to median
  # and + corresponds to larger than median and vice versa
  result <- df |>
    group_by(state_name) |>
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
    group_by(state_name) |>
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
    group_by(state_name) |>
    mutate(
      across(
        cols,
        ~ .x - median(.x)
      )
    ) |>
    ungroup()
  
  return(result)  
}

combine_results <- function(data_list,
                            use_percent_for_elections = TRUE,
                            transform = "none",
                            categories = TRUE,
                            years = c(2020:2023),
                            offices = c("US PRESIDENT", "US SENATE", "GOVERNOR")
                            ) {
  data_list$employment_data <- data_list$employment_data |> mutate(log_10_median_household_income = log(median_household_income, base = 10))
  
  if (transform != "none" && categories) {
    stop("There cannot be a transformation when splitting counties into categories.")
  }
  
  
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
  
  # Get election data
  election_data <- data_list$election_data
  
  # Get election names
  election_names <- names(election_data)
  
  # Extract year and office
  election_years <- as.numeric(sub(" .*", "", election_names))
  election_offices <- sub("^[0-9]+ ", "", election_names)
  
  # Keep elections matching both conditions
  keep <- election_years %in% years &
    election_offices %in% offices
  
  election_data <- election_data[keep]
  
  # Combine all selected elections into one data frame
  election_data <- purrr::imap_dfr(election_data, function(x, election_name) {
    
    election_year <- as.numeric(sub(" .*", "", election_name))
    election_office <- sub("^[0-9]+ ", "", election_name)
    
    x |>
      mutate(
        year = election_year,
        office = election_office
      )
  }) |>
    # Select necessary columns
    select(
      fips,
      year,
      office,
      total,
      diff,
      margin,
      state_margin,
      previous_presidential_margin,
      previous_statewide_presidential_margin,
      previous_presidential_county_weight)
    
  
  
  
  # Initialize list
  results <- data_list[["population_data"]]
  
  # Join the remaining list
  for (i in 2:(length(data_list) - 1)) {
    results <- results |>
      left_join(data_list[[i]][, -c(2, 3)], by = "fips")
  }
  
  # Get county density
  
  results <- results |> mutate(density_per_sq_mi = population / land_sq_mi)
  
  # Get county characteristics
  
  if (categories) {
    results <- category_characteristics(results)    
  }

  
  # Join election data
  results <- results |>
    left_join(election_data, by = "fips")
    
  
  if (use_percent_for_elections == TRUE) {
    results <- results |> mutate(
      margin = margin * 100,
      state_margin = state_margin * 100,
      previous_presidential_margin = previous_presidential_margin * 100,
      previous_statewide_presidential_margin = previous_statewide_presidential_margin * 100
    )
  }
  
  
  return(results)
}

category_characteristics <- function(df) {
  # THIS FUNCTION ASSUMES UNTRANSFORMED VALUES FOR PERCENTS
  
  
  # Age Data
  res <- df |>
    mutate(majority_65_plus = if_else(age_65_plus >= 50, TRUE, FALSE)) |>
  
  # Race Data
    mutate(majority_white = if_else(race_white >= 50, TRUE, FALSE)) |>
    mutate(majority_black = if_else(race_black >= 50, TRUE, FALSE)) |>
    mutate(majority_hispanic = if_else(race_hispanic >= 50, TRUE, FALSE)) |>
    mutate(majority_american_indian = if_else(race_american_indian >= 50, TRUE, FALSE)) |>
    mutate(
      plurality_white = if_all(
        starts_with("race") & !matches("^race_white$"),
        ~ race_white > .x
      )
    ) |>
    
  # Education Data
    mutate(majority_college = if_else(edu_some_college + edu_bachelors_plus >= 50, TRUE, FALSE)) |>
    
  # Density
    mutate(
      county_type = 
        if_else(
          density_per_sq_mi <= 250, "rural",
          if_else(density_per_sq_mi < 750, "suburban", "urban")
        )
      ) |>
    
  select(-starts_with(c("age", "race", "sex", "edu")))

  return(res)
}
