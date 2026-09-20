library(tidyverse)
library(readxl)
library(mdsr)
library(DBI)
library(RSQLite)

setup_data <- function(con) {
  
  # race key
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
  dbWriteTable(con, "imprace_key", imprace_key, overwrite = TRUE)
  dbWriteTable(con, "origin_key", origin_key, overwrite = TRUE)
  dbWriteTable(con, "sex_key", sex_key, overwrite = TRUE)
  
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
  
  # ------------------------------
  #        EDUCATION DATA
  # ------------------------------
  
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
    
    # fix the FIPS code to be 5 digits long
    mutate(`FIPS.Code` = sprintf("%05d", as.numeric(`FIPS.Code`))) |>
    
    # remove statewide/countrywide data
    filter(!(Area.name %in% c("United States", state.name))) |>
    
    # remove DC and Puerto Rico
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
      
  employment_data <- read.csv("data/Unemployment2023.csv")
    
    
    
    
  election_pres_2020 <- read.csv("data/2020_US_County_Level_Presidential_Results.csv")
  election_pres_2024 <- read.csv("data/2024_US_County_Level_Presidential_Results.csv")
  
  result <- list(
    age_data = age_data,
    race_data = race_data,
    education_data = education_data,
    employment_data = employment_data
  )
  
  
  return(result)
}


getStateInfo <- function(state_abb = "ALL", db = con, year = 2020) {
  
  
  
  # --- for just a particular state 
  
  if (!(state_abb %in% c("ALL", state.abb))) {warning("Warning! Not a state!")}
  if (state_abb %in% c("HI", "AK", "CT")) {warning("Warning! Unsupported state!")}
  # HI: missing a lot of data and culturally different from rest of the counties
  # AK: missing a lot of data and culturally different from rest of the counties
  # CT: got rid of their counties in 2022-2023. not enough data
  
  state_abbs <- state.abb[!state.abb %in% c("AK", "HI", "CT")]
  state_names <- state.name[!state.abb %in% c("AK", "HI", "CT")]
  
  
  # State name
  if (state_abb == "ALL") {
    state_name <- NULL
  } else {
    state_name <- state.name[match(state_abb, state.abb)]
  }
  
  
  # --------------------------------------------------
  # Demographic data
  # --------------------------------------------------
  
  state_filter <- if (state_abb == "ALL") {
    paste0(
      " AND d.STNAME IN ('",
      paste(state_names, collapse = "', '"),
      "')"
    )
  } else {
    paste0(" AND d.STNAME = '", state_name, "'")
  }

  data <- dbGetQuery(db,paste0("
            SELECT
              d.STNAME,
              d.CTYNAME,
              d.STATE,
              d.COUNTY,
              printf('%02d%03d', d.STATE, d.COUNTY) AS FIPS,
              d.AGE,
              d.ORIGIN,
              k.RACE,
              SUM(d.RESPOP) AS COUNT
            FROM `2020_demographics` AS d
            JOIN imprace_key AS k
              ON k.IMPRACE = d.IMPRACE
            WHERE COUNTY != 0",
            state_filter,
            "
            GROUP BY
              d.STNAME,
              d.CTYNAME,
              d.STATE,
              d.COUNTY,
              d.AGE,
              d.ORIGIN,
              k.RACE
            "))
  age_data <- data |>
    group_by(STNAME, CTYNAME, FIPS, AGE) |>
    summarise(
      COUNT = sum(COUNT),
      .groups = "drop"
    ) |>
    group_by(FIPS) |>
    mutate(
      PROPORTION = COUNT / sum(COUNT)
    ) |>
    ungroup() |>
    select(STNAME, CTYNAME, FIPS, AGE, PROPORTION) |>
    mutate(
      AGE = paste0("Age_", AGE)
    ) |>
    pivot_wider(
      names_from = AGE,
      values_from = PROPORTION,
      values_fill = 0
    )
  race_data <- data |>
    mutate(
      RACE = if_else(ORIGIN == 2, "Hispanic", RACE)
    ) |>
    group_by(FIPS, RACE) |>
    summarise(
      COUNT = sum(COUNT),
      .groups = "drop"
    ) |>
    group_by(FIPS) |>
    mutate(
      PROPORTION = COUNT / sum(COUNT)
    ) |>
    ungroup() |>
    select(FIPS, RACE, PROPORTION) |>
    mutate(
      RACE = paste0("Race_", gsub(" ", "_", RACE))
    ) |>
    pivot_wider(
      names_from = RACE,
      values_from = PROPORTION,
      values_fill = 0
    )
  
  county_data <- age_data |>
    left_join(race_data, by = "FIPS")
  
  # -------------------------------------
  #   EDUCATION
  # -------------------------------------
  
  education_filter <- if (state_abb == "ALL") {
    paste0(
      " WHERE State IN ('",
      paste(state_abbs, collapse = "', '"),
      "')"
    )
  } else {
    paste0(" WHERE State = '", state_abb, "'")
  }
  
  education_data <- dbGetQuery(con, paste0("
    SELECT
      printf('%05d', `FIPS.Code`) AS FIPS,
  
      MAX(CASE
        WHEN Attribute =
          'Percent of adults who are not high school graduates, 2019-23'
        THEN Value
      END) / 100.0 AS Education_Less_HS,
  
      MAX(CASE
        WHEN Attribute =
          'Percent of adults who are high school graduates (or equivalent), 2019-23'
        THEN Value
      END) / 100.0 AS Education_HS,
  
      MAX(CASE
        WHEN Attribute =
          'Percent of adults completing some college or associate degree, 2019-23'
        THEN Value
      END) / 100.0 AS Education_Some_College,
  
      MAX(CASE
        WHEN Attribute =
          'Percent of adults with a bachelor''s degree or higher, 2019-23'
        THEN Value
      END) / 100.0 AS Education_Bachelors
  
    FROM `2023_education`",
    education_filter, "
  
    GROUP BY `FIPS.Code`
  "))
  
  # -------------------------------------
  #   EMPLOYMENT
  # -------------------------------------  
  
  employment_filter <- if (state_abb == "ALL") {
    paste0(
      " WHERE State IN ('",
      paste(state_abbs, collapse = "', '"),
      "')"
    )
  } else {
    paste0(" WHERE State = '", state_abb, "'")
  }
  
  employment_data <- dbGetQuery(con, paste0("
    SELECT
      printf('%05d', `FIPS_Code`) AS FIPS,
  
      MAX(CASE
        WHEN Attribute = 'Median_Household_Income_2022'
        THEN Value
      END) AS Median_Income,
  
      MAX(CASE
        WHEN Attribute = 'Unemployment_rate_2023'
        THEN Value
      END) / 100.0 AS Unemployment_Rate
  
    FROM `2023_employment`",
    employment_filter, "
  
    GROUP BY `FIPS_Code`
  "))

  # ------------------
  # 2020 Election Data
  # ------------------
  
  election_filter <- if (state_abb == "ALL") {
    paste0(
      " WHERE state_name IN ('",
      paste(state_names, collapse = "', '"),
      "')"
    )
  } else {
    paste0(" WHERE state_name = '", state_name, "'")
  }
  
  if (year == 2020) {
    county_election_data_2020 <- dbGetQuery(con, paste0("
    SELECT
      printf('%05d', `county_fips`) AS FIPS,
      total_votes,
      diff,
      `per_point_diff`
      FROM `2020_presidential_results`",
      election_filter, "
      
      GROUP BY `county_fips`
    "))
    education_data <- education_data |>
      mutate(FIPS = as.character(FIPS))
    
    employment_data <- employment_data |>
      mutate(FIPS = as.character(FIPS))
    
    county_data <- county_data |>
      left_join(education_data, by = "FIPS") |>
      left_join(employment_data, by = "FIPS") |>
      left_join(county_election_data_2020, by = "FIPS")
    
    county_data <- county_data |>
      group_by(STNAME) |>
      mutate(
        state_margin = sum(diff, na.rm = TRUE) / sum(total_votes, na.rm = TRUE),
        relative_margin = per_point_diff - state_margin
      ) |>
      ungroup()
  }
  if (year == 2024) {
    county_election_data_2024 <- dbGetQuery(con, paste0("
    SELECT
      printf('%05d', `county_fips`) AS FIPS,
      total_votes,
      diff,
      `per_point_diff`
      FROM `2024_presidential_results`",
                                                        election_filter, "
      
      GROUP BY `county_fips`
    "))
    
    education_data <- education_data |>
      mutate(FIPS = as.character(FIPS))
    
    employment_data <- employment_data |>
      mutate(FIPS = as.character(FIPS))
    
    county_data <- county_data |>
      left_join(education_data, by = "FIPS") |>
      left_join(employment_data, by = "FIPS") |>
      left_join(county_election_data_2024, by = "FIPS")
    
    county_data <- county_data |>
      group_by(STNAME) |>
      mutate(
        state_margin = sum(diff, na.rm = TRUE) / sum(total_votes, na.rm = TRUE),
        relative_state_margin = per_point_diff - state_margin
      ) |>
      ungroup()
    
    county_data <- country_data |>
      mutate(
        national_margin = sum(diff, na.rm = TRUE) / sum(total_votes, na.rm = TRUE),
        relative_national_margin = per_point_diff - national_margin
      )
  }
  
  

  
  county_data <- county_data |>
    mutate(
      Median_Income = percent_rank(Median_Income)
    )
  
  return(county_data)
}

group_ages <- function(data) {
  res <- data |>
    mutate(
      Age_0_17 = rowSums(across(paste0("Age_", 0:17)), na.rm = TRUE),
      Age_18_29 = rowSums(across(paste0("Age_", 18:29)), na.rm = TRUE),
      Age_30_64 = rowSums(across(paste0("Age_", 30:64)), na.rm = TRUE),
      Age_65_PLUS = rowSums(across(paste0("Age_", 65:100)), na.rm = TRUE)
    ) |>
    select(-all_of(paste0("Age_", 0:100))) |>
    relocate(
      Age_0_17,
      Age_18_29,
      Age_30_64,
      Age_65_PLUS,
      .after = FIPS
    )
  return(res)
}
