library(tidyverse)
library(readxl)
library(mdsr)
library(DBI)
library(RSQLite)

setUpDatabase <- function() {
  
  imprace_key <- data.frame(
    IMPRACE = seq(1, 31),
    RACE = c("White", "Black", "American Indian/Alaskan Native", "Asian", "Pacific Islander", rep("Mixed", 26))
  )
  
  con <- dbConnect(RSQLite::SQLite(), dbname = "us_county_information.db")
  dbWriteTable(con, "2020_demographics", read.csv("data/MARC2020-County-US.csv"), overwrite = TRUE)
  dbWriteTable(con, "imprace_key", imprace_key, overwrite = TRUE)
  dbWriteTable(con, "2023_education", read.csv("data/Education2023.csv"), overwrite = TRUE)
  dbWriteTable(con, "2023_employment", read.csv("data/Unemployment2023.csv"), overwrite = TRUE)
  dbWriteTable(con, "2020_presidential_results", read.csv("data/2020_US_County_Level_Presidential_Results.csv"), overwrite = TRUE)
  dbWriteTable(con, "2024_presidential_results", read.csv("data/2024_US_County_Level_Presidential_Results.csv"), overwrite = TRUE)
  return(con)
}


getStateInfo <- function(state_abb = "NY", db = con) {
  if (!(state_abb %in% state.abb)) {warning("Warning! Not a state!")}
  state_name <- state.name[which(state.abb == state_abb)]
  
  data <- dbGetQuery(db,paste0("
            SELECT
              d.STNAME,
              d.CTYNAME,
              d.STATE,
              d.COUNTY,
              printf('%02d%03d', d.STATE, d.COUNTY) AS FIPS,
              d.AGE,
              k.RACE,
              SUM(d.RESPOP) AS COUNT
            FROM `2020_demographics` AS d
            JOIN imprace_key AS k
              ON k.IMPRACE = d.IMPRACE
            WHERE COUNTY != 0 
              AND d.STNAME == '",state_name,
            "'
            GROUP BY
              d.STNAME,
              d.CTYNAME,
              d.STATE,
              d.COUNTY,
              d.AGE,
              k.RACE
            "))
  age_data <- data |>
    group_by(FIPS, AGE) |>
    summarise(
      COUNT = sum(COUNT),
      .groups = "drop"
    ) |>
    group_by(FIPS) |>
    mutate(
      PROPORTION = COUNT / sum(COUNT)
    ) |>
    ungroup() |>
    select(FIPS, AGE, PROPORTION) |>
    mutate(
      AGE = paste0("Age_", AGE)
    ) |>
    pivot_wider(
      names_from = AGE,
      values_from = PROPORTION,
      values_fill = 0
    )
  race_data <- data |>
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
  
    FROM `2023_education`
  
    WHERE State = '", state_abb, "'
  
    GROUP BY `FIPS.Code`
  "))
  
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
  
    FROM `2023_employment`
  
    WHERE State = '", state_abb, "'
  
    GROUP BY `FIPS_Code`
  "))

  county_election_data_2020 <- dbGetQuery(con, paste0("
  SELECT
    printf('%05d', `county_fips`) AS FIPS,
    total_votes,
    diff,
    `per_point_diff`
    FROM `2020_presidential_results`
    WHERE state_name = '", state_name, "'
    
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
  
  state_margin <- sum(res$diff) / sum(res$total_votes)
  
  county_data <- county_data |>
    mutate(relative_margin = per_point_diff - state_margin)
  return(county_data)
}
