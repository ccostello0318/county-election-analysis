library(tidyverse)
library(readxl)
library(mdsr)
library(DBI)
library(RSQLite)

# Hard coded 2012-2024 Presidential Results
national_presidential_margins <- tibble(
  year = c(2012, 2016, 2020, 2024),
  national_margin = c(-.0386, -.0210, -.0446, .0148)
)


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
  
  
  # National Shifts
  elections <- add_presidential_shift_predictors(elections, national_presidential_margins)
  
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
      # ADAMS
      index <- which(data$county_fips == "18001")
      data$total[index] <- 9495 + 3399 + 749
      data$diff[index] <- 9495 - 3399
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # ALLEN
      index <- which(data$county_fips == "18003")
      data$total[index] <- 84139 + 67803 + 6153
      data$diff[index] <- 84139 - 67803
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # BARTHOLOMEW
      index <- which(data$county_fips == "18005")
      data$total[index] <- 20406 + 12549 + 1922
      data$diff[index] <- 20406 - 12549
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # BENTON
      index <- which(data$county_fips == "18007")
      data$total[index] <- 2654 + 1036 + 264
      data$diff[index] <- 2654 - 1036
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # BLACKFORD
      index <- which(data$county_fips == "18009")
      data$total[index] <- 3019 + 1358 + 535
      data$diff[index] <- 3019 - 1358
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # BOONE
      index <- which(data$county_fips == "18011")
      data$total[index] <- 20832 + 16170 + 2106
      data$diff[index] <- 20832 - 16170
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # BROWN
      index <- which(data$county_fips == "18013")
      data$total[index] <- 4917 + 2936 + 1003
      data$diff[index] <- 4917 - 2936
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # CARROLL
      index <- which(data$county_fips == "18015")
      data$total[index] <- 6176 + 2373 + 654
      data$diff[index] <- 6176 - 2373
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # CASS
      index <- which(data$county_fips == "18017")
      data$total[index] <- 8976 + 4253 + 921
      data$diff[index] <- 8976 - 4253
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # CLARK
      index <- which(data$county_fips == "18019")
      data$total[index] <- 31970 + 23830 + 1926
      data$diff[index] <- 31970 - 23830
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # CLAY
      index <- which(data$county_fips == "18021")
      data$total[index] <- 8261 + 2679 + 698
      data$diff[index] <- 8261 - 2679
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # CLINTON
      index <- which(data$county_fips == "18023")
      data$total[index] <- 7489 + 3585 + 875
      data$diff[index] <- 7489 - 3585
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # CRAWFORD
      index <- which(data$county_fips == "18025")
      data$total[index] <- 3235 + 1493 + 204
      data$diff[index] <- 3235 - 1493
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # DAVIESS
      index <- which(data$county_fips == "18027")
      data$total[index] <- 7691 + 2343 + 944
      data$diff[index] <- 7691 - 2343
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # DEARBORN
      index <- which(data$county_fips == "18029")
      data$total[index] <- 20222 + 5431 + 809
      data$diff[index] <- 20222 - 5431
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # DECATUR
      index <- which(data$county_fips == "18031")
      data$total[index] <- 8243 + 2563 + 829
      data$diff[index] <- 8243 - 2563
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # DEKALB
      index <- which(data$county_fips == "18033")
      data$total[index] <- 13100 + 5277 + 1159
      data$diff[index] <- 13100 - 5277
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # DELAWARE
      index <- which(data$county_fips == "18035")
      data$total[index] <- 22026 + 20177 + 1968
      data$diff[index] <- 22026 - 20177
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # DUBOIS
      index <- which(data$county_fips == "18037")
      data$total[index] <- 11950 + 6905 + 1723
      data$diff[index] <- 11950 - 6905
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # ELKHART
      index <- which(data$county_fips == "18039")
      data$total[index] <- 43571 + 23559 + 2648
      data$diff[index] <- 43571 - 23559
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # FAYETTE
      index <- which(data$county_fips == "18041")
      data$total[index] <- 6714 + 2201 + 468
      data$diff[index] <- 6714 - 2201
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # FLOYD
      index <- which(data$county_fips == "18043")
      data$total[index] <- 22642 + 17420 + 968
      data$diff[index] <- 22642 - 17420
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # FOUNTAIN
      index <- which(data$county_fips == "18045")
      data$total[index] <- 5664 + 1704 + 570
      data$diff[index] <- 5664 - 1704
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # FRANKLIN
      index <- which(data$county_fips == "18047")
      data$total[index] <- 8763 + 2157 + 404
      data$diff[index] <- 8763 - 2157
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # FULTON
      index <- which(data$county_fips == "18049")
      data$total[index] <- 5673 + 2358 + 798
      data$diff[index] <- 5673 - 2358
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # GIBSON
      index <- which(data$county_fips == "18051")
      data$total[index] <- 11073 + 3985 + 607
      data$diff[index] <- 11073 - 3985
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # GRANT
      index <- which(data$county_fips == "18053")
      data$total[index] <- 15694 + 7395 + 1604
      data$diff[index] <- 15694 - 7395
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # GREENE
      index <- which(data$county_fips == "18055")
      data$total[index] <- 9530 + 3589 + 933
      data$diff[index] <- 9530 - 3589
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # HAMILTON
      index <- which(data$county_fips == "18057")
      data$total[index] <- 100223 + 89605 + 6031
      data$diff[index] <- 100223 - 89605
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # HANCOCK
      index <- which(data$county_fips == "18059")
      data$total[index] <- 26136 + 14775 + 3127
      data$diff[index] <- 26136 - 14775
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # HARRISON
      index <- which(data$county_fips == "18061")
      data$total[index] <- 13785 + 5780 + 632
      data$diff[index] <- 13785 - 5780
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # HENDRICKS
      index <- which(data$county_fips == "18063")
      data$total[index] <- 45136 + 31290 + 4103
      data$diff[index] <- 45136 - 31290
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # HENRY
      index <- which(data$county_fips == "18065")
      data$total[index] <- 13004 + 6331 + 1269
      data$diff[index] <- 13004 - 6331
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # HOWARD
      index <- which(data$county_fips == "18067")
      data$total[index] <- 23030 + 13173 + 2390
      data$diff[index] <- 23030 - 13173
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # HUNTINGTON
      index <- which(data$county_fips == "18069")
      data$total[index] <- 11348 + 4624 + 1177
      data$diff[index] <- 11348 - 4624
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # JACKSON
      index <- which(data$county_fips == "18071")
      data$total[index] <- 12760 + 4788 + 1020
      data$diff[index] <- 12760 - 4788
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # JASPER
      index <- which(data$county_fips == "18073")
      data$total[index] <- 10484 + 3724 + 708
      data$diff[index] <- 10484 - 3724
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # JAY
      index <- which(data$county_fips == "18075")
      data$total[index] <- 5262 + 1943 + 553
      data$diff[index] <- 5262 - 1943
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # JEFFERSON
      index <- which(data$county_fips == "18077")
      data$total[index] <- 8444 + 4799 + 495
      data$diff[index] <- 8444 - 4799
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # JENNINGS
      index <- which(data$county_fips == "18079")
      data$total[index] <- 8069 + 2810 + 788
      data$diff[index] <- 8069 - 2810
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # JOHNSON
      index <- which(data$county_fips == "18081")
      data$total[index] <- 47249 + 25361 + 4341
      data$diff[index] <- 47249 - 25361
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # KNOX
      index <- which(data$county_fips == "18083")
      data$total[index] <- 9880 + 3813 + 658
      data$diff[index] <- 9880 - 3813
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # KOSCIUSKO
      index <- which(data$county_fips == "18085")
      data$total[index] <- 23059 + 8024 + 2544
      data$diff[index] <- 23059 - 8024
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # LAGRANGE
      index <- which(data$county_fips == "18087")
      data$total[index] <- 7143 + 2304 + 510
      data$diff[index] <- 7143 - 2304
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # LAKE
      index <- which(data$county_fips == "18089")
      data$total[index] <- 88280 + 107417 + 4129
      data$diff[index] <- 88280 - 107417
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # LAPORTE
      index <- which(data$county_fips == "18091")
      data$total[index] <- 23534 + 19850 + 1785
      data$diff[index] <- 23534 - 19850
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # LAWRENCE
      index <- which(data$county_fips == "18093")
      data$total[index] <- 13626 + 5234 + 1509
      data$diff[index] <- 13626 - 5234
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # MADISON
      index <- which(data$county_fips == "18095")
      data$total[index] <- 31023 + 21266 + 3234
      data$diff[index] <- 31023 - 21266
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # MARION
      index <- which(data$county_fips == "18097")
      data$total[index] <- 118511 + 222440 + 12311
      data$diff[index] <- 118511 - 222440
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # MARSHALL
      index <- which(data$county_fips == "18099")
      data$total[index] <- 12298 + 5543 + 1120
      data$diff[index] <- 12298 - 5543
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # MARTIN
      index <- which(data$county_fips == "18101")
      data$total[index] <- 2787 + 1305 + 799
      data$diff[index] <- 2787 - 1305
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # MIAMI
      index <- which(data$county_fips == "18103")
      data$total[index] <- 8834 + 3647 + 965
      data$diff[index] <- 8834 - 3647
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # MONROE
      index <- which(data$county_fips == "18105")
      data$total[index] <- 19961 + 36675 + 1945
      data$diff[index] <- 19961 - 36675
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # MONTGOMERY
      index <- which(data$county_fips == "18107")
      data$total[index] <- 10742 + 4441 + 1348
      data$diff[index] <- 10742 - 4441
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # MORGAN
      index <- which(data$county_fips == "18109")
      data$total[index] <- 22915 + 8159 + 3033
      data$diff[index] <- 22915 - 8159
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # NEWTON
      index <- which(data$county_fips == "18111")
      data$total[index] <- 4625 + 1607 + 308
      data$diff[index] <- 4625 - 1607
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # NOBLE
      index <- which(data$county_fips == "18113")
      data$total[index] <- 12365 + 4665 + 1227
      data$diff[index] <- 12365 - 4665
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # OHIO
      index <- which(data$county_fips == "18115")
      data$total[index] <- 2215 + 720 + 89
      data$diff[index] <- 2215 - 720
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # ORANGE
      index <- which(data$county_fips == "18117")
      data$total[index] <- 5504 + 2289 + 478
      data$diff[index] <- 5504 - 2289
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # OWEN
      index <- which(data$county_fips == "18119")
      data$total[index] <- 6191 + 2397 + 956
      data$diff[index] <- 6191 - 2397
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # PARKE
      index <- which(data$county_fips == "18121")
      data$total[index] <- 4503 + 1478 + 361
      data$diff[index] <- 4503 - 1478
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # PERRY
      index <- which(data$county_fips == "18123")
      data$total[index] <- 4870 + 3085 + 253
      data$diff[index] <- 4870 - 3085
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # PIKE
      index <- which(data$county_fips == "18125")
      data$total[index] <- 4009 + 1402 + 305
      data$diff[index] <- 4009 - 1402
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # PORTER
      index <- which(data$county_fips == "18127")
      data$total[index] <- 44035 + 38764 + 2397
      data$diff[index] <- 44035 - 38764
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # POSEY
      index <- which(data$county_fips == "18129")
      data$total[index] <- 8875 + 3667 + 382
      data$diff[index] <- 8875 - 3667
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # PULASKI
      index <- which(data$county_fips == "18131")
      data$total[index] <- 3622 + 1408 + 480
      data$diff[index] <- 3622 - 1408
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # PUTNAM
      index <- which(data$county_fips == "18133")
      data$total[index] <- 10675 + 4138 + 1373
      data$diff[index] <- 10675 - 4138
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # RANDOLPH
      index <- which(data$county_fips == "18135")
      data$total[index] <- 6821 + 2667 + 573
      data$diff[index] <- 6821 - 2667
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # RIPLEY
      index <- which(data$county_fips == "18137")
      data$total[index] <- 10741 + 2927 + 649
      data$diff[index] <- 10741 - 2927
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # RUSH
      index <- which(data$county_fips == "18139")
      data$total[index] <- 4933 + 1912 + 533
      data$diff[index] <- 4933 - 1912
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # SCOTT
      index <- which(data$county_fips == "18143")
      data$total[index] <- 5627 + 3928 + 345
      data$diff[index] <- 5627 - 3928
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # SHELBY
      index <- which(data$county_fips == "18145")
      data$total[index] <- 12160 + 5236 + 1527
      data$diff[index] <- 12160 - 5236
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # SPENCER
      index <- which(data$county_fips == "18147")
      data$total[index] <- 6691 + 2979 + 380
      data$diff[index] <- 6691 - 2979
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # ST. JOSEPH
      index <- which(data$county_fips == "18141")
      data$total[index] <- 52056 + 54911 + 3376
      data$diff[index] <- 52056 - 54911
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # STARKE
      index <- which(data$county_fips == "18149")
      data$total[index] <- 6426 + 2557 + 834
      data$diff[index] <- 6426 - 2557
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # STEUBEN
      index <- which(data$county_fips == "18151")
      data$total[index] <- 10382 + 4583 + 714
      data$diff[index] <- 10382 - 4583
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # SULLIVAN
      index <- which(data$county_fips == "18153")
      data$total[index] <- 5657 + 2284 + 496
      data$diff[index] <- 5657 - 2284
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # SWITZERLAND
      index <- which(data$county_fips == "18155")
      data$total[index] <- 3020 + 1020 + 135
      data$diff[index] <- 3020 - 1020
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # TIPPECANOE
      index <- which(data$county_fips == "18157")
      data$total[index] <- 29053 + 31748 + 3079
      data$diff[index] <- 29053 - 31748
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # TIPTON
      index <- which(data$county_fips == "18159")
      data$total[index] <- 5103 + 2048 + 550
      data$diff[index] <- 5103 - 2048
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # UNION
      index <- which(data$county_fips == "18161")
      data$total[index] <- 2535 + 771 + 134
      data$diff[index] <- 2535 - 771
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # VANDERBURGH
      index <- which(data$county_fips == "18163")
      data$total[index] <- 40270 + 31408 + 1756
      data$diff[index] <- 40270 - 31408
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # VERMILLION
      index <- which(data$county_fips == "18165")
      data$total[index] <- 4382 + 2052 + 495
      data$diff[index] <- 4382 - 2052
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # VIGO
      index <- which(data$county_fips == "18167")
      data$total[index] <- 21814 + 17076 + 1664
      data$diff[index] <- 21814 - 17076
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # WABASH
      index <- which(data$county_fips == "18169")
      data$total[index] <- 9158 + 3384 + 941
      data$diff[index] <- 9158 - 3384
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # WARREN
      index <- which(data$county_fips == "18171")
      data$total[index] <- 3045 + 1011 + 290
      data$diff[index] <- 3045 - 1011
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # WARRICK
      index <- which(data$county_fips == "18173")
      data$total[index] <- 19986 + 10917 + 875
      data$diff[index] <- 19986 - 10917
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # WASHINGTON
      index <- which(data$county_fips == "18175")
      data$total[index] <- 8613 + 3264 + 681
      data$diff[index] <- 8613 - 3264
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # WAYNE
      index <- which(data$county_fips == "18177")
      data$total[index] <- 15907 + 9320 + 1248
      data$diff[index] <- 15907 - 9320
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # WELLS
      index <- which(data$county_fips == "18179")
      data$total[index] <- 9977 + 2984 + 879
      data$diff[index] <- 9977 - 2984
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # WHITE
      index <- which(data$county_fips == "18181")
      data$total[index] <- 6947 + 3169 + 810
      data$diff[index] <- 6947 - 3169
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # WHITLEY
      index <- which(data$county_fips == "18183")
      data$total[index] <- 11550 + 4316 + 1294
      data$diff[index] <- 11550 - 4316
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
      
      # MERCER COUNTY NJ SEN
      index <- which(data$county_fips == "34021")
      
      data$total[index] <- 156524
      data$diff[index] <- -58753
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # VERMONT SEN
      index <- which(data$county_fips == "50001")
      
      data$total[index] <- 14407 + 7038 + 906
      data$diff[index] <- 7038 - 14407
      data$margin[index] <- data$diff[index] / data$total[index]

      index <- which(data$county_fips == "50003")
      
      data$total[index] <- 11831 + 6597 + 1809
      data$diff[index] <- 6597 - 11831
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # CALEDONIA
      index <- which(data$county_fips == "50005")
      
      data$total[index] <- 8853 + 6556 + 964
      data$diff[index] <- 6556 - 8853
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # CHITTENDEN
      index <- which(data$county_fips == "50007")
      
      data$total[index] <- 70006 + 21966 + 3567
      data$diff[index] <- 21966 - 70006
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # ESSEX
      index <- which(data$county_fips == "50009")
      
      data$total[index] <- 1442 + 1677 + 233
      data$diff[index] <- 1677 - 1442
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # FRANKLIN
      index <- which(data$county_fips == "50011")
      
      data$total[index] <- 13282 + 12021 + 1123
      data$diff[index] <- 12021 - 13282
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # GRAND ISLE
      index <- which(data$county_fips == "50013")
      
      data$total[index] <- 2847 + 1910 + 178
      data$diff[index] <- 1910 - 2847
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # LAMOILLE
      index <- which(data$county_fips == "50015")
      
      data$total[index] <- 9444 + 4465 + 696
      data$diff[index] <- 4465 - 9444
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # ORANGE
      index <- which(data$county_fips == "50017")
      
      data$total[index] <- 10126 + 6481 + 855
      data$diff[index] <- 6481 - 10126
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # ORLEANS
      index <- which(data$county_fips == "50019")
      
      data$total[index] <- 7182 + 6619 + 674
      data$diff[index] <- 6619 - 7182
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # RUTLAND
      index <- which(data$county_fips == "50021")
      
      data$total[index] <- 16838 + 15040 + 1753
      data$diff[index] <- 15040 - 16838
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # WASHINGTON
      index <- which(data$county_fips == "50023")
      
      data$total[index] <- 23979 + 9401 + 1470
      data$diff[index] <- 9401 - 23979
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # WINDHAM
      index <- which(data$county_fips == "50025")
      
      data$total[index] <- 17585 + 6282 + 1461
      data$diff[index] <- 6282 - 17585
      data$margin[index] <- data$diff[index] / data$total[index]
      
      # WINDSOR
      index <- which(data$county_fips == "50027")
      
      data$total[index] <- 21607 + 10459 + 1623
      data$diff[index] <- 10459 - 21607
      data$margin[index] <- data$diff[index] / data$total[index]
      
      #
      # Arizona Sen
      
      # Graham County
      index <- which(data$county_fips == "04009")
      
      data$total[index] <- 14993
      data$diff[index] <- 6150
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
                            offices = c("US PRESIDENT", "US SENATE", "GOVERNOR"),
                            remove_three_maj_cand_elections = TRUE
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
      previous_cycle_relative_state_shift,
      previous_cycle_relative_national_shift,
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
      previous_statewide_presidential_margin = previous_statewide_presidential_margin * 100,
      previous_cycle_relative_state_shift =
        previous_cycle_relative_state_shift * 100,
      previous_cycle_relative_national_shift =
        previous_cycle_relative_national_shift * 100
    )
  }
  
  # Whenever a third party candidate recieves 8+ percentage points of the vote
  if (remove_three_maj_cand_elections == TRUE) {
    excluded_elections <- tibble::tribble(
      ~state_name,    ~office,      ~year,
      "Indiana",      "GOVERNOR",    2020,
      "Alaska",       "GOVERNOR",    2022,
      "Idaho",        "GOVERNOR",    2022,
      "Indiana",      "GOVERNOR",    2022,
      "Oregon",       "GOVERNOR",    2022,
      "Utah",         "GOVERNOR",    2024,
      "Indiana",      "US SENATE",  2020,
      "Georgia",      "US SENATE",  2020,
      "Louisiana",    "US SENATE",  2020,
      "Idaho",        "US SENATE",  2022,
      "Louisiana",    "US SENATE",  2022,
      "North Dakota", "US SENATE",  2022,
      "Maine",        "US SENATE",  2024
    )
    
    results <- results |>
      dplyr::anti_join(
        excluded_elections,
        by = c("state_name", "office", "year")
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

add_presidential_shift_predictors <- function(
    election_data,
    national_presidential_margins
) {
  
  # Extract presidential results from the existing list
  presidential_data <- purrr::imap_dfr(
    election_data,
    function(data, election_name) {
      
      if (!grepl("US PRESIDENT$", election_name)) {
        return(NULL)
      }
      
      data |>
        mutate(
          year = as.numeric(
            sub(" .*", "", election_name)
          )
        ) |>
        select(
          fips,
          year,
          margin,
          state_margin
        )
    }
  )
  
  presidential_years <- sort(unique(presidential_data$year))
  
  # Add historical shifts to each election
  purrr::imap(
    election_data,
    function(data, election_name) {
      
      target_year <- as.numeric(
        sub(" .*", "", election_name)
      )
      
      # Find the two most recent presidential elections
      # that occurred before the target election
      past_years <- presidential_years[
        presidential_years < target_year
      ]
      
      if (length(past_years) < 2) {
        data$previous_cycle_relative_state_shift <- NA_real_
        data$previous_cycle_relative_national_shift <- NA_real_
        return(data)
      }
      
      years_used <- tail(past_years, 2)
      earlier_year <- years_used[1]
      later_year <- years_used[2]
      
      # County and state margins in the earlier election
      earlier <- presidential_data |>
        filter(year == earlier_year) |>
        select(
          fips,
          margin_earlier = margin,
          state_margin_earlier = state_margin
        )
      
      # County and state margins in the later election
      later <- presidential_data |>
        filter(year == later_year) |>
        select(
          fips,
          margin_later = margin,
          state_margin_later = state_margin
        )
      
      # Get national margins for the same two elections
      national <- national_presidential_margins |>
        filter(year %in% years_used) |>
        select(year, national_margin)
      
      national_earlier <- national |>
        filter(year == earlier_year) |>
        pull(national_margin)
      
      national_later <- national |>
        filter(year == later_year) |>
        pull(national_margin)
      
      # Calculate county-level relative shifts
      shifts <- inner_join(
        earlier,
        later,
        by = "fips"
      ) |>
        mutate(
          previous_cycle_relative_state_shift =
            (margin_later - margin_earlier) -
            (state_margin_later - state_margin_earlier),
          
          previous_cycle_relative_national_shift =
            if (
              length(national_earlier) == 1 &&
              length(national_later) == 1 &&
              !is.na(national_earlier) &&
              !is.na(national_later)
            ) {
              (margin_later - margin_earlier) -
                (national_later - national_earlier)
            } else {
              NA_real_
            }
        ) |>
        select(
          fips,
          previous_cycle_relative_state_shift,
          previous_cycle_relative_national_shift
        )
      
      data |>
        select(
          -any_of(c(
            "previous_cycle_relative_state_shift",
            "previous_cycle_relative_national_shift"
          ))
        ) |>
        left_join(shifts, by = "fips")
    }
  )
}



audit_election_data <- function(
    county_data,
    audit_file = "election_audit.csv"
) {
  
  # Normalize FIPS codes
  normalize_fips <- function(x) {
    x <- trimws(as.character(x))
    sprintf("%05d", as.integer(as.numeric(x)))
  }
  
  # Create a unique key for each election result
  make_key <- function(data) {
    paste(
      data$year,
      toupper(trimws(data$office)),
      normalize_fips(data$fips),
      sep = "|"
    )
  }
  
  # Ask for Y/N
  ask_yes_no <- function(prompt) {
    repeat {
      answer <- toupper(trimws(readline(prompt)))
      
      if (answer %in% c("Y", "N")) {
        return(answer)
      }
      
      cat("Please enter Y or N.\n")
    }
  }
  
  # Ask for a valid number
  ask_number <- function(prompt) {
    repeat {
      answer <- trimws(readline(prompt))
      value <- suppressWarnings(as.numeric(answer))
      
      if (length(value) == 1 && is.finite(value)) {
        return(value)
      }
      
      cat("Please enter a valid number.\n")
    }
  }
  
  # Required columns
  required <- c(
    "state_name", "county_name", "fips",
    "year", "office", "total", "diff"
  )
  
  if (!all(required %in% names(county_data))) {
    stop("county_data is missing required columns.")
  }
  
  # Prepare the initial audit data
  audit_data <- county_data[, required]
  
  audit_data$fips <- normalize_fips(audit_data$fips)
  audit_data$validated <- FALSE
  audit_data$corrected <- NA
  
  # Check for duplicate election/county combinations
  if (anyDuplicated(make_key(audit_data))) {
    stop("Duplicate year/office/FIPS combinations found.")
  }
  
  # Load an existing audit file and preserve previous progress
  if (file.exists(audit_file)) {
    
    old_audit <- read.csv(
      audit_file,
      colClasses = c(fips = "character"),
      stringsAsFactors = FALSE
    )
    
    old_audit$fips <- normalize_fips(old_audit$fips)
    
    old_keys <- make_key(old_audit)
    new_keys <- make_key(audit_data)
    
    matches <- match(new_keys, old_keys)
    
    existing <- !is.na(matches)
    
    # Preserve previously validated results
    validated_matches <- existing &
      !is.na(old_audit$validated[matches]) &
      old_audit$validated[matches]
    
    audit_data$validated[validated_matches] <-
      old_audit$validated[matches[validated_matches]]
    
    audit_data$corrected[validated_matches] <-
      old_audit$corrected[matches[validated_matches]]
    
    audit_data$total[validated_matches] <-
      old_audit$total[matches[validated_matches]]
    
    audit_data$diff[validated_matches] <-
      old_audit$diff[matches[validated_matches]]
    
    cat(
      sum(audit_data$validated),
      "previously validated results recovered.\n"
    )
    
  }
  
  # Save initial/recovered audit data
  write.csv(
    audit_data,
    audit_file,
    row.names = FALSE,
    na = ""
  )
  
  # Sort in requested order
  review_order <- order(
    audit_data$year,
    audit_data$office,
    audit_data$state_name,
    audit_data$county_name,
    na.last = TRUE
  )
  
  # Review each unvalidated result
  for (i in review_order) {
    
    if (isTRUE(audit_data$validated[i])) {
      next
    }
    
    cat("\n")
    cat("==================================================\n")
    cat(
      "Election:", audit_data$year[i],
      audit_data$office[i], "\n"
    )
    cat("State:", audit_data$state_name[i], "\n")
    cat("County:", audit_data$county_name[i], "\n")
    cat("FIPS:", audit_data$fips[i], "\n")
    cat("--------------------------------------------------\n")
    cat("Total:", audit_data$total[i], "\n")
    cat("Diff (Republican - Democrat):", audit_data$diff[i], "\n")
    cat("Margin:", audit_data$diff[i] / audit_data$total[i], "\n")
    cat("==================================================\n")
    
    accurate <- ask_yes_no(
      "Is this election result accurate? (Y/N): "
    )
    
    if (accurate == "Y") {
      
      audit_data$corrected[i] <- FALSE
      
    } else {
      
      repeat {
        
        cat("\nEnter the corrected result:\n")
        
        revised_total <- ask_number("Revised total: ")
        revised_diff <- ask_number(
          "Revised diff (Republican - Democrat): "
        )
        
        if (revised_total <= 0) {
          cat("Total must be greater than zero.\n")
          next
        }
        
        revised_margin <- revised_diff / revised_total
        
        cat("\nProposed correction:\n")
        cat("Total:", revised_total, "\n")
        cat("Diff:", revised_diff, "\n")
        cat("Margin:", revised_margin, "\n")
        
        confirmed <- ask_yes_no(
          "Confirm these revised values? (Y/N): "
        )
        
        if (confirmed == "Y") {
          break
        }
        
        cat("Please enter the correction again.\n")
      }
      
      audit_data$total[i] <- revised_total
      audit_data$diff[i] <- revised_diff
      audit_data$corrected[i] <- TRUE
    }
    
    # Mark as validated only after confirmation
    audit_data$validated[i] <- TRUE
    
    # Save immediately after every validated result
    write.csv(
      audit_data,
      audit_file,
      row.names = FALSE,
      na = ""
    )
    
    cat("VALIDATED and saved to CSV.\n")
  }
  
  cat("\nAudit complete.\n")
  cat("Total validated:", sum(audit_data$validated), "\n")
  cat("Total corrected:", sum(audit_data$corrected %in% TRUE), "\n")
  cat("Audit file:", normalizePath(audit_file), "\n")
  
  # Apply confirmed results back to the original data frame
  original_keys <- make_key(county_data)
  audit_keys <- make_key(audit_data)
  
  matches <- match(original_keys, audit_keys)
  
  valid_matches <- !is.na(matches) &
    audit_data$validated[matches]
  
  county_data$total[valid_matches] <-
    audit_data$total[matches[valid_matches]]
  
  county_data$diff[valid_matches] <-
    audit_data$diff[matches[valid_matches]]
  
  county_data$margin[valid_matches] <-
    county_data$diff[valid_matches] /
    county_data$total[valid_matches]
  
  invisible(list(
    data = county_data,
    audit = audit_data,
    audit_file = audit_file
  ))
}


generate_election_fixes <- function(
    audit_file = "election_audit.csv",
    output_file = "election_data_fixes.txt"
) {
  
  audit_data <- read.csv(
    audit_file,
    colClasses = c(fips = "character"),
    stringsAsFactors = FALSE
  )
  
  # Only generate code for validated corrections
  corrections <- audit_data[
    !is.na(audit_data$validated) &
      audit_data$validated &
      !is.na(audit_data$corrected) &
      audit_data$corrected,
  ]
  
  if (nrow(corrections) == 0) {
    writeLines(
      "# No validated corrections found.",
      output_file
    )
    
    cat("No corrections found.\n")
    return(invisible(NULL))
  }
  
  # Generate code
  code <- character(0)
  
  for (i in seq_len(nrow(corrections))) {
    
    row <- corrections[i, ]
    
    election_year <- as.character(row$year)
    office <- as.character(row$office)
    state <- as.character(row$state_name)
    county <- as.character(row$county_name)
    fips <- row$fips
    
    fix <- c(
      sprintf(
        'if (election_year == "%s" & office == "%s") {',
        election_year,
        office
      ),
      sprintf("  # %s COUNTY, %s", county, state),
      sprintf(
        '  index <- which(data$fips == "%s")',
        fips
      ),
      sprintf(
        "  data$total[index] <- %s",
        format(row$total, scientific = FALSE, trim = TRUE)
      ),
      sprintf(
        "  data$diff[index] <- %s",
        format(row$diff, scientific = FALSE, trim = TRUE)
      ),
      "  data$margin[index] <- data$diff[index] / data$total[index]",
      "}",
      ""
    )
    
    code <- c(code, fix)
  }
  
  writeLines(code, output_file)
  
  cat(
    nrow(corrections),
    "corrections written to:",
    normalizePath(output_file),
    "\n"
  )
  
  invisible(corrections)
}


