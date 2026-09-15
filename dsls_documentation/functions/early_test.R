library(tidyverse)
library(readxl)
library(mdsr)
library(DBI)
library(RSQLite)


countydemographics <- read_csv("data/MARC2020-County-US.csv", n_max = 5)



countyresults2024 <- read_xlsx("data/2020_US_County_Level_Presidential_Results.csv")


con <- dbConnect(RSQLite::SQLite(), dbname = "us_county_information.db")

dbWriteTable(con, "2020_demographics", read.csv("data/MARC2020-County-US.csv"))
dbWriteTable(con, "imprace_key", imprace_key, overwrite = TRUE)
dbWriteTable(con, "2023_education", read.csv("data/Education2023.csv"), overwrite = TRUE)
dbWriteTable(con, "2023_employment", read.csv("data/Unemployment2023.csv"), overwrite = TRUE)
dbListTables(con)

results <- dbGetQuery(con, "
  SELECT d.STNAME, d.CTYNAME, d.AGE, k.RACE,
    SUM(d.RESPOP) AS 'COUNT',
    SUM(d.RESPOP) * 1.0 / SUM(SUM(d.RESPOP)) OVER () AS PROPORTION
  FROM '2020_demographics' AS d
  JOIN imprace_key AS k
    ON k.IMPRACE = d.IMPRACE
  WHERE d.STNAME IS 'New York' AND d.CTYNAME IS 'Nassau County'
  GROUP BY k.RACE, d.AGE
  ORDER BY PROPORTION DESC
                      ")
results |> ggplot(aes(x = AGE, y = PROPORTION, color = RACE)) + geom_line()

race_order <- c(
  "American Indian/Alaskan Native",
  "Asian",
  "Black",
  "Mixed",
  "Pacific Islander",
  "White"
)

# Create the wave
wave <- results |>
  mutate(
    RACE = factor(RACE, levels = race_order)
  ) |>
  arrange(RACE, AGE) |>
  mutate(
    POSITION = row_number()
  )

# Plot the wave
wave |>
  ggplot(aes(x = POSITION, y = PROPORTION, color = RACE)) +
  geom_line() +
  labs(
    x = "Race/Age Position",
    y = "Proportion",
    title = "Nassau County Demographic Wave"
  )

























# ------------
results <- dbGetQuery(con, "
  SELECT d.STNAME, d.CTYNAME, k.RACE,
    SUM(d.RESPOP) AS 'COUNT',
    SUM(d.RESPOP) * 1.0 / SUM(SUM(d.RESPOP)) OVER () AS `PROPORTION`,
    
  FROM `2020_demographics` AS d
  JOIN imprace_key AS k
    ON k.IMPRACE = d.IMPRACE
  JOIN `2023_education` AS e
    ON e.`FIPS.Code` = printf('%02d%03d', d.STATE, d.COUNTY)
  WHERE d.COUNTY != 0 AND d.STNAME IS 'New York' AND d.CTYNAME IS 'Broome County'
  GROUP BY k.RACE
  ORDER BY PROPORTION DESC
                      ")

results |> ggplot(aes(x = reorder(RACE, PROPORTION), y = PROPORTION)) +
  geom_col() +
  coord_flip()






# -------------------------


require(stats)

ny_data_scaled <- scale(pa_data[, -1])
clusters <- kmeans(ny_data_scaled[,], centers = 3)

df <- data.frame(
  x = seq(1, ncol(ny_data_scaled)), 
  c1 = clusters$centers[1, ],
  c2 = clusters$centers[2, ],
  c3 = clusters$centers[3, ]
)
df[1:101, ] |> ggplot(aes(x = x)) +
  geom_line(aes(y = c1), color = "blue") +
  geom_line(aes(y = c2), color = "red") +
  geom_line(aes(y = c3), color = "green")

df[102:107, ] |> ggplot(aes(x = x)) +
  geom_line(aes(y = c1), color = "blue") +
  geom_line(aes(y = c2), color = "red") +
  geom_line(aes(y = c3), color = "green")

df[108:111, ] |> ggplot(aes(x = x)) +
  geom_line(aes(y = c1), color = "blue") +
  geom_line(aes(y = c2), color = "red") +
  geom_line(aes(y = c3), color = "green")
df[112, ]
df[113, ]

cluster_map <- data.frame(
  FIPS = pa_data[, 1],
  cluster = factor(clusters$cluster)
)
library(tigris)
library(sf)


ny_counties <- counties(
  state = "PA",
  cb = TRUE,
  year = 2024
)

cluster_map <- data.frame(
  GEOID = as.character(pa_data[[1]]),
  cluster = factor(clusters$cluster)
)

cluster_map$FIPS <- sprintf("%05d", as.integer(cluster_map$GEOID))

ny_counties <- ny_counties |>
  left_join(cluster_map, by = "GEOID")

ggplot(ny_counties) +
  geom_sf(aes(fill = cluster), color = "white", linewidth = 0.2) +
  scale_fill_discrete(name = "Cluster") +
  theme_void()

cluster_profiles <- as.data.frame(clusters$centers)

cluster_profiles$cluster <- 1:nrow(cluster_profiles)

cluster_profiles

createMap <- function(data, state_abb) {
  counties <- counties(
    state = state_abb,
    cb = TRUE,
    year = 2024
  )
  cluster_map <- data.frame(
    GEOID = data$FIPS,
    Age_100 = data$Age_100
  )
  
  cluster_map$GEOID <- sprintf("%05d", as.integer(cluster_map$GEOID))
  
  counties <- counties |>
    left_join(cluster_map, by = "GEOID")
  
  counties |> ggplot(aes(fill = Age_100)) +
    geom_sf(linewidth = 0.2) +
    scale_fill_gradient2(low = "blue", high = "red") +
    theme_void()
}
