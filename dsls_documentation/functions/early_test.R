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

ny_data_scaled <- scale(data[, c(-1, -2, -3, -21, -21, -22, -23)])
clusters <- kmeans(ny_data_scaled[,], centers = 3)

df <- data.frame(
  x = seq(1, ncol(ny_data_scaled)), 
  c1 = clusters$centers[1, ],
  c2 = clusters$centers[2, ],
  c3 = clusters$centers[3, ]
)
df[1:4, ] |> ggplot(aes(x = x)) +
  geom_line(aes(y = c1), color = "blue") +
  geom_line(aes(y = c2), color = "red") +
  geom_line(aes(y = c3), color = "green")

df[5:10, ] |> ggplot(aes(x = x)) +
  geom_line(aes(y = c1), color = "blue") +
  geom_line(aes(y = c2), color = "red") +
  geom_line(aes(y = c3), color = "green")

df[11:15, ] |> ggplot(aes(x = x)) +
  geom_line(aes(y = c1), color = "blue") +
  geom_line(aes(y = c2), color = "red") +
  geom_line(aes(y = c3), color = "green")
df[16, ]
df[17, ]

cluster_map <- data.frame(
  FIPS = res[, 3],
  cluster = factor(clusters$cluster)
)
library(tigris)
library(sf)

states <- res$STNAME |> unique()

county_borders <- do.call(
  rbind,
  lapply(states, function(x) {
    counties(state = x, cb = TRUE, class = "sf")
  })
)

cluster_map <- data.frame(
  GEOID = as.character(res[[3]]),
  cluster = factor(clusters$cluster)
)

cluster_map$FIPS <- sprintf("%05d", as.integer(cluster_map$GEOID))

county_borders <- county_borders |>
  left_join(cluster_map, by = "GEOID")

ggplot(county_borders) +
  geom_sf(aes(fill = cluster), color = "white", linewidth = 0.2) +
  scale_fill_discrete(name = "Cluster") +
  theme_void()

cluster_profiles <- as.data.frame(clusters$centers)

cluster_profiles$cluster <- 1:nrow(cluster_profiles)

cluster_profiles

createMap <- function(data) {
  states <- data$STNAME |> unique()
  county_borders <- do.call(
    rbind,
    lapply(states, function(x) {
      counties(state = x, cb = TRUE, class = "sf")
    })
  )
  cluster_map <- data.frame(
    GEOID = data$FIPS,
    `relative_margin` = data$`relative_margin`
  )
  
  cluster_map$GEOID <- sprintf("%05d", as.integer(cluster_map$GEOID))
  
  county_borders <- county_borders |>
    left_join(cluster_map, by = "GEOID")
  
  county_borders |> ggplot(aes(fill = `relative_margin`)) +
    geom_sf(linewidth = 0.2) +
    scale_fill_gradient2(low = "blue", high = "red") +
    theme_void()
}

res <- res |>
  left_join(cluster_map, by = "FIPS") |>
  select(FIPS, cluster, state_margin, relative_margin)

res |> ggplot(aes(x = state_margin, y = relative_margin)) +
  geom_point() +
  facet_grid (.~ cluster) +
  geom_smooth()

lmodel <- lm(relative_margin ~ state_margin + cluster, data = res)

lmodel <- lm(I(relative_margin + state_margin) ~. - Race_Mixed - Age_0_17 - Education_Less_HS, data = data[, -c(1,2,3,21:23)])

library(mgcv)

fit1 <- lm(
  relative_margin ~
    state_margin +
    Age_18_29 +
    Age_30_64 +
    Race_Black +
    Race_Hispanic +
    Education_HS +
    Education_Some_College +
    Median_Income +
    Unemployment_Rate,
  data = data
)

fit2 <- lm(
  relative_margin ~
    state_margin *
    (
      Age_18_29 +
        Age_30_64 +
        Race_Black +
        Race_Hispanic +
        Education_HS +
        Education_Some_College +
        Median_Income +
        Unemployment_Rate
    ),
  data = data
)

anova(fit1, fit2)


model_string <- "
model {

  # Likelihood
  for (i in 1:N) {

    R[i] ~ dnorm(mu[i], tau)

    mu[i] <- alpha +
             inprod(X[i,], beta[]) +
             gamma * S[i] +
             inprod(X[i,], delta[]) * S[i]
  }

  # Priors
  alpha ~ dnorm(0, 1)
  gamma ~ dnorm(0, 1)

  for (j in 1:P) {
    beta[j] ~ dnorm(0, 1)
    delta[j] ~ dnorm(0, 1)
  }

  sigma ~ dunif(0, 1)
  tau <- pow(sigma, -2)
}
"

demographics <- c(
  "Age_18_29",
  "Age_30_64",
  "Race_Black",
  "Race_Hispanic",
  "Education_HS",
  "Education_Some_College",
  "Median_Income",
  "Unemployment_Rate"
)

X <- as.matrix(data[, demographics, drop = FALSE])

X_new <- as.matrix(data_2024[, demographics, drop = FALSE])
S_new <- data_2024$state_margin

jags_data <- list(
  N = nrow(data),
  P = ncol(X),
  R = data$relative_margin,
  S = data$state_margin,
  X = X,
)

library(runjags)

fit <- run.jags(
  model = model_string,
  data = jags_data,
  n.chains = 2,
  adapt = 1000,
  burnin = 5000,
  sample = 1000,
  thin = 100,
  monitor = c(
    "alpha",
    "gamma",
    "beta",
    "delta",
    "sigma"
  )
)

summary(fit)

samples <- as.mcmc(fit)
samples_matrix <- as.matrix(samples)

n_samples <- nrow(samples_matrix)
n_new <- nrow(data_2024)

mu_new <- matrix(
  NA,
  nrow = n_samples,
  ncol = n_new
)

for (s in 1:n_samples) {
  
  beta_s <- samples_matrix[s, paste0("beta[", 1:ncol(X_new), "]")]
  delta_s <- samples_matrix[s, paste0("delta[", 1:ncol(X_new), "]")]
  alpha_s <- samples_matrix[s, "alpha"]
  gamma_s <- samples_matrix[s, "gamma"]
  
  mu_new[s, ] <-
    alpha_s +
    X_new %*% beta_s +
    gamma_s * S_new +
    (X_new %*% delta_s) * S_new
}

sigma <- samples_matrix[, "sigma"]

R_new <- matrix(
  rnorm(
    n_samples * n_new,
    mean = as.vector(mu_new),
    sd = rep(sigma, n_new)
  ),
  nrow = n_samples,
  ncol = n_new
)

county_margin_new <- R_new +
  matrix(
    rep(S_new, each = n_samples),
    nrow = n_samples
  )

predictions <- data_2024 |>
  select(FIPS, CTYNAME) |>
  mutate(
    predicted_margin = apply(
      county_margin_new,
      2,
      median
    ),
    lower_95 = apply(
      county_margin_new,
      2,
      quantile,
      probs = 0.025
    ),
    upper_95 = apply(
      county_margin_new,
      2,
      quantile,
      probs = 0.975
    ) 
  ) |>
  left_join(select(data_2024, FIPS, per_point_diff), by = "FIPS")

sum((predictions$per_point_diff < predictions$upper_95) & (predictions$per_point_diff > predictions$lower_95)) / n_new

predictions[which(predictions$per_point_diff > predictions$upper_95), 1]

df <- data.frame(
  x = county_margin_new[164, ],
  true_x = data_2024$per_point_diff[164]
)

df |> ggplot(aes(x = x)) +
  geom_histogram() +
  geom_vline(aes(xintercept = true_x), color = "red")
