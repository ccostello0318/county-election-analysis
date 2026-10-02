train_model <- function(formula, data) {
  lmodel <- lm(formula, data = data)
  
  summary(lmodel)
  
  res <- residuals(lmodel)
  fit <- fitted(lmodel)
  
  plot(res ~ fit)
  
  qqnorm(res)
  qqline(res)
  
  return(list(
    model = lmodel,
    mean_res = mean(res),
    sd_res = sd(res),
    skew_res = e1071::skewness(res)
  ))  
}