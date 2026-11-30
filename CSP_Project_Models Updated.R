
#Import Libraries
library(glmnet)
library(rsample)   
library(dplyr)     


beijing   <- read.csv("cleaned_daily_PRSA_Changping.csv", header = TRUE)
san_diego <- read.csv("cleaned_daily_SanDiego.csv",        header = TRUE)

beijing$Date   <- as.Date(beijing$Date)
san_diego$Date <- as.Date(san_diego$Date)

# Quick EDA: PM2.5 distribution by city
pm_data <- data.frame(
  PM2.5 = c(beijing$PM2.5, san_diego$PM2.5),
  City  = c(rep("Changping", nrow(beijing)), rep("San Diego", nrow(san_diego))))
boxplot(PM2.5 ~ City, data = pm_data, main = "Daily PM2.5 by City", ylab = "PM2.5 (ug/m3)")



# Lagged pollutants (day-before values)
#
#   PM2.5_lag1 (yesterday's PM2.5) is included because it is a pollutant
#   and usually the strongest single predictor. We can test pollutants without
#   it if we remove "PM2.5" from lag_vars. Could be wort it

lag_vars <- c("PM2.5", "NO2", "CO", "O3", "O3_max8h")

add_lags <- function(df, vars) {
  df   <- df |> arrange(Date)
  prev <- match(df$Date - 1, df$Date)          # row of the previous calendar day
  for (v in vars) df[[paste0(v, "_lag1")]] <- df[[v]][prev]
  df[complete.cases(df[, paste0(vars, "_lag1")]), ]
}

beijing   <- add_lags(beijing,   lag_vars)
san_diego <- add_lags(san_diego, lag_vars)

# Lags are built before the split, so the first test day (2016-03-01) uses
# 2016-02-29's readings 



# Model formulas (written out explicitly - no "PM2.5 ~ ." so same-day
# pollutants and extra wind columns can't sneak back in)

weather_terms   <- c("TEMP", "PRES", "DEWP", "WSPM", "wd_sin", "wd_cos")
pollutant_terms <- paste0(lag_vars, "_lag1")

f_weather <- reformulate(weather_terms, response = "PM2.5")
f_wp      <- reformulate(c(weather_terms, pollutant_terms), response = "PM2.5")

f_weather
f_wp



# Train-Test Split

beijing_train  <- subset(beijing,   Date <  as.Date("2016-03-01"))
beijing_test   <- subset(beijing,   Date >= as.Date("2016-03-01"))
sandiego_train <- subset(san_diego, Date <  as.Date("2016-03-01"))
sandiego_test  <- subset(san_diego, Date >= as.Date("2016-03-01"))



# Test-set metric helper
#   R2_test   = 1 - SSE/SST on the test year 
#   RMSE_pct  = RMSE / mean(actual PM2.5)

test_metrics <- function(actual, pred, model, city) {
  pred <- as.numeric(pred)
  err  <- actual - pred
  data.frame(
    City     = city,
    Model    = model,
    MSE      = mean(err^2),
    RMSE     = sqrt(mean(err^2)),
    MAE      = mean(abs(err)),
    R2_test  = 1 - sum(err^2) / sum((actual - mean(actual))^2),
    RMSE_pct = sqrt(mean(err^2)) / mean(actual)
  )
}

results <- list()



# Weather-Only Model (MR)

  #Beijing
  beijing.lm_weather <- lm(f_weather, data = beijing_train)
  summary(beijing.lm_weather)

  #San_diego
  SD.lm_weather <- lm(f_weather, data = sandiego_train)
  summary(SD.lm_weather)

  #Plots
  par(mfrow = c(2,2)); plot(beijing.lm_weather)
  par(mfrow = c(2,2)); plot(SD.lm_weather)
  par(mfrow = c(1,1))

  #Test-set metrics
  results$b_lm_w  <- test_metrics(beijing_test$PM2.5,
                                  predict(beijing.lm_weather, newdata = beijing_test),
                                  "LM weather-only", "Changping")
  results$sd_lm_w <- test_metrics(sandiego_test$PM2.5,
                                  predict(SD.lm_weather, newdata = sandiego_test),
                                  "LM weather-only", "San Diego")



# Weather + Lagged-Pollutant Model (MR)

  #Beijing
  beijing.lm_wp <- lm(f_wp, data = beijing_train)
  summary(beijing.lm_wp)

  #San_Diego
  SD.lm_wp <- lm(f_wp, data = sandiego_train)
  summary(SD.lm_wp)

  #Plots
  par(mfrow = c(2,2)); plot(beijing.lm_wp)
  par(mfrow = c(2,2)); plot(SD.lm_wp)
  par(mfrow = c(1,1))

  #Test-set metrics
  results$b_lm_wp  <- test_metrics(beijing_test$PM2.5,
                                   predict(beijing.lm_wp, newdata = beijing_test),
                                   "LM weather + lag pollutants", "Changping")
  results$sd_lm_wp <- test_metrics(sandiego_test$PM2.5,
                                   predict(SD.lm_wp, newdata = sandiego_test),
                                   "LM weather + lag pollutants", "San Diego")



# Lasso - standard (random 10-fold) CV, kept as a baseline
set.seed(571)   # random folds -> fix the seed so results are reproducible

  #Beijing
  beij_xtrain <- model.matrix(f_wp, beijing_train)[, -1]
  beij_ytrain <- beijing_train$PM2.5
  beij_xtest  <- model.matrix(f_wp, beijing_test)[, -1]
  beij_ytest  <- beijing_test$PM2.5

  beij.cv <- cv.glmnet(beij_xtrain, beij_ytrain, alpha = 1)
  plot(beij.cv)
  b_bestlamb.min <- beij.cv$lambda.min
  b_bestlamb.min
  coef(beij.cv, s = "lambda.min")

  beij_pred <- predict(beij.cv, s = b_bestlamb.min, newx = beij_xtest)
  results$b_lasso_rand <- test_metrics(beij_ytest, beij_pred, "LASSO (random CV)", "Changping")

  #San_diego
  SD_xtrain <- model.matrix(f_wp, sandiego_train)[, -1]
  SD_ytrain <- sandiego_train$PM2.5
  SD_xtest  <- model.matrix(f_wp, sandiego_test)[, -1]
  SD_ytest  <- sandiego_test$PM2.5

  SD.cv <- cv.glmnet(SD_xtrain, SD_ytrain, alpha = 1)
  plot(SD.cv)
  SD_bestlamb.min <- SD.cv$lambda.min
  SD_bestlamb.min
  coef(SD.cv, s = "lambda.min")

  SD_pred <- predict(SD.cv, s = SD_bestlamb.min, newx = SD_xtest)
  results$sd_lasso_rand <- test_metrics(SD_ytest, SD_pred, "LASSO (random CV)", "San Diego")



# Lasso with Time-Series (rolling-origin) CV
#
#   Fold design (monthly, expanding window):
#     - train on ALL months up to a cutoff (lookback = Inf)
#     - validate on the NEXT 3 months      (assess_start = 1, assess_stop = 3)
#     - move the cutoff forward 3 months   (step = 3)
#     - first fold already has >= 1 year   (skip = 12) so every fold's
#       training data covers all four seasons


ts_cv_lasso <- function(train, test, formula, city) {

  train <- train |> arrange(Date)
  X <- model.matrix(formula, train)[, -1]
  y <- train$PM2.5
  stopifnot(nrow(X) == nrow(train))          # alignment check

  # lambda grid: glmnet's default path on the full training set
  lambda_grid <- glmnet(X, y, alpha = 1)$lambda

  folds <- sliding_period(train, index = Date, period = "month",
                          lookback = Inf, assess_start = 1, assess_stop = 3,
                          step = 3, skip = 12, complete = TRUE)

  fold_RMSE <- matrix(NA, nrow = nrow(folds), ncol = length(lambda_grid))

  for (i in seq_len(nrow(folds))) {
    split_i   <- folds$splits[[i]]
    train_idx <- split_i$in_id                 # analysis rows (positions in `train`)
    valid_idx <- complement(split_i)           # assessment rows

    fit  <- glmnet(X[train_idx, , drop = FALSE], y[train_idx],
                   alpha = 1, lambda = lambda_grid)
    pred <- predict(fit, newx = X[valid_idx, , drop = FALSE], s = lambda_grid)

    fold_RMSE[i, ] <- sqrt(colMeans((pred - y[valid_idx])^2))
  }

  mean_RMSE <- colMeans(fold_RMSE)
  se_RMSE   <- apply(fold_RMSE, 2, sd) / sqrt(nrow(folds))
  best_idx  <- which.min(mean_RMSE)
  best_lambda_cv <- lambda_grid[best_idx]

  # 1-SE rule: largest lambda whose CV RMSE is within 1 SE of the minimum
  lambda_1se <- max(lambda_grid[mean_RMSE <= mean_RMSE[best_idx] + se_RMSE[best_idx]])

  # Plot
  plot(log(lambda_grid), mean_RMSE, type = "b", pch = 20,
       xlab = "log(Lambda)", ylab = "Mean Rolling CV RMSE",
       main = paste("Rolling CV for", city, "LASSO"))
  abline(v = log(best_lambda_cv), col = "red",  lty = 2)
  abline(v = log(lambda_1se),     col = "blue", lty = 3)
  legend("topleft", c("lambda.min", "lambda.1se"),
         col = c("red", "blue"), lty = c(2, 3), bty = "n")

  # Refit on ALL training data, predict the test year
  final_fit <- glmnet(X, y, alpha = 1, lambda = lambda_grid)
  X_test    <- model.matrix(formula, test)[, -1]
  pred_test <- predict(final_fit, newx = X_test, s = best_lambda_cv)

  list(n_folds     = nrow(folds),
       fold_dates  = data.frame(
                       train_end   = sapply(folds$splits, function(s) as.character(max(analysis(s)$Date))),
                       valid_start = sapply(folds$splits, function(s) as.character(min(assessment(s)$Date))),
                       valid_end   = sapply(folds$splits, function(s) as.character(max(assessment(s)$Date)))),
       best_lambda = best_lambda_cv,
       lambda_1se  = lambda_1se,
       coefs       = coef(final_fit, s = best_lambda_cv),
       metrics     = test_metrics(test$PM2.5, pred_test, "LASSO (rolling time-series CV)", city))
}

  #Beijing
  beij_ts <- ts_cv_lasso(beijing_train, beijing_test, f_wp, "Changping")
  beij_ts$fold_dates       # what each fold trained / validated on
  beij_ts$best_lambda      # compare with b_bestlamb.min from random CV
  beij_ts$coefs
  results$b_lasso_ts <- beij_ts$metrics

  #San_diego
  SD_ts <- ts_cv_lasso(sandiego_train, sandiego_test, f_wp, "San Diego")
  SD_ts$fold_dates
  SD_ts$best_lambda        # compare with SD_bestlamb.min
  SD_ts$coefs
  results$sd_lasso_ts <- SD_ts$metrics



# Results: every model, same test year, both cities

results_table <- do.call(rbind, results)
rownames(results_table) <- NULL
results_table <- results_table[order(results_table$City), ]
print(results_table, digits = 3, row.names = FALSE)

# Lambda comparison: random CV vs rolling CV
data.frame(City = c("Changping", "San Diego"),
           lambda_random_cv  = c(b_bestlamb.min, SD_bestlamb.min),
           lambda_rolling_cv = c(beij_ts$best_lambda, SD_ts$best_lambda))
