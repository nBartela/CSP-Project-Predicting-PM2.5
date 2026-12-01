#Import Libraraies 
library(glmnet)
library(tidymodels)



#Import Datasets
beijing <- read.csv("C:/Users/Natalia Bartela/Downloads/cleaned_daily_PRSA_Changping.csv")
san_diego <- read.csv("C:/Users/Natalia Bartela/Downloads/cleaned_daily_SanDiego.csv")

beijing$wd <- as.factor(beijing$wd)
san_diego$wd <- as.factor(san_diego$wd)
beijing$Date <- as.Date(beijing$Date)
san_diego$Date <- as.Date(san_diego$Date)


pm_data <- data.frame(
  PM2.5 = c(beijing$PM2.5, san_diego$PM2.5),City = c(rep("Changping", nrow(beijing)),rep("San Diego", nrow(san_diego))))

#Train-Test Split
beijing_train <- subset(beijing, Date< as.Date("2016-03-01"))
beijing_test <- subset(beijing, Date> as.Date("2016-02-29"))

sandiego_train <- subset(san_diego, Date< as.Date("2016-03-01"))
sandiego_test <- subset(san_diego, Date> as.Date("2016-02-29"))

#Weather-Only Model (MR)
  #Beijing

  beijing.lm_weather <- lm(PM2.5~ TEMP+PRES+DEWP+WSPM+WD_deg+wd+wd_sin+wd_cos, data= beijing_train)
  summary(beijing.lm_weather)

  #San_diego
  
  SD.lm_weather <-lm(PM2.5~ TEMP+PRES+DEWP+WSPM+WD_deg+wd+wd_sin+wd_cos, data= sandiego_train)
  summary(SD.lm_weather)
  
  #Plots
  par(mfrow=c(2,2))
  plot(beijing.lm_weather)
  
  par(mfrow=c(2,2))
  plot(SD.lm_weather)
  
  
#Weather-Pollutant Model (MR)
  #Beijing
  beijing.lm_wp <- lm(PM2.5~.- Date, data= beijing_train)
  summary(beijing.lm_wp)
  
  #San_Deigo
  SD.lm_wp <-lm(PM2.5~.- Date , data= sandiego_train)
  summary(SD.lm_wp)
  
  #Plots
  par(mfrow=c(2,2))
  plot(beijing.lm_wp)
  
  par(mfrow=c(2,2))
  plot(SD.lm_wp)
  

#Lasso
  #Beijing
  beij_xtrain <- model.matrix(PM2.5~.- Date, beijing_train)[,-1]
  beij_ytrain <- beijing_train$PM2.5
  
  beij.cv <- cv.glmnet(beij_xtrain, beij_ytrain, alpha=1)
  plot(beij.cv)
  
    #optimal lambda
    b_bestlamb.min <- beij.cv$lambda.min
    b_bestlamb.min
    
    #coef
    coef(beij.cv, s="lambda.min")
    
    #pred (test)
    beij_xtest <- model.matrix(PM2.5~.- Date, beijing_test)[,-1]
    beij_ytest <- beijing_test$PM2.5
    
    beij_pred <- predict(beij.cv, s=b_bestlamb.min, newx= beij_xtest)
    
    #Erros
    MSE_beij<- mean((beij_ytest - beij_pred)^2)
    RMSE_beij <- sqrt(MSE_beij)
    MAE_beij<- mean(abs(beij_ytest-beij_pred))
    
    MSE_beij
    RMSE_beij
    MAE_beij
    
  #San_diego
    SD_xtrain <- model.matrix(PM2.5~.- Date, sandiego_train)[,-1]
    SD_ytrain <- sandiego_train$PM2.5
    
    SD.cv <- cv.glmnet(SD_xtrain, SD_ytrain, alpha=1)
    plot(SD.cv)
    
    #optimal lambda
    SD_bestlamb.min <- SD.cv$lambda.min
    SD_bestlamb.min
    
    #coef
    coef(SD.cv, s="lambda.min")
    
    #pred (test)
    SD_xtest <- model.matrix(PM2.5~.- Date, sandiego_test)[,-1]
    SD_ytest <- sandiego_test$PM2.5
    
    SD_pred <- predict(SD.cv, s=SD_bestlamb.min, newx= SD_xtest)
    
    #Errors
    MSE_SD<- mean((SD_ytest - SD_pred)^2)
    RMSE_SD <- sqrt(MSE_SD)
    MAE_SD<- mean(abs(SD_ytest-SD_pred))
    
    MSE_SD
    RMSE_SD
    MAE_SD
    
#Lasso with Time Series CV-tidymodels used 
    #Beijing
    
    beijing_train_tm<- beijing_train |> arrange(Date)
    
    beijing_folds<- sliding_period(data=beijing_train_tm,index=Date,
                                   period= "month",
                                   lookback= Inf,
                                   assess_start= 1,
                                   assess_stop =3,
                                   step=3,
                                   skip=12,
                                   complete=TRUE)
    
      
    lambda_grid<- 10^seq(1,-4,length.out=100)
    fold_RMSE<- matrix(
      NA,nrow = length(beijing_folds$splits),ncol = length(lambda_grid))
    for (i in seq_along(beijing_folds$splits)) {
      
      # Get training and validation data for fold
      split_i <- beijing_folds$splits[[i]]
      
      train_data <- analysis(split_i)
      valid_data <- assessment(split_i)
    
      train_idx <- match(
        train_data$Date,
        beijing_train$Date
      )
      
      valid_idx <- match(
        valid_data$Date,
        beijing_train$Date
      )
      
      #Lasso 
      lasso_fit <- glmnet(
        x = beij_xtrain[train_idx, , drop = FALSE],
        y = beij_ytrain[train_idx],
        alpha = 1,
        lambda = lambda_grid
      )
      
      lasso_pred <- predict(
        lasso_fit,
        newx = beij_xtrain[valid_idx, , drop = FALSE],
        s = lambda_grid
      )
      
      #RMSE
      fold_RMSE[i,]<- sqrt( colMeans( (lasso_pred- beij_ytrain[valid_idx])^2)) 
      }
      
    #rowIds
    beijing_train <- beijing_train |> mutate(row_id = row_number())

    #Best lambda
    mean_RMSE<- colMeans(fold_RMSE)
    best_lambda_cv <- lambda_grid[which.min(mean_RMSE)]
    best_lambda_cv
    
    #Plot
    plot(
      log(lambda_grid),
      mean_rmse,
      type = "b",
      xlab = "log(Lambda)",
      ylab = "Mean Rolling CV RMSE",
      main = "Rolling CV for Changping LASSO"
    )
    
    abline(
      v = log(best_lambda),
      col = "red",
      lty = 2
    )
    