# CSP-Project-Predicting-PM2.5
**Project Overview**

Our project investigates how well weather and atmospheric conditions predict PM2.5 levels in different geographic locations. Using 2 city's data: San Diego and Changping we developed multiple linear regression and LASSO models to predict PM2.5 in each city with only weather predictors and ones with weather and atmospheric pollutants predictors. 
Additionally, we evaluated how each model's performance changes when a model is trained in one city and tested in another. This allows us to explore how differences in local environmental conditions affect air quality prediction whether models developed for one location can be applied to another.

**Research Questions** 

* How well can weather and atmospheric conditions predict PM2.5 levels in a different geographic location * How does the model's performance change when trained and tested in different cities? 
* How accurately can we predict PM2.5 levels within a city? 
* How well does a model trained on one city's data predict the PM2.5 of another city (of similar population density)?
  
**Technical Overview** 

 ***Data***

Used air quality data from [EPA](https://www.epa.gov/outdoor-air-quality-data/download-daily-data) and [UC Irvine](https://archive.ics.uci.edu/dataset/501/beijing+multi+site+air+quality+data) for locations:

* Changping, Beijing 
* San Diego, California

***Methods***

First, we compared the following regression approaches:
* **Multiple Linear Regression**: Models relationship between PM2.5 and predictors
* **LASSO Regression**: Performed feature selection to reduce model complexity

Each city had 2 versions of each approach: **Weather only models and weather-pollutant models**

Next, to evaluate the models we split the data into training and testing periods to evaluate prediction on future observations. Cross-city evaluations were conducted after. 

**Tools**

Packages in R used
* glmnet
* rsample
* dplyr


**Authors**

Gwendolyn Maddox

Carson Floyd

Aidan Ash

Natalia Bartela
