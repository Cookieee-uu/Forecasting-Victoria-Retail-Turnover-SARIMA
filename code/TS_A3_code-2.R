rm(list = ls())

library(dplyr)       
library(magrittr)    
library(readr)      
library(tidyverse)   
library(tidyr)       
library(ggplot2)
library(knitr)

library(TSA)
library(fUnitRoots)
library(lmtest)
library(tseries)
library(forecast)
library(FitAR)

sort.score <- function(x, score = c("bic", "aic")){
  if (score == "aic"){
    x[with(x, order(AIC)),]
  } else if (score == "bic") {
    x[with(x, order(BIC)),]
  } else {
    warning('score = "x" only accepts valid arguments ("aic","bic")')
  }
}

residual.analysis <- function(model, std = TRUE,start = 2, class = c("ARIMA","GARCH","ARMA-GARCH", "fGARCH")[1]){
  library(TSA)
  library(FitAR)
  if (class == "ARIMA"){
    if (std == TRUE){
      res.model = rstandard(model)
    }else{
      res.model = residuals(model)
    }
  }else if (class == "GARCH"){
    res.model = model$residuals[start:model$n.used]
  }else if (class == "ARMA-GARCH"){
    res.model = model@fit$residuals
  }else if (class == "fGARCH"){
    res.model = model@residuals
  }else {
    stop("The argument 'class' must be either 'ARIMA' or 'GARCH' ")
  }
  par(mfrow=c(3,2))
  plot(res.model,type='o',ylab='Standardised residuals', main="Time series plot of standardised residuals")
  abline(h=0)
  hist(res.model,main="Histogram of standardised residuals")
  qqnorm(res.model,main="QQ plot of standardised residuals")
  qqline(res.model, col = 2)
  seasonal_acf(res.model,main="ACF of standardised residuals")
  print(shapiro.test(res.model))
  k=0
  LBQPlot(res.model, lag.max = 30, StartLag = k + 1, k = 0, SquaredQ = FALSE)
  par(mfrow=c(1,1))
}


helper <- function(class = c("acf", "pacf"), ...) {
  
  # Capture additional arguments
  params <- match.call(expand.dots = TRUE)
  params <- as.list(params)[-1]
  
  # Calculate ACF/PACF values
  if (class == "acf") {
    acf_values <- do.call(acf, c(params, list(plot = FALSE)))
  } else if (class == "pacf") {
    acf_values <- do.call(pacf, c(params, list(plot = FALSE)))
  }
  
  # Extract values and lags
  acf_data <- data.frame(
    Lag = as.numeric(acf_values$lag),  
    ACF = as.numeric(acf_values$acf)   
  )
  
  # Identify seasonal lags to be highlighted
  seasonal_lags <- acf_data$Lag %% 1 == 0
  
  # Plot ACF/PACF values
  if (class == "acf") {
    do.call(acf, c(params, list(plot = TRUE)))
  } else if (class == "pacf") {
    do.call(pacf, c(params, list(plot = TRUE)))
  }
  
  # Add colored segments for seasonal lags
  for (i in which(seasonal_lags)) {
    segments(x0 = acf_data$Lag[i], y0 = 0, x1 = acf_data$Lag[i], y1 = acf_data$ACF[i], col = "red")
  }
}


# seasonal_acf ------------------------------------------------------------

seasonal_acf <- function(...) {
  helper(class = "acf", ...)
}


# seasonal_pacf -----------------------------------------------------------

seasonal_pacf <- function(...) {
  helper(class = "pacf", ...)
}
#########################################

#I. Data Understanding-----------------------------------------------------------
#1.1. Data Preparation----------------------------------------------------------
#Import the CSV File
turnover_data  <- read_csv("Turnover_Victoria_Total_Industry.csv")
turnover_data

#Basic structure
class(turnover_data)
str(turnover_data)

#Data dimensions and structure
dim(turnover_data)      
names(turnover_data)    

#Check NA
anyNA(turnover_data)         
sum(is.na(turnover_data)) 

#Descriptive statistics for raw data
summary(turnover_data)

#II. Time Series Preparation-----------------------------------------------
turnover_ts <- ts(turnover_data$Retail_Turnover,
                  start = c(2015, 1),
                  frequency = 12)

turnover_ts

class(turnover_ts)

#2.1. Descriptive statistics for time series data--------------------------------
n <- length(turnover_ts)
mean_ts <- mean(turnover_ts)
median_ts <- median(turnover_ts)
sd_ts <- sd(turnover_ts)
min_ts <- min(turnover_ts)
max_ts <- max(turnover_ts)
range_ts <- max_ts - min_ts
Q1_ts <- quantile(turnover_ts, 0.25)
Q3_ts <- quantile(turnover_ts, 0.75)

ts_summary <- data.frame(
  Statistic = c("n","Mean","Median","SD","Min","Max","Range","Q1","Q3"),
  Value = c(n, mean_ts, median_ts, sd_ts, min_ts, max_ts, range_ts, Q1_ts, Q3_ts)
)

kable(ts_summary,
      caption = "Retail Turnover (Victoria Total Industry) – Time Series Summary Statistics")

#2.2. Plot the time series-----------------------------------
plot(turnover_ts,
     main = "Time Series Plot of Victoria Retail Turnover (Total Industry)",
     type = "o",
     xlab = "Year",
     ylab = "Retail Turnover",
     lwd = 2)

grid()

#III. Lag Analysis-----------------------------------------------------------------------
y <- turnover_ts
head(y)

#3.1. Lag-1--------------------------------------------------
#Lag-1 Check
x <- zlag(turnover_ts)
head(x)

index <- 2:length(x)

cor(y[index], x[index])

#Lag-1 Plot
df_lag <- data.frame(
  Prev = x[index],
  Curr = y[index]
)

ggplot(df_lag, aes(x = Prev, y = Curr)) +
  geom_point(color = "black", size = 2) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  labs(title = "Lag-1 Plot: Current vs Previous Month Retail Turnover",
       x = "Previous Month Turnover",
       y = "Current Month Turnover") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

#3.2. Lag-2 check----------------------------------------------
#Lag-2 Check
x2 <- zlag(zlag(turnover_ts))

index2 <- 3:length(x2)

cor(y[index2], x2[index2])

#Lag-2 Plot
df_lag2 <- data.frame(
  Prev = x2[index2],
  Curr = y[index2]
)

ggplot(df_lag2, aes(x = Prev, y = Curr)) +
  geom_point(color = "blue", size = 2) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  labs(title = "Lag-2 Plot: Current vs Two Months Earlier Turnover",
       x = "Two Months Earlier Turnover",
       y = "Current Month Turnover") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

#Check stationary-------------------------------------------------
par(mfrow=c(1,2))
seasonal_acf(turnover_ts,  lag.max = 100,main="ACF")
seasonal_pacf(turnover_ts,  lag.max = 100,main="PACF")
par(mfrow=c(1,1))

adf.test(turnover_ts)
pp.test(turnover_ts)

#4.3. Check normality
#Histogram
hist(turnover_ts,
     main = "Histogram of Retail Turnover",
     xlab = "Turnover",
     col = "lightblue",
     breaks = 10)

lines(density(turnover_ts), col = "red", lwd = 2)

#QQ-plot 
qqnorm(turnover_ts,
       main = "Q-Q Plot of Retail Turnover")
qqline(turnover_ts, col = "red", lwd = 2)

#Shapiro-Wilk test
shapiro.test(turnover_ts)

#V. Transformation check-------------------------------------------------
#BoxCox-----------------------
turnover_BC <- BoxCox.ar(y = turnover_ts, lambda = seq(-2, 2, 0.01))
turnover_BC$ci

lambda <- turnover_BC$lambda[which(max(turnover_BC$loglike) == turnover_BC$loglike)]
lambda

turnoverTS_BC <- (turnover_ts^lambda - 1)/lambda

plot(turnoverTS_BC,
     type = "o",
     main = "Box-Cox Transformed Retail Turnover",
     ylab = "Transformed Turnover",
     xlab = "Year")

#Check normality----------------
#QQ Plot
qqnorm(turnoverTS_BC, main = "QQ Plot (Box-Cox Transformed)")
qqline(turnoverTS_BC, col = "red")

#Shapiro-Wilk Test
shapiro.test(turnoverTS_BC)

#Check stationary

adf.test(turnoverTS_BC)

#Compare Raw plot vs BoxCox plot
par(mfrow = c(2,1))

plot(turnover_ts,
     type = "o",
     main = "Original Series",
     xlab = "Year",
     ylab = "Retail Turnover")

plot(turnoverTS_BC,
     type = "o",
     main = "Box-Cox Transformed Series",
     xlab = "Year",
     ylab = "Transformed Retail Turnover")

par(mfrow = c(1,1))

#Log transformation------------------------------------------------
log_turnover_ts <- log(turnover_ts)

plot(log_turnover_ts,
     type = "o",
     main = "Log-Transformed Retail Turnover",
     xlab = "Year",
     ylab = "Log(Turnover)")

#Check normality of log------------------
# QQ Plot
qqnorm(log_turnover_ts, main = "QQ Plot (Log Transformed)")
qqline(log_turnover_ts, col = "red")

#Shapiro-Wilk Test
shapiro.test(log_turnover_ts)

#Check stationary

adf.test(log_turnover_ts)

#Compare Raw plot vs Log plot
par(mfrow = c(2,1))

plot(turnover_ts,
     type = "o",
     main = "Original Series",
     xlab = "Year",
     ylab = "Retail Turnover")

plot(log_turnover_ts,
     type = "o",
     main = "Log-Transformed Series",
     xlab = "Year",
     ylab = "Log(Retail_Turnover)")

par(mfrow=c(1,1))

#VI. Differecing--------------------------------------------------------
m1.landing = Arima(turnover_ts,order=c(0,0,0),seasonal=list(order=c(0,1,0), period=12))
res.m1 = residuals(m1.landing);  
par(mfrow=c(1,1))
plot(res.m1,xlab='Time',ylab='Residuals',main="Time series plot of the residuals")
par(mfrow=c(1,2))
seasonal_acf(res.m1, lag.max = 48, main = "The sample ACF of the residuals")
seasonal_pacf(res.m1, lag.max = 48, main = "The sample PACF of the residuals")

#So, we will add the SARMA(1,1) component and see if we get rid of seasonal component.
m2.lan = Arima(turnover_ts,order=c(0,0,0),seasonal=list(order=c(0,1,1), period=12))
res.m2 = residuals(m2.lan);  
par(mfrow=c(1,1))
plot(res.m2,xlab='Time',ylab='Residuals',main="Time series plot of the residuals")
par(mfrow=c(1,2))
seasonal_acf(res.m2, lag.max = 36, main = "The sample ACF of the residuals")
seasonal_pacf(res.m2, lag.max = 36, main = "The sample PACF of the residuals")

m4.lan = Arima(turnover_ts,order=c(0,1,0),seasonal=list(order=c(0,1,1), period=12))
res.m4 = residuals(m4.lan);  
par(mfrow=c(1,1))
plot(res.m4,xlab='Time',ylab='Residuals',main="Time series plot of the residuals")
par(mfrow=c(1,2))
seasonal_acf(res.m4, lag.max = 36, main = "The sample ACF of the residuals")
seasonal_pacf(res.m4, lag.max = 36, main = "The sample PACF of the residuals")

m5.landing = Arima(turnover_ts,order=c(3,1,5),seasonal=list(order=c(0,1,1), period=12))
res.m5 = residuals(m5.landing);  
par(mfrow=c(1,1))
plot(res.m5,xlab='Time',ylab='Residuals',main="Time series plot of the residuals")
par(mfrow=c(1,2))
seasonal_acf(res.m5, lag.max = 36, main = "The sample ACF of the residuals")
seasonal_pacf(res.m5, lag.max = 36, main = "The sample PACF of the residuals")
par(mfrow=c(1,1))
eacf(res.m4)
#0,4
#0,5
#1,4
#1,5

bic_table = armasubsets(y=res.m4,nar=10,nma=10,y.name='p',ar.method='ols')
plot(bic_table)

#P = 1, 4
#Q = 8, 4

# SARIMA(0,1,4)x(1,1,1)_12
# SARIMA(0,1,4)x(1,1,1)_12
# SARIMA(1,1,5)x(1,1,1)_12
# SARIMA(1,1,4)x(1,1,1)_12
# SARIMA(1,1,8)x(1,1,1)_12
# SARIMA(4,1,8)x(1,1,1)_12
# SARIMA(4,1,4)x(1,1,1)_12

# Transform data once
y <- turnover_ts

# ============================
# SARIMA MODELS (ML, CSS, CSS-ML)
# ============================

# SARIMA(0,1,4)x(1,1,1)_12
m5_014.turnover_ML <- Arima(y, order=c(0,1,4),
                            seasonal=list(order=c(0,1,1), period=12),
                            method="ML")

coeftest(m5_014.turnover_ML)
residual.analysis(m5_014.turnover_ML)

m5_014.turnover_CSS <- Arima(y, order=c(0,1,4),
                             seasonal=list(order=c(0,1,1), period=12),
                             method="CSS")

coeftest(m5_014.turnover_CSS)
residual.analysis(m5_014.turnover_CSS)

m5_014.turnover_CSSML <- Arima(y, order=c(0,1,4),
                               seasonal=list(order=c(0,1,1), period=12),
                               method="CSS-ML")

coeftest(m5_014.turnover_CSSML)
residual.analysis(m5_014.turnover_CSSML)

# SARIMA(0,1,5)x(1,1,1)_12
m5_015.turnover_ML   <- Arima(y, order=c(0,1,5),
                              seasonal=list(order=c(0,1,1), period=12),
                              method="ML")

coeftest(m5_015.turnover_ML)
residual.analysis(m5_015.turnover_ML)

m5_015.turnover_CSS  <- Arima(y, order=c(0,1,5),
                              seasonal=list(order=c(0,1,1), period=12),
                              method="CSS")

coeftest(m5_015.turnover_CSS)
residual.analysis(m5_015.turnover_CSS)

m5_015.turnover_CSSML <- Arima(y, order=c(0,1,5),
                               seasonal=list(order=c(0,1,1), period=12),
                               method="CSS-ML")

coeftest(m5_015.turnover_CSSML)
residual.analysis(m5_015.turnover_CSSML)

# SARIMA(1,1,4)x(1,1,1)_12
m5_114.turnover_ML <- Arima(y, order=c(1,1,4),
                            seasonal=list(order=c(0,1,1), period=12),
                            method="ML")

coeftest(m5_114.turnover_ML)
residual.analysis(m5_114.turnover_ML)

m5_114.turnover_CSS <- Arima(y, order=c(1,1,4),
                             seasonal=list(order=c(0,1,1), period=12),
                             method="CSS")

coeftest(m5_114.turnover_CSS)
residual.analysis(m5_114.turnover_CSS)

m5_114.turnover_CSSML <- Arima(y, order=c(1,1,4),
                               seasonal=list(order=c(0,1,1), period=12),
                               method="CSS-ML")

coeftest(m5_114.turnover_CSSML)
residual.analysis(m5_114.turnover_CSSML)

# SARIMA(1,1,5)x(1,1,1)_12
m5_115.turnover_ML <- Arima(y, order=c(1,1,5),
                            seasonal=list(order=c(0,1,1), period=12),
                            method="ML")

coeftest(m5_115.turnover_ML)
residual.analysis(m5_115.turnover_ML)

m5_115.turnover_CSS <- Arima(y, order=c(1,1,5),
                             seasonal=list(order=c(0,1,1), period=12),
                             method="CSS")

coeftest(m5_115.turnover_CSS)
residual.analysis(m5_115.turnover_CSS)

m5_115.turnover_CSSML <- Arima(y, order=c(1,1,5),
                               seasonal=list(order=c(0,1,1), period=12),
                               method="CSS-ML")

coeftest(m5_115.turnover_CSSML)
residual.analysis(m5_115.turnover_CSSML)

# SARIMA(1,1,8)x(1,1,1)_12
m5_118.turnover_ML <- Arima(y, order=c(1,1,8),
                            seasonal=list(order=c(0,1,1), period=12),
                            method="ML")

coeftest(m5_118.turnover_ML)
residual.analysis(m5_118.turnover_ML)

m5_118.turnover_CSS <- Arima(y, order=c(1,1,8),
                             seasonal=list(order=c(0,1,1), period=12),
                             method="CSS")

coeftest(m5_118.turnover_CSS)
residual.analysis(m5_118.turnover_CSS)

m5_118.turnover_CSSML <- Arima(y, order=c(1,1,8),
                               seasonal=list(order=c(0,1,1), period=12),
                               method="CSS-ML")

coeftest(m5_118.turnover_CSSML)
residual.analysis(m5_118.turnover_CSSML)

# SARIMA(4,1,8)x(1,1,1)_12
m5_418.turnover_ML <- Arima(y, order=c(4,1,8),
                            seasonal=list(order=c(0,1,1), period=12),
                            method="ML")

coeftest(m5_418.turnover_ML)
residual.analysis(m5_418.turnover_ML)

m5_418.turnover_CSS <- Arima(y, order=c(4,1,8),
                             seasonal=list(order=c(0,1,1), period=12),
                             method="CSS")

coeftest(m5_418.turnover_CSS)
residual.analysis(m5_418.turnover_CSS)

m5_418.turnover_CSSML <- Arima(y, order=c(4,1,8),
                               seasonal=list(order=c(0,1,1), period=12),
                               method="CSS-ML")

coeftest(m5_418.turnover_CSSML)
residual.analysis(m5_418.turnover_CSSML)

# SARIMA(4,1,4)x(1,1,1)_12
m5_414.turnover_ML <- Arima(y, order=c(4,1,4),
                            seasonal=list(order=c(0,1,1), period=12),
                            method="ML")

coeftest(m5_414.turnover_ML)
residual.analysis(m5_414.turnover_ML)

m5_414.turnover_CSS <- Arima(y, order=c(4,1,4),
                             seasonal=list(order=c(0,1,1), period=12),
                             method="CSS")

coeftest(m5_414.turnover_CSS)
residual.analysis(m5_414.turnover_CSS)

m5_414.turnover_CSSML <- Arima(y, order=c(4,1,4),
                               seasonal=list(order=c(0,1,1), period=12),
                               method="CSS-ML")

coeftest(m5_414.turnover_CSSML)
residual.analysis(m5_414.turnover_CSSML)







# ============================
# AIC & BIC (use ML versions only for comparison)
# ============================

sc.AIC <- AIC(
  m5_014.turnover_ML,
  m5_015.turnover_ML,
  m5_114.turnover_ML,
  m5_115.turnover_ML,
  m5_118.turnover_ML,
  m5_418.turnover_ML,
  m5_414.turnover_ML
)

sc.BIC <- BIC(
  m5_014.turnover_ML,
  m5_015.turnover_ML,
  m5_114.turnover_ML,
  m5_115.turnover_ML,
  m5_118.turnover_ML,
  m5_418.turnover_ML,
  m5_414.turnover_ML
)

sort.score(sc.AIC, score="aic")
sort.score(sc.BIC, score="bic")

# ============================
# ACCURACY (ML models)
# ============================

Sm5_014 <- accuracy(m5_014.turnover_ML)[1:7]
Sm5_015 <- accuracy(m5_015.turnover_ML)[1:7]
Sm5_114 <- accuracy(m5_114.turnover_ML)[1:7]
Sm5_115 <- accuracy(m5_115.turnover_ML)[1:7]
Sm5_118 <- accuracy(m5_118.turnover_ML)[1:7]
Sm5_418 <- accuracy(m5_418.turnover_ML)[1:7]
Sm5_414 <- accuracy(m5_414.turnover_ML)[1:7]

df.Smodels <- data.frame(
  rbind(
    Sm5_014,
    Sm5_015,
    Sm5_114,
    Sm5_115,
    Sm5_118,
    Sm5_418,
    Sm5_414
  )
)

colnames(df.Smodels) <- c(
  "ME","RMSE","MAE","MPE","MAPE","MASE","ACF1"
)

rownames(df.Smodels) <- c(
  "SARIMA(0,1,4)x(1,1,1)_12",
  "SARIMA(0,1,5)x(1,1,1)_12",
  "SARIMA(1,1,4)x(1,1,1)_12",
  "SARIMA(1,1,5)x(1,1,1)_12",
  "SARIMA(1,1,8)x(1,1,1)_12",
  "SARIMA(4,1,8)x(1,1,1)_12",
  "SARIMA(4,1,4)x(1,1,1)_12"
)

round(df.Smodels, 3)

#Overfitting----------------------------------------------
# SARIMA(4,1,4)x(0,1,1)_12

# SARIMA(5,1,4)x(0,1,1)_12
m5_514.turnover_ML <- Arima(y, order=c(5,1,4),
                            seasonal=list(order=c(0,1,1), period=12),
                            method="ML")

coeftest(m5_514.turnover_ML)
residual.analysis(m5_514.turnover_ML)

m5_514.turnover_CSS <- Arima(y, order=c(5,1,4),
                             seasonal=list(order=c(0,1,1), period=12),
                             method="CSS")

coeftest(m5_514.turnover_CSS)
residual.analysis(m5_514.turnover_CSS)

m5_514.turnover_CSSML <- Arima(y, order=c(5,1,4),
                               seasonal=list(order=c(0,1,1), period=12),
                               method="CSS-ML")

coeftest(m5_514.turnover_CSSML)
residual.analysis(m5_514.turnover_CSSML)

# SARIMA(4,1,5)x(0,1,1)_12
m5_415.turnover_ML <- Arima(y, order=c(4,1,5),
                            seasonal=list(order=c(0,1,1), period=12),
                            method="ML")

coeftest(m5_415.turnover_ML)
residual.analysis(m5_415.turnover_ML)

m5_415.turnover_CSS <- Arima(y, order=c(4,1,5),
                             seasonal=list(order=c(0,1,1), period=12),
                             method="CSS")

coeftest(m5_415.turnover_CSS)
residual.analysis(m5_415.turnover_CSS)

m5_415.turnover_CSSML <- Arima(y, order=c(4,1,5),
                               seasonal=list(order=c(0,1,1), period=12),
                               method="CSS-ML")

coeftest(m5_415.turnover_CSSML)
residual.analysis(m5_415.turnover_CSSML)




# ============================
# AIC & BIC (use ML versions only for comparison)
# ============================

sc.AIC <- AIC(
  m5_014.turnover_ML,
  m5_015.turnover_ML,
  m5_114.turnover_ML,
  m5_115.turnover_ML,
  m5_118.turnover_ML,
  m5_418.turnover_ML,
  m5_414.turnover_ML,
  m5_514.turnover_ML,
  m5_415.turnover_ML
)

sc.BIC <- BIC(
  m5_014.turnover_ML,
  m5_015.turnover_ML,
  m5_114.turnover_ML,
  m5_115.turnover_ML,
  m5_118.turnover_ML,
  m5_418.turnover_ML,
  m5_414.turnover_ML,
  m5_514.turnover_ML,
  m5_415.turnover_ML
)

sort.score(sc.AIC, score="aic")
sort.score(sc.BIC, score="bic")

# ============================
# ACCURACY (ML models)
# ============================

Sm5_014 <- accuracy(m5_014.turnover_ML)[1:7]
Sm5_015 <- accuracy(m5_015.turnover_ML)[1:7]
Sm5_114 <- accuracy(m5_114.turnover_ML)[1:7]
Sm5_115 <- accuracy(m5_115.turnover_ML)[1:7]
Sm5_118 <- accuracy(m5_118.turnover_ML)[1:7]
Sm5_418 <- accuracy(m5_418.turnover_ML)[1:7]
Sm5_414 <- accuracy(m5_414.turnover_ML)[1:7]
Sm5_514 <- accuracy(m5_514.turnover_ML)[1:7]
Sm5_415 <- accuracy(m5_415.turnover_ML)[1:7]

df.Smodels <- data.frame(
  rbind(
    Sm5_014,
    Sm5_015,
    Sm5_114,
    Sm5_115,
    Sm5_118,
    Sm5_418,
    Sm5_414,
    Sm5_514,
    Sm5_415
  )
)

colnames(df.Smodels) <- c(
  "ME","RMSE","MAE","MPE","MAPE","MASE","ACF1"
)

rownames(df.Smodels) <- c(
  "SARIMA(0,1,4)x(1,1,1)_12",
  "SARIMA(0,1,5)x(1,1,1)_12",
  "SARIMA(1,1,4)x(1,1,1)_12",
  "SARIMA(1,1,5)x(1,1,1)_12",
  "SARIMA(1,1,8)x(1,1,1)_12",
  "SARIMA(4,1,8)x(1,1,1)_12",
  "SARIMA(4,1,4)x(1,1,1)_12",
  "SARIMA(5,1,4)x(1,1,1)_12",
  "SARIMA(4,1,5)x(1,1,1)_12"
)

round(df.Smodels, 3)



#Overfitting----------------------------------------------
# SARIMA(5,1,4)x(0,1,1)_12

# SARIMA(6,1,4)x(0,1,1)_12-------------------
m5_614.turnover_ML <- Arima(y, order=c(6,1,4),
                            seasonal=list(order=c(0,1,1), period=12),
                            method="ML")

coeftest(m5_614.turnover_ML)
residual.analysis(m5_614.turnover_ML)

m5_614.turnover_CSS <- Arima(y, order=c(6,1,4),
                             seasonal=list(order=c(0,1,1), period=12),
                             method="CSS")

coeftest(m5_614.turnover_CSS)
residual.analysis(m5_614.turnover_CSS)

m5_614.turnover_CSSML <- Arima(y, order=c(6,1,4),
                               seasonal=list(order=c(0,1,1), period=12),
                               method="CSS-ML")

coeftest(m5_614.turnover_CSSML)
residual.analysis(m5_614.turnover_CSSML)

# SARIMA(5,1,5)x(0,1,1)_12----------------------
m5_515.turnover_ML <- Arima(y, order=c(5,1,5),
                            seasonal=list(order=c(0,1,1), period=12),
                            method="ML")

coeftest(m5_515.turnover_ML)
residual.analysis(m5_515.turnover_ML)

m5_515.turnover_CSS <- Arima(y, order=c(5,1,5),
                             seasonal=list(order=c(0,1,1), period=12),
                             method="CSS")

coeftest(m5_515.turnover_CSS)
residual.analysis(m5_515.turnover_CSS)

m5_515.turnover_CSSML <- Arima(y, order=c(5,1,5),
                               seasonal=list(order=c(0,1,1), period=12),
                               method="CSS-ML")

coeftest(m5_515.turnover_CSSML)
residual.analysis(m5_515.turnover_CSSML)




# ============================
# AIC & BIC (use ML versions only for comparison)
# ============================

sc.AIC <- AIC(
  m5_014.turnover_ML,
  m5_015.turnover_ML,
  m5_114.turnover_ML,
  m5_115.turnover_ML,
  m5_118.turnover_ML,
  m5_418.turnover_ML,
  m5_414.turnover_ML,
  m5_514.turnover_ML,
  m5_415.turnover_ML,
  m5_614.turnover_ML,
  m5_515.turnover_ML 
)

sc.BIC <- BIC(
  m5_014.turnover_ML,
  m5_015.turnover_ML,
  m5_114.turnover_ML,
  m5_115.turnover_ML,
  m5_118.turnover_ML,
  m5_418.turnover_ML,
  m5_414.turnover_ML,
  m5_514.turnover_ML,
  m5_415.turnover_ML,
  m5_614.turnover_ML,
  m5_515.turnover_ML 
)

sort.score(sc.AIC, score="aic")
sort.score(sc.BIC, score="bic")

# ============================
# ACCURACY (ML models)
# ============================

Sm5_014 <- accuracy(m5_014.turnover_ML)[1:7]
Sm5_015 <- accuracy(m5_015.turnover_ML)[1:7]
Sm5_114 <- accuracy(m5_114.turnover_ML)[1:7]
Sm5_115 <- accuracy(m5_115.turnover_ML)[1:7]
Sm5_118 <- accuracy(m5_118.turnover_ML)[1:7]
Sm5_418 <- accuracy(m5_418.turnover_ML)[1:7]
Sm5_414 <- accuracy(m5_414.turnover_ML)[1:7]
Sm5_514 <- accuracy(m5_514.turnover_ML)[1:7]
Sm5_614 <- accuracy(m5_614.turnover_ML)[1:7]
Sm5_515 <- accuracy(m5_515.turnover_ML)[1:7]


df.Smodels <- data.frame(
  rbind(
    Sm5_014,
    Sm5_015,
    Sm5_114,
    Sm5_115,
    Sm5_118,
    Sm5_418,
    Sm5_414,
    Sm5_514,
    Sm5_614,
    Sm5_515
    
  )
)

colnames(df.Smodels) <- c(
  "ME","RMSE","MAE","MPE","MAPE","MASE","ACF1"
)

rownames(df.Smodels) <- c(
  "SARIMA(0,1,4)x(1,1,1)_12",
  "SARIMA(0,1,5)x(1,1,1)_12",
  "SARIMA(1,1,4)x(1,1,1)_12",
  "SARIMA(1,1,5)x(1,1,1)_12",
  "SARIMA(1,1,8)x(1,1,1)_12",
  "SARIMA(4,1,8)x(1,1,1)_12",
  "SARIMA(4,1,4)x(1,1,1)_12",
  "SARIMA(5,1,4)x(1,1,1)_12",
  "SARIMA(6,1,4)x(1,1,1)_12",
  "SARIMA(5,1,5)x(1,1,1)_12"
  
)

round(df.Smodels, 3)

#Forecasting-------------------------------------------
# ============================
# SARIMA(5,1,4)x(0,1,1)_12
# ============================

# ML estimation
m5_514.turnover_ML <- Arima(turnover_ts,
                            order = c(5,1,4),
                            seasonal = list(order = c(0,1,1), period = 12),
                            method = "ML")

# Forecast using ML model (back-transformed if needed)
preds_ML <- forecast(m5_514.turnover_ML, h = 10)
preds_ML

plot(preds_ML,
     main = "SARIMA(5,1,4)x(0,1,1)_12 Forecast (ML)",
     ylab = "Turnover",
     xlab = "Time")

lines(fitted(m5_514.turnover_ML), col = "blue")
legend("topleft", lty = 1, pch = 1, col = c("blue", "black"), text.width=2, c("Data", "Fitted"))

# ============================
# CSS estimation
# ============================

m5_514.turnover_CSS <- Arima(turnover_ts,
                             order = c(5,1,4),
                             seasonal = list(order = c(0,1,1), period = 12),
                             method = "CSS")

# Forecast using CSS model
preds_CSS <- forecast(m5_514.turnover_CSS, h = 10)
preds_CSS

plot(preds_CSS,
     main = "SARIMA(5,1,4)x(0,1,1)_12 Forecast (CSS)",
     ylab = "Turnover",
     xlab = "Time")

lines(fitted(m5_514.turnover_CSS), col = "blue")
legend("topleft", lty = 1, pch = 1, col = c("blue", "black"), text.width=2, c("Data", "Fitted"))









