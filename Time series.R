# Import dataset
time<-read.table("E:/MMUST/STATISTICS NOTES/STA 347  Statistical Computing/Climatic data 2026.csv",header=TRUE, sep=",",na.strings="NA", dec=".", strip.white=TRUE)
# View data structure
View(time)
str(time)
# Summary statistics
summary(time)
install.packages(c("forecast","tseries","TSA","ggplot2"))
library(forecast)
library(tseries)
library(TSA)
library(ggplot2)
time<-read.table("E:/MMUST/STATISTICS NOTES/STA 347  Statistical Computing/Climatic data 2026.csv",header=TRUE, sep=",",na.strings="NA", dec=".", strip.white=TRUE)
head(time)
length(time$ MIN.TEMP)
#Convert Data into a Time Series Object
#Annual data
ts_time <- ts(time$RAINFALL,
              start = 2011,
              frequency = 5)
ts_time <- ts(time$MIN.TEMP,
              start = 2011,
              frequency = 5)
ts_time <- ts(time$MAX.TEMP,
              start = 2011,
              frequency = 5)
ts_time <- ts(time$NDVI,
              start = 2011,
              frequency = 5)
ts_time <- ts(time$RAINFALL,
              start = 2011,
              frequency = 5)
# monthly
ts_time <- ts(time$RAINFALL,
              start = 2011,
              frequency = 12)
ts_time <- ts(time$MIN.TEMP,
              start = 2011,
              frequency = 12)
ts_time <- ts(time$MAX.TEMP,
              start = 2011,
              frequency = 12)
ts_time <- ts(time$NDVI,
              start = 2011,
              frequency = 12)
ts_time <- ts(time$RAINFALL,
              start = 2011,
              frequency = 12)
#Plot time series
plot(ts_time,
     main = "Time Series Plot",
     xlab = "Time",
     ylab = "Value")
#Descriptive
summary(ts_time)
mean(ts_time)
sd(ts_time)
#Decompose the Series
#For monthly or quarterly data:
#This separates:Trend,Seasonal component and Random component
decomp <- decompose(ts_time)
plot(decomp)
#Test for Stationarity (ADF Test)
adf.test(ts_time)
#Difference the Series (if Non-Stationary)
diff_time <- diff(ts_time)
plot(diff_time)
adf.test(diff_time)
#Autocorrelation and Partial Autocorrelation
#These help determine ARIMA parameters.
acf(ts_time)
pacf(ts_time)
#Fit an ARIMA Model
#Automatic ARIMA Selection
arima_model <- auto.arima(ts_time)
summary(arima_model)
arima_model <- arima(ts_time,
                     order = c(1,1,1))
summary(arima_model)
#Diagnostic
checkresiduals(arima_model)
Box.test(residuals(arima_model),
         lag = 10,
         type = "Ljung")
#Forecast Future Values
#Forecast the next 12 periods:
forecast_values <- forecast(arima_model,
                           h = 12)
forecast_values
plot(forecast_values)
# Exponential smoothing forcast
ets_model <- ets(ts_time)
summary(ets_model)
forecast_ets <- forecast(ets_model,
                         h = 12)
plot(forecast_ets)
#Seasonal ARIMA (SARIMA)
#For monthly or quarterly data with seasonality:
sarima_model <- auto.arima(ts_time,
                           seasonal = TRUE)
summary(sarima_model)
