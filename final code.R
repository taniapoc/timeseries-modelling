library(TSA)
library(forecast)
library(ggplot2)
library(car)
library(tseries)
library(FinTS)

# MEG's CODE

# Initial set up
library(TSA)
library(tseries)
data=read.csv("team8.csv")
hw3q7.ts <- ts(data$x, frequency = 1)

# Model building steps: time plot
plot(data$x,type="o",ylab="Values",xlab="time", main="Time plot")
plot(y=data$x,x=zlag(data$x,1),ylab="Values at t",xlab="Values at t-1")
plot(y=data$x,x=zlag(data$x,2),ylab="Values at t",xlab="Values at t-1", main="Index at day t vs day t-1")

# Checking the linear model
model1=lm(hw3q7.ts~time(hw3q7.ts))
summary(model1)

# The acf and pacf plots for the data
acf(rstudent(model1, lag.max=200),main="Sample autocorrelation of predicted residuals")
acf(rstudent(model1),plot=FALSE, lag.max=200) #Print r_k for predicted residuals
acf(hw3q7.ts,plot=FALSE, lag.max=200)
pacf(hw3q7.ts, main="PACF")

# Running the stationary test
adf.test(hw3q7.ts)

# Now differencing the data
diff_ts <- diff(hw3q7.ts)
plot(diff_ts, main="Differenced data", ylab="Values")

# Fitting the ARIMA(2,1,0) model to the data
ar2_model <- arima(diff_ts, order = c(2, 0, 0))
ar2_model# Plotting the acf, pacf and eacf for the differenced data
acf(diff_ts, main="ACF")
pacf(diff_ts,main="PACF")
eacf(diff_ts)

# Checking the model assumptions of this AR(2) model
# Extract residuals
residuals_ar2 <- residuals(ar2_model)

# Create QQ plot
qqnorm(residuals_ar2)
qqline(residuals_ar2, col = 2)

# Showing it is relatively normal
hist(residuals_ar2, main="Histogram of residuals", xlab="Residuals")
plot(residuals_ar2, type = "o", ylab = "Residuals", xlab = "Time", main = "Residuals Plot")
plot(fitted(ar2_model), residuals_ar2, main = "Residuals vs. Fitted",
     xlab = "Fitted Values", ylab = "Residuals")

# Checking the correlolgram
acf(residuals_ar2, main="Correlolgram")

# Forecasting origninal data
library(forecast)
your_model = auto.arima(hw3q7.ts)
your_forecast <- forecast(your_model, h = 100)
plot(your_forecast, xlab = "Time", ylab = "Values", main="Forecast of data")

# Forecasting differenced data
nextmodel=auto.arima(diff_ts)
nextforecast= forecast(nextmodel,h=100)
plot(nextforecast, xlab = "Time", ylab = "Values", main="Forecast of data")

# Forecasting from different start point
# Forecasting same model starting from day 50
number48= hw3q7.ts[48]
number49= hw3q7.ts[49]
number50= hw3q7.ts[50]
phi1= 0.6673
phi2= -0.3148
forecast50=c(number48,number49,number50)
for (i in 1:50)
{
  forecast50[i+3]= phi1*(forecast50[i+2]-forecast50[i+1])+phi2*(forecast50[i+1]-forecast50[i]) + forecast50[i+2]
}
plot(forecast50, xlab="Lead time", ylab= "Humidity index forecast", main="Forecast from day 50")


# Forecasting same model starting from day 122
number120= hw3q7.ts[120]
number121= hw3q7.ts[121]
number122= hw3q7.ts[122]
forecast122=c(number120,number121,number122)
for (i in 1:50)
{
  forecast122[i+3]= phi1*(forecast122[i+2]-forecast122[i+1])+phi2*(forecast122[i+1]-forecast122[i]) + forecast122[i+2]
}
plot(forecast122, xlab="Lead time", ylab= "Humidity index forecast", main="Forecast from day 122")
# Difference in forecast to actual values
actualvalue50= hw3q7.ts[51:100]
difference50 = actualvalue50-forecast50[4:53]
plot(difference50, xlab="Lead time from 50", ylab="Difference in humidity index", main="Difference in index for forecast and actual")

actualvalue122= hw3q7.ts[123:172]
difference122 = actualvalue122-forecast122[4:53]
plot(difference122, xlab="Lead time from 122", ylab="Difference in humidity index", main="Difference in index for forecast and actual")

# TANIA's CODE
data = read.csv('team8.csv')
names(data) = c('t', 'Y')
new = data[-1,]
new2 = data[1:213,]

# checking data
plot(data) # shows a weird trend, does not appear to have a linear mean
acf(data,lag.min = 0, lag.max=40) # gives absolute nonsense
acf(data,plot=FALSE) # autocorrelations are all high
pacf(data[,2]) # partial autocorrelations of t&Y are all over the place
eacf(data[,2]) # no clear triangle
fit_ar = Arima(data$Y, order=c(3,0,0))
plot(fit_ar)
checkresiduals(fit_ar)

# check delta = 1
d1 = diff(data[,2])
plot(d1) ; abline(h=0) # looks like white noise centred at 0
acf(d1,lag.max=100) # looks like an AR 
acf(d1,lag.maxd=10,plot=FALSE)
pacf(d1, lag.max = 20) # Possibly AR(2), as ACF approx = 0 for k>2
eacf(d1) # inconclusive

# create fitted model
fit <- Arima(data$Y, order=c(2,1,0))
plot(fit)
fit$model$phi
roots = polyroot(c(1,-(fit$model$phi)))
roots
plot(roots)
# check residuals
checkresiduals(fit) 
residuals <- residuals(fit)
residuals
qqnorm(residuals)
# creates the forecasted observations
forecast(fit)
# plots forecasted values
autoplot(forecast(fit,h=200))
# is the sigma^2 here referring to gamma0??
summary(fit)

plot(acf(residuals(fit3)), main="ACF of residuals for ARMA(1,1)")
plot(pacf(residuals(fit3)), main="PACF of residuals for ARMA(1,1)")
plot(acf(residuals(fit)), main="ACF of residuals for ARIMA(2,1,0)")
plot(pacf(residuals(fit)), main="PACF of residuals for ARIMA(2,1,0)")

# data is definitely not stationary
plot(data[,2])
min(data)
adf.test(data[,2])
acf(data[,2], lag.max = 200) # looks really bad
pacf(data[,2], lag.max=200) # 1st and 2nd lags significant
eacf(data[,2])
plot(x=data[,2][1:213], y=data[,2][2:214]) # linear
plot(x=data[,2][1:212], y=data[,2][3:214]) # linear
plot(x=data[,2][1:211], y=data[,2][4:214]) # linear
plot(x=data[,2][1:210], y=data[,2][5:214]) # linear


# differenced data is possibly stationary 
d1 = diff(data[,2])
plot(d1) # white noise
adf.test(d1)
acf(d1, lag.max=20) # 1st lag is definitely significant, all others are smaller and fluctuate up and down
print(acf(d1,lag.max = 10))
pacf(d1, lag.max = 20) # 1st and 2nd are significant 
eacf(d1)
plot(x=d1[1:213], y=d1[2:214]) # somewhat linear
plot(x=d1[1:212], y=d1[3:214]) # cloud 
plot(x=d1[1:211], y=d1[4:214]) # cloud
plot(x=d1[1:210], y=d1[5:214]) # cloud 
# 1. check arima(0,0,0)
fit_d1=arima(d1, order=c(0,0,0))
fit_d1
plot(fit_d1$residuals) + abline(h=0) # residuals not great
qqnorm(fit_d1$residuals) # REALLY BAD!!
qqline(fit_d1$residuals)
# 2. check arima(1,0,0)
fit_d1_2=arima(d1, order=c(1,0,0))
fit_d1_2
plot(fit_d1_2$residuals) + abline(h=0) # still some trend in residuals
qqnorm(fit_d1_2$residuals) # wiggly!
qqline(fit_d1_2$residuals)
# 3. check arima(2,0,1)
fit_d1_3=arima(d1, order=c(2,0,1))
fit_d1_3 # note that ma1 term is not significant!

plot(fit_d1_3$residuals) + abline(h=0) # meh but still could be better
qqnorm(fit_d1_3$residuals) # not really great
qqline(fit_d1_3$residuals)
theoretical_acf = ARMAacf(ar=c(0.7580,-0.3602), ma=-0.1012, lag.max = 10)
plot(theoretical_acf)
print(theoretical_acf)
summary(fit_d1_3)
theoretical_response = ARMAtoMA(ar=c(0.7580,-0.3602), ma=-0.1012, lag.max = 20)
plot(theoretical_response)

# 4. check arima(3,0,2)
fit_d1_4=arima(d1, order=c(3,0,2))
fit_d1_4 # note that ar2, ar3, ma1, ma2 not significant!
plot(fit_d1_4$residuals) + abline(h=0) # eh
qqnorm(fit_d1_4$residuals) # wiggly
qqline(fit_d1_4$residuals)

# 5. check arima(2,0,0)
# THIS IS OUR BEST OPTION !!!!!
fit_d1_5=arima(d1, order=c(2,0,0))
fit_d1_5 # both ar1 ar2 significant
plot(fit_d1_5$residuals) + abline(h=0) # still wiggly in the start
qqnorm(fit_d1_5$residuals) # wiggly, fits line from (-0.75,1.75)
qqline(fit_d1_5$residuals)
acf(fit_d1_5$residuals)
pacf(fit_d1_5$residuals)
theoretical_acf = ARMAacf(ar=c(0.6673,-0.3148), lag.max = 10)
print(theoretical_acf)
plot(theoretical_acf)
theoretical_response = ARMAtoMA(ar=c(0.6673,-0.3148), lag.max = 10)
plot(theoretical_response)
theoretical_response

# twice differenced? 
d2 = diff(diff(data[,2]))
plot(d2) # also white noise

adf.test(d2)
acf(d2) # 2nd and maybe 3rd significant
pacf(d2) # 1st not, but rest are? 
plot(x=d2[1:213], y=d2[2:214]) # cloud
plot(x=d2[1:212], y=d2[3:214]) # cloud 
plot(x=d2[1:211], y=d2[4:214]) # cloud
plot(x=d2[1:210], y=d2[5:214]) # cloud 
# 1. check arima(0,0,0)
fit_d2=arima(d2, order=c(0,0,0))
fit_d2 # not significant
plot(fit_d2$residuals) + abline(h=0) # residuals not great
qqnorm(fit_d2$residuals) # REALLY BAD!!
qqline(fit_d2$residuals)
# 2. check arima(1,0,0)
fit_d2_2=arima(d2, order=c(1,0,0))
fit_d2_2 # nothing is significant
plot(fit_d2_2$residuals) + abline(h=0) # still some trend in residuals
qqnorm(fit_d2_2$residuals) # wiggly!
qqline(fit_d2_2$residuals)
# 3. check arima(2,0,1)
fit_d2_3=arima(d2, order=c(2,0,1))
fit_d2_3 # everything is significant
plot(fit_d2_3$residuals) + abline(h=0) # meh but still could be better
qqnorm(fit_d2_3$residuals) # not really great, but fits line from (-1,1)
qqline(fit_d2_3$residuals)
# 4. check arima(3,0,2)
fit_d2_4=arima(d2, order=c(3,0,2))
fit_d2_4 # standard errors break :( overfitting??
plot(fit_d2_4$residuals) + abline(h=0) # eh
qqnorm(fit_d2_4$residuals) # wiggly
qqline(fit_d2_4$residuals)


# double check using the automatic arima function
auto_fit = auto.arima(data[,2])
auto_fit # fits an ARIMA(2,1,0) which = ARIMA(2,0,0) on once differenced data
# the model we chose is the same as the box-jenkins selected model

fit_d1_5=arima(d1, order=c(2,0,0))
fit_d1_5
best_d1=Arima(d1, order=c(2,0,0))
best_d1
forecast(best_d1)
plot(forecast(best_d1, h=50))

best = Arima(data[,2], order=c(2,1,0))
best
polyroot(c(1, -(best$coef)))
best_residuals = best$residuals
plot(best)
plot(best_residuals)
acf(best_residuals)
pacf(best_residuals)
plot(forecast(best, h=100))
mean(d1)

testing_arma = Arima(data[,2], order=c(2,1,1))
testing_arma
plot(forecast(testing_arma, h=50))


# DATA SHIFTED TO START AT 0
a=as.numeric(data[1,2])
data_shifted = c()
for (i in 1:214){
  data_shifted = rbind(data_shifted, as.numeric(data[i,2])-a)
}
plot(data_shifted)

# SIMULATIONS 
simulations = c()
for (i in 1:100){
  ts.sim <- arima.sim(list(order = c(2,1,0), ar = c(0.6679,-0.3143)), n = 200)
  simulations = cbind(simulations, ts.sim)
}

plot.ts(simulations, plot.type = "single", main="original data plotted over simulated ARIMA(2,1,0) data")
lines(data_shifted, col="red", lwd=2)


# TESTING A MODEL ON THE TRUNCATED DATA
plot(data)
back_half = data[80:214,2]
back_half
plot(back_half)

auto.arima(back_half)
# not stationary 
acf(back_half, lag.max=100, main='ACF of truncated data[80:214]')
pacf(back_half)
adf.test(back_half)
# difference 
back_diff = diff(data[80:214,2])
plot(back_diff)
acf(back_diff, lag.max=20, main='ACF of first difference truncated data[80:214]')
print(acf(back_diff))
pacf(back_diff, main='PACF of first difference truncated data[80:214]')
adf.test(back_diff)
model = auto.arima(back_diff)
model
print(ARMAacf(ar=c(1.0997, -0.3824), ma=c(-0.5309, -0.3042), lag.max=10))
checkresiduals(model)
qqnorm(model$residuals)
qqline(model$residuals)

test = arima(back_diff, order=c(2,0,1))
test
plot(test)
print(ARMAacf(ar=c(1.1917 , -0.5733), ma=-0.6870, lag.max=10))
polyroot(c(1,-1.0997,0.3824))
polyroot(c(1,-0.5309,-0.3042))

test2 = arima(back_diff, order=c(3,0,2))
test2

proposed_model = Arima(back_half, order=c(2,1,2))
proposed_model

plot(forecast(proposed_model, h=50))

# simulate proposed model 
simulations = c()
for (i in 1:100){
  ts.sim <- arima.sim(list(order = c(2,1,2), ar = c(1.0997,-0.3824), ma=c(-0.5309, -0.3042)), n = 200)
  simulations = cbind(simulations, ts.sim)
}

plot.ts(simulations, plot.type = "single", main="Simulated ARIMA(2,1,2)")
lines(data_shifted, col="red", lwd=2)


# DATA SHIFTED TO CENTRE AROUND MEAN
a=mean(data[,2])
a
data_mean_diff = c()
for (i in 1:214){
  data_mean_diff = rbind(data_mean_diff, as.numeric(data[i,2])-a)
}
plot(data_mean_diff)

# SIMULATIONS AND HISTOGRAMS  

# Set the coefficients for ARIMA(2,1,0)
phi_arima <- c(0.6679, -0.3143)

# set the coefficients for proposed ARIMA(2,1,2)
phi_proposed_arima <- c(1.0997, -0.3824)
theta_proposed_arima <- c(-0.5309, -0.3042)

# Number of simulations
num_simulations <- 200
threshold <- 30

high_threshold <- 40-26.2
low_threshold <- 18-26.6

# Initialize vectors to store results
has_extreme_event_vec_arima <- logical(num_simulations)

has_high_extreme_event_vec_proposed_arima <- logical(num_simulations)
has_low_extreme_event_vec_proposed_arima <- logical(num_simulations)

proportion_proposed_arima_high_vec = c()
proportion_proposed_arima_low_vec = c()
proportion_data_high_vec = c()
proportion_data_low_vec = c()

# Simulate data and check for extreme events for ARIMA(2,1,0)
for (i in 1:num_simulations) {
  # Simulate data
  simulated_data_arima <- arima.sim(model = list(order = c(2, 1, 0), ar = phi_arima), n = 200)
  
  # Check if there is at least one extreme event
  has_extreme_event_arima <- any(simulated_data_arima > threshold)
  
  # Store the result
  has_extreme_event_vec_arima[i] <- has_extreme_event_arima
}

# Simulate data and check for extreme events for proposed ARIMA(2,1,2)
# high extreme
for (i in 1:num_simulations) {
  # Simulate data
  simulated_data_proposed <- arima.sim(model = list(order = c(2,1,2), ar = phi_proposed_arima, ma = theta_proposed_arima), n = 200)
  # Check if there is at least one extreme event
  has_high_extreme_event_proposed_arima <- any(simulated_data_proposed > high_threshold)
  num_high = sum(simulated_data_proposed > high_threshold)
  
  # Store the result
  has_high_extreme_event_vec_proposed_arima[i] <- has_high_extreme_event_proposed_arima
  proportion_proposed_arima_high = (num_high/200)
  proportion_proposed_arima_high_vec = c(proportion_proposed_arima_high_vec, proportion_proposed_arima_high)
}
print(proportion_proposed_arima_high_vec)

# low extreme
proportion_proposed_arima_low_vec = c()
for (i in 1:num_simulations) {
  # Simulate data
  simulated_data_proposed <- arima.sim(model = list(order = c(2,1,2), ar = phi_proposed_arima, ma = theta_proposed_arima), n = 200)
  
  # Check if there is at least one extreme event
  has_low_extreme_event_proposed_arima <- any(simulated_data_proposed < low_threshold)
  num_low = sum(simulated_data_proposed < low_threshold)

  # Store the result
  has_low_extreme_event_vec_proposed_arima[i] <- has_low_extreme_event_proposed_arima
  proportion_proposed_arima_low = (num_low/200)
  proportion_proposed_arima_low_vec = c(proportion_proposed_arima_low_vec, proportion_proposed_arima_low)
}
print(proportion_proposed_arima_low_vec)
hist(proportion_proposed_arima_low_vec, main='proportion of all simulated observations below the low threshold')
print(sum(proportion_proposed_arima_low_vec<=0.1)/200)

# find actual numbers high and low 
num_high_actual = sum(data[,2] > 36)
num_high_actual/214

num_low_actual = sum(data[,2] < 20)
num_low_actual/214

# histograms of the proportions 
hist(proportion_arima_high_vec, main='proportion of all simulated observations above the high threshold')
print(sum(proportion_arima_high_vec<=0.1)/200)

hist(proportion_arima_low_vec, main='proportion of all simulated observations below the low threshold')
print(sum(proportion_arima_low_vec<=0.1)/200)

hist(proportion_proposed_arima_high_vec, main='proportion of all simulated observations above the high threshold')
print(sum(proportion_proposed_arima_high_vec<=0.1)/200)


