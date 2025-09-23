library(quantreg)

#Read data
data <- read.csv(file = "Bikes.csv")
str(data)

################ Linear regression #############
linear_model <- lm(cnt ~ season + workingday + weathersit +
                     atemp + yr + windspeed, data = data, x = TRUE)

summary(linear_model)
plot(linear_model)


#################### Poisson regression ##################

model_pois <- glm(cnt ~ season + yr + mnth + holiday + weekday +
                    workingday + weathersit + atemp + hum + windspeed,
                  data = data, family = poisson())

summary(model_pois)

plot(model_pois)

############# Quantile regression #############

tau <- c(0.05, 0.5, 0.95)
quantile_model <- rq(cnt ~ season + workingday + weathersit +
                      atemp + yr + windspeed, tau = tau, data = data)
summary(quantile_model)

#### Comparison
#RSS
sum((linear_model$residuals)^2)
sum((quantile_model$residuals[1])^2)
sum((quantile_model$residuals[2])^2)
sum((quantile_model$residuals[3])^2)

summary(quantile_model)
summary(linear_model)

#### Kvalita QR modelu pre tau = 0.95 ######
y_bar <- sum(data[, 'cnt'])
y <- data[, 'cnt']
y_hat <- y - quantile_model$residuals[,3]
tau <- 0.95
V_0 <- 0
V_1 <- 0

for (i in 1:length(data[, 'cnt']))
{
  if (y[i] >= y_hat[i])
  {
    V_0 <- V_0 + tau*abs(y[i]-y_hat[i])
  }
  if (y[i] < y_hat[i])
  {
    V_0 <- V_0 + (1-tau)*abs(y[i]-y_hat[i])
  }
  if (y[i] >= y_bar)
  {
    V_1 <- V_1 + tau*abs(y[i]-y_bar)
  }
  if (y[i] < y_bar)
  {
    V_1 <- V_1 + (1-tau)*abs(y[i]-y_bar)
  }
}

pseudo_R <- 1 - V_0/V_1

##submodel
quantile_model_2 <- rq(cnt ~ season + workingday + weathersit +
                       atemp + yr, tau = tau, data = data)
#Quality QR_2 model for tau = 0.95 
y <- data[, 'cnt']
y_hat <- y - quantile_model_2$residuals
y_bar <- sum(data[, 'cnt'])
V_0 <- 0
V_1 <- 0

for (i in 1:length(data[, 'cnt']))
{
  if (y[i] >= y_hat[i])
  {
    V_0 <- V_0 + tau*abs(y[i]-y_hat[i])
  }
  if (y[i] < y_hat[i])
  {
    V_0 <- V_0 + (1-tau)*abs(y[i]-y_hat[i])
  }
  if (y[i] >= y_bar)
  {
    V_1 <- V_1 + tau*abs(y[i]-y_bar)
  }
  if (y[i] < y_bar)
  {
    V_1 <- V_1 + (1-tau)*abs(y[i]-y_bar)
  }
}

pseudo_R_2 <- 1 - V_0/V_1