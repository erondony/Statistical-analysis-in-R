#install.packages("urca")
#install.packages("astsa")
#install.packages("tseries")

library(urca)
library(astsa)
library(tseries)

load("currencies.Rdata")

str(KRW)
plot(KRW)

n <- length(KRW)
last7 <- ts(KRW[(n-6):n, ])
KRW <- ts(KRW[1:(n-6), ])

adf.test(KRW, lag=5, alternative = "stationary")

KRW_diff <- diff(KRW)
adf.test(KRW_diff, alternative = "stationary")

plot(diff(KRW))
abline(h = mean(diff(KRW)), col = "red")

acf(KRW_diff, main = "ACF")
pacf(KRW_diff, main = "PACF")

pdf(NULL)  # send plots to nowhere
invisible(capture.output(
    model11 <- sarima(KRW, 1, 1, 1),
    model12 <- sarima(KRW, 1, 1, 2), 
    model13 <- sarima(KRW, 1, 1, 3),
    model21 <- sarima(KRW, 2, 1, 1),
    model22 <- sarima(KRW, 2, 1, 2),
    model23 <- sarima(KRW, 2, 1, 3),
    model31 <- sarima(KRW, 3, 1, 1), 
    model32 <- sarima(KRW, 3, 1, 2), 
    model33 <- sarima(KRW, 3, 1, 3)
))
dev.off()

lag <- round(log(length(KRW)))
lag

Box.test(model11$fit$residuals, lag = 5, type = "Ljung-Box", fitdf = 2)
Box.test(model12$fit$residuals, lag = 5, type = "Ljung-Box", fitdf = 3)
Box.test(model13$fit$residuals, lag = 5, type = "Ljung-Box", fitdf = 4)
Box.test(model21$fit$residuals, lag = 5, type = "Ljung-Box", fitdf = 3)
Box.test(model22$fit$residuals, lag = 5, type = "Ljung-Box", fitdf = 4)
Box.test(model23$fit$residuals, lag = 5, type = "Ljung-Box", fitdf = 5)
Box.test(model31$fit$residuals, lag = 5, type = "Ljung-Box", fitdf = 4)
Box.test(model32$fit$residuals, lag = 5, type = "Ljung-Box", fitdf = 5)
Box.test(model33$fit$residuals, lag = 5, type = "Ljung-Box", fitdf = 6)

model11$ICs["BIC"]
model12$ICs["BIC"]
model13$ICs["BIC"]
model21$ICs["BIC"]
model22$ICs["BIC"]
model31$ICs["BIC"]

#stationary
abs(polyroot(c(1,  -0.1511, -0.1443)))

#invertability
abs(polyroot(c(1, -0.2412, 0.1274, -0.3268)))

KRW_pred <- sarima.for(KRW, 7, 3, 1, 3)$pred

#intervaly spolahlivosti
Lower_int <- sarima.for(KRW, 7, 3, 1, 3)$pred -  sarima.for(KRW, 7, 3, 1, 3)$se
Upper_int <- sarima.for(KRW, 7, 3, 1, 3)$pred +  sarima.for(KRW, 7, 3, 1, 3)$se

x <- c(1,2,3,4,5,6,7)
#Graf
plot(x, KRW_pred, col='red', type='l', ylim = c(1340, 1420))
lines(x, Lower_int, col='green')
lines(x, Upper_int, col='green')
lines(x, last7, col='blue')
legend("topright", legend = c('prediction', 'credibility interval', 'real value'), 
       col=c('red', 'green', 'blue'), lty = 1:1, text.width = 2, cex=0.6)

sqrt(mean(c(KRW_pred[1:7] - last7[1:7])^2))