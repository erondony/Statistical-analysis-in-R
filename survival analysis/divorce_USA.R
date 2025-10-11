#kniznice
library(readxl)
library(survminer)
library(survival)

#Nacitanie dat
data <- read_excel("C:/Users/Dmytro/Desktop/University/Survival analysis/Data.xlsx")
attach(data)

#Kaplanov-Mierov odhad
div <- Surv(rep(0, length(data$Years)), data$Years, data$Divorce)
fit <- survfit(div ~ 1, data=data)

#Graf funkcie prezitia
ggsurvplot(fit, data=data, risk.table = TRUE, pval = FALSE, conf.int = TRUE)

#Log-rank test
fit2 <- survfit(div ~ couple, data=data)

ggsurvplot(fit2, data=data, risk.table = TRUE, pval = FALSE, conf.int = TRUE, 
           break.time.by = 5, ggtheme = theme_light(), 
           risk.table.y.text.col = TRUE, risk.table.y.text = FALSE,
           conf.int.style = "step", surv.median.line = "hv",  
           risk.table.height = 0.25,              
           ncensor.plot = TRUE, ncensor.plot.title = "Number of censorings",          
           ncensor.plot.height = 0.25)

#V Rku sa mi nepodarilo vypocitat p-value log-rank testu 
#(ukazuje mi error, vyrisit ktory mi sa nepodarilo). Preto
#p-value musiel som ratat v Python pomocou kniznicy lifelines.

#P-value = 0.0009448659431033794


#Coxov model
levels(strata(couple))
levels(strata(Education))

data$couple <- as.factor(data$couple)
data$Education <- as.factor(data$Education)

fit3 <- coxph(div ~ couple + Education, data=data)
summary(fit3)

#Testovanie PH predpokladu
res.cox <- coxph(div ~ couple + Education, data=data)
res.cox
test.ph <- cox.zph(res.cox)
test.ph
ggcoxzph(test.ph)