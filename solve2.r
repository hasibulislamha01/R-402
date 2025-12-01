# reading data
#install.packages("readr")
library(readr)
dat <- read_csv("C:\\Users\\Admin\\Downloads\\Data-B.csv")

#####Create Censoring Variables#######
dat$censord[dat$Turnover ==1]<-1
dat$censord[dat$Turnover ==0|dat$Turnover ==2]<-0


####Specify Kaplan-Meier Analysis Model
#install.packages("survival")
library(survival)
km_fit1<-survfit(Surv(LOS, censord)~1, data=dat, type="kaplan-meier")
print(km_fit1)
summary(km_fit1)
plot(km_fit1)

Race <- as.factor(dat$Turnover)
km_fit3<-survfit(Surv(LOS, censord)~Race, data=dat, type="kaplan-meier")
print(km_fit3)
summary(km_fit3)
plot(km_fit3)

####install package 
#install.packages("survminer")
library(survminer)
#install.packages("ggplot2")
library(ggplot2)
#install.packages("stringr")
library(stringr)
ggsurvplot(km_fit3, data=dat, risk.table=TRUE, conf.int=TRUE, ggtheme=theme_minimal())

#---------- COX PROPORTIONAL HAZARD MODEL ----------------#
coxph<-coxph(Surv(LOS,censord)~Race, data = dat)
summary(coxph)