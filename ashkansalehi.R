#DATA ANALYSIS PROJECT
#PROFESSOR ALEXEEV
#ASHKAN SALEHI SADAGHIANI

install.packages("stargazer")
library(stargazer)

setwd("C:/Users/asalehis/Desktop")
df=read.csv("project.csv")

reg1<- lm(SP~ GDP + EMP + Revenue, data=df)
summary(reg1)


install.packages("car")

library("car")
vif(reg1)



reg1<- lm(SP~ GDP + EMP  + Revenue, data=df)
summary(reg1)

regdum1<- lm(SP~ GDP + EMP  + Revenue + factor(State), data=df)
summary(regdum1)

reglog1<- lm(log(SP)~ log(GDP) + log(EMP)   + log(Revenue), data=df)
summary(reglog1)

regdum2<- lm(log(SP)~ log(GDP) + log(EMP) +  log(Revenue) + factor(State), data=df)
summary(regdum2)

AIC(reg1,regdum1, reglog1, regdum2)
BIC(reg1,regdum1, reglog1, regdum2)

vif(reg1)
vif(reglog1)








########################## PANEL DATA

### Use "plm" package
#Panel data set
dfp <- data.frame(df)

install.packages("plm")
library("plm")
pdf<-pdata.frame(dfp,index=c("State", "year"))
pdim(pdf)

pooled <-plm(log(SP)~ log(GDP) + log(EMP) +  log(Revenue) , data=pdf, model="pooling")
summary(pooled)
fem <-plm(log(SP)~ log(GDP) + log(EMP) +  log(Revenue) , data=pdf, model="within")
summary(fem)
#Do we need fixed effects
pFtest(fem,pooled )
fixef(fem)

rem <-plm(log(SP)~ log(GDP) + log(EMP) +  log(Revenue) , data=pdf, model="random")
summary(rem)
# Breusch-Pagan Lagrange Multiplier for RE. Null is no RE (OLS better)
plmtest(pooled, type=c("bp"))

# What to use REM or FEM?
#Hausman specification test 
#Ho: FEM is consistent, REM is efficient
#H1: REM is inconsistent

phtest(fem,rem)

################################################
#Heteroscedasticity
install.packages("lmtest")
library(lmtest)
#Breush-Pagan
BP<-bptest(log(SP)~ log(GDP) + log(EMP) +  log(Revenue), data=pdf, studentize= F)
print(BP)


#White's test
WT <- bptest(log(SP) ~ log(GDP)*log(EMP)*log(Revenue)+ I((log(GDP))^2) +I((log(EMP))^2) + I((log(Revenue))^2), data=pdf, studentize= F)
print(WT)

#################################

df$logGDP=log(df$GDP)
df$logEMP=log(df$EMP)
df$logRevenue=log(df$Revenue)

plot(df$logGDP , (rem$residuals) )
plot(df$logEMP , (rem$residuals) )
plot(df$logRevenue , (rem$residuals) )
###############################################################

#WLS transformation - log

wls1= lm(log(SP)/log(GDP) ~ I(1/log(GDP)) + I(log(EMP)/log(GDP)) + I(log(Revenue)/log(GDP)), data=pdf )
summary(wls1)

wls_WT1=lm(I(resid(wls1)^2) ~ wls1$fitted.values + I(wls1$fitted.values^2), data=pdf)
chi2WT1 = summary(wls_WT1)$r.squared*1800
pchisq(chi2WT1, df=2, lower.tail= FALSE)




wls2= lm(log(SP)*log(GDP) ~ log(GDP) + I(log(EMP)*log(GDP)) + I(log(Revenue)*log(GDP)), data=pdf )
summary(wls2)

wls_WT2=lm(I(resid(wls2)^2) ~ wls2$fitted.values + I(wls2$fitted.values^2), data=pdf)
chi2WT2 = summary(wls_WT2)$r.squared*1800
pchisq(chi2WT2, df=2, lower.tail= FALSE)

#########################################################

#WLS transformation

wls1= lm(SP/GDP ~ I(1/GDP) + I(EMP/GDP) + I(Revenue/GDP), data=pdf )
summary(wls1)

wls_WT1=lm(I(resid(wls1)^2) ~ wls1$fitted.values + I(wls1$fitted.values^2), data=pdf)
chi2WT1 = summary(wls_WT1)$r.squared*1800
pchisq(chi2WT1, df=2, lower.tail= FALSE)



wls2= lm(SP*GDP ~ GDP + I(EMP*GDP) + I(Revenue*GDP), data=pdf )
summary(wls2)

wls_WT2=lm(I(resid(wls2)^2) ~ wls2$fitted.values + I(wls2$fitted.values^2), data=pdf)
chi2WT2 = summary(wls_WT2)$r.squared*1800
pchisq(chi2WT2, df=2, lower.tail= FALSE)

################################################################






#Wooldridge test for serial correlation (Breusch Godfrey for panel data)

rem <-plm(log(SP)~ log(GDP) + log(EMP) + log(Revenue), data=pdf, model="random")
pbgtest(rem)
pbgtest(rem, order=1)
pbgtest(rem, order=5)


#Durbin Watson test for panel data

pdwtest(log(SP)~ log(GDP) + log(EMP) + log(Revenue), data=pdf, model="random")


##################################################
### log
### Use "plm" package
#Panel data set
dfp <- data.frame(df)

install.packages("plm")
library("plm")
pdf<-pdata.frame(dfp,index=c("State", "year"))
pdim(pdf)

pooled <-plm(log(SP)~ log(GDP) + log(EMP)   + log(Revenue), data=pdf, model="pooling")
fem <-plm(log(SP)~ log(GDP) + log(EMP)   + log(Revenue), data=pdf, model="within")
summary(fem)
#Do we need fixed effects
pFtest(fem,pooled )
fixef(fem)

rem <-plm(log(SP)~ log(GDP) + log(EMP)   + log(Revenue), data=pdf, model="random")
summary(rem)
##############################################################

#granger causality
library(lmtest)
pdf<-pdata.frame(dfp,index=c("State", "year"), drop.index=FALSE)


pgrt1=pgrangertest(log(Revenue) ~ log(SP) ,order=1L, data=pdf, test= "Zbar")
pgrt2=pgrangertest(log(Revenue) ~ log(SP) ,order=2L, data=pdf, test= "Zbar")
pgrt3=pgrangertest(log(Revenue) ~ log(SP) ,order=3L, data=pdf, test= "Zbar")

pgrt1$indgranger
pgrt2$indgranger
pgrt3$indgranger


pgrt11=pgrangertest(log(SP) ~log(Revenue)  ,order=1L, data=pdf, test= "Zbar")
pgrt22=pgrangertest(log(SP) ~log(Revenue) ,order=2L, data=pdf, test= "Zbar")
pgrt33=pgrangertest(log(SP) ~log(Revenue) ,order=3L, data=pdf, test= "Zbar")
pgrt44=pgrangertest(log(SP) ~log(Revenue) ,order=4L, data=pdf, test= "Zbar")
pgrt55=pgrangertest(log(SP) ~log(Revenue) ,order=5L, data=pdf, test= "Zbar")

pgrt11$indgranger
pgrt22$indgranger
pgrt33$indgranger
pgrt44$indgranger
pgrt55$indgranger




