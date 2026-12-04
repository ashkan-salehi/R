# ==============================================================================
# DATA ANALYSIS PROJECT
# PROFESSOR ALEXEEV
# ASHKAN SALEHI SADAGHIANI
# ==============================================================================

# ------------------------------------------------------------------------------
# SETUP, PACKAGE INSTALLATION & DATA LOADING
# ------------------------------------------------------------------------------
# Install and load 'stargazer' (for formatting clean regression tables)
install.packages("stargazer")
library(stargazer)

# Set working directory to the folder containing the dataset and read CSV into 'df'
setwd("C:/Users/asalehis/Desktop")
df=read.csv("project.csv")


# ------------------------------------------------------------------------------
# INITIAL OLS REGRESSION & MULTICOLLINEARITY CHECK (VIF)
# ------------------------------------------------------------------------------
# Estimate baseline linear Ordinary Least Squares (OLS) model:
# Dependent variable: SP | Independent variables: GDP, EMP, Revenue
reg1<- lm(SP~ GDP + EMP + Revenue, data=df)
summary(reg1)

# Install and load 'car' (Companion to Applied Regression) to check multicollinearity
install.packages("car")
library("car")

# Compute Variance Inflation Factors (VIF) for reg1
# Rule of thumb: VIF > 5 or 10 signals high multicollinearity among predictors
vif(reg1)


# ------------------------------------------------------------------------------
# FUNCTIONAL FORM & FIXED-EFFECTS SPECIFICATION COMPARISON (OLS)
# ------------------------------------------------------------------------------
# Re-estimate baseline linear OLS model (levels specification without state dummies)
reg1<- lm(SP~ GDP + EMP  + Revenue, data=df)
summary(reg1)


# Linear OLS with State dummy variables (Least Squares Dummy Variable / LSDV model)
# Controls for unobserved, time-invariant differences across states
regdum1<- lm(SP~ GDP + EMP  + Revenue + factor(State), data=df)
summary(regdum1)

# Log-log OLS specification (coefficients represent elasticities: % change in SP for 1% change in X)
reglog1<- lm(log(SP)~ log(GDP) + log(EMP)   + log(Revenue), data=df)
summary(reglog1)

# Log-log OLS specification with State dummy variables
regdum2<- lm(log(SP)~ log(GDP) + log(EMP) +  log(Revenue) + factor(State), data=df)
summary(regdum2)


# Compare model fit across all four OLS specifications using AIC and BIC
# Lower AIC/BIC values indicate better trade-off between goodness-of-fit and model complexity
# (Note: Compare levels models to levels models and log models to log models directly)
AIC(reg1,regdum1, reglog1, regdum2)
BIC(reg1,regdum1, reglog1, regdum2)

# Compare multicollinearity (VIF) in the linear vs. log-linear models
vif(reg1)
vif(reglog1)








# ------------------------------------------------------------------------------
# PANEL DATA ESTIMATION (POOLED OLS, FIXED EFFECTS & RANDOM EFFECTS)
# ------------------------------------------------------------------------------
# Convert raw data frame into a panel data frame indexed by entity ('State') and time ('year')

dfp <- data.frame(df)
install.packages("plm")
library("plm")
pdf<-pdata.frame(dfp,index=c("State", "year"))

# Inspect panel dimensions (number of states 'n', time periods 'T', total observations 'N', balance)
pdim(pdf)

#  Pooled OLS model (ignores panel structure; assumes common intercept across all states)
pooled <-plm(log(SP)~ log(GDP) + log(EMP) +  log(Revenue) , data=pdf, model="pooling")
summary(pooled)

#  Fixed Effects (FE / "within") model (allows each state to have its own intercept)
fem <-plm(log(SP)~ log(GDP) + log(EMP) +  log(Revenue) , data=pdf, model="within")
summary(fem)

# F-test comparing Fixed Effects vs. Pooled OLS:
# H0: All state-specific intercepts are equal (Pooled OLS is adequate)
# H1: State fixed effects are jointly significant (use Fixed Effects over Pooled OLS)
pFtest(fem,pooled )

# Extract and display the estimated state-specific fixed intercepts
fixef(fem)

#  Random Effects (RE) model (treats state-specific effects as random variables uncorrelated with X)
rem <-plm(log(SP)~ log(GDP) + log(EMP) +  log(Revenue) , data=pdf, model="random")
summary(rem)


# Breusch-Pagan Lagrange Multiplier (LM) test for Random Effects:
# H0: Variance of state-specific random effects is zero (Pooled OLS is better)
# H1: Significant panel variance exists (Random Effects is preferred over Pooled OLS)
plmtest(pooled, type=c("bp"))

# Hausman Specification Test (Fixed Effects vs. Random Effects):
# H0: Both FEM and REM are consistent, and REM is efficient (prefer REM)
# H1: REM is inconsistent because state effects correlate with regressors (prefer FEM)
phtest(fem,rem)



# ------------------------------------------------------------------------------
# DIAGNOSTIC TESTING: HETEROSCEDASTICITY
# ------------------------------------------------------------------------------
install.packages("lmtest")
library(lmtest)

# Breusch-Pagan test for heteroscedasticity (non-constant error variance):
# H0: Homoscedasticity (constant error variance) | H1: Heteroscedasticity
BP<-bptest(log(SP)~ log(GDP) + log(EMP) +  log(Revenue), data=pdf, studentize= F)
print(BP)


# White's test for general heteroscedasticity (includes squared terms and interactions)
# H0: Homoscedasticity | H1: Unrestricted heteroscedasticity
WT <- bptest(log(SP) ~ log(GDP)*log(EMP)*log(Revenue)+ I((log(GDP))^2) +I((log(EMP))^2) + I((log(Revenue))^2), data=pdf, studentize= F)
print(WT)


# Create log-transformed columns in 'df' to visually inspect Random Effects residuals
df$logGDP=log(df$GDP)
df$logEMP=log(df$EMP)
df$logRevenue=log(df$Revenue)


# Residual scatter plots: fan/cone shapes or systematic patterns indicate heteroscedasticity
plot(df$logGDP , (rem$residuals) )
plot(df$logEMP , (rem$residuals) )
plot(df$logRevenue , (rem$residuals) )
 

# ------------------------------------------------------------------------------
# WEIGHTED LEAST SQUARES (WLS) TRANSFORMATIONS TO CORRECT HETEROSCEDASTICITY
# ------------------------------------------------------------------------------
# 6A. WLS on Log-Transformed Model (assuming error variance is proportional to log(GDP)^2)
# Divide every term in the log-log equation by log(GDP)
wls1= lm(log(SP)/log(GDP) ~ I(1/log(GDP)) + I(log(EMP)/log(GDP)) + I(log(Revenue)/log(GDP)), data=pdf )
summary(wls1)

# Auxiliary regression for White's test on wls1 residuals (LM statistic = N * R^2, here N = 1800)
wls_WT1=lm(I(resid(wls1)^2) ~ wls1$fitted.values + I(wls1$fitted.values^2), data=pdf)
chi2WT1 = summary(wls_WT1)$r.squared*1800
pchisq(chi2WT1, df=2, lower.tail= FALSE)


# Alternative WLS weighting on Log-Transformed Model (multiplying through by log(GDP))
wls2= lm(log(SP)*log(GDP) ~ log(GDP) + I(log(EMP)*log(GDP)) + I(log(Revenue)*log(GDP)), data=pdf )
summary(wls2)


# White's test p-value check on wls2 residuals
wls_WT2=lm(I(resid(wls2)^2) ~ wls2$fitted.values + I(wls2$fitted.values^2), data=pdf)
chi2WT2 = summary(wls_WT2)$r.squared*1800
pchisq(chi2WT2, df=2, lower.tail= FALSE)

# 6B. WLS on Levels Model (assuming error variance is proportional to GDP^2)
# Divide every term in the linear equation by GDP
wls1= lm(SP/GDP ~ I(1/GDP) + I(EMP/GDP) + I(Revenue/GDP), data=pdf )
summary(wls1)

# White's test p-value check on levels wls1 residuals
wls_WT1=lm(I(resid(wls1)^2) ~ wls1$fitted.values + I(wls1$fitted.values^2), data=pdf)
chi2WT1 = summary(wls_WT1)$r.squared*1800
pchisq(chi2WT1, df=2, lower.tail= FALSE)


# Alternative WLS weighting on Levels Model (multiplying through by GDP)
wls2= lm(SP*GDP ~ GDP + I(EMP*GDP) + I(Revenue*GDP), data=pdf )
summary(wls2)

# White's test p-value check on levels wls2 residuals
wls_WT2=lm(I(resid(wls2)^2) ~ wls2$fitted.values + I(wls2$fitted.values^2), data=pdf)
chi2WT2 = summary(wls_WT2)$r.squared*1800
pchisq(chi2WT2, df=2, lower.tail= FALSE)


# ------------------------------------------------------------------------------
# DIAGNOSTIC TESTING: SERIAL CORRELATION (AUTOCORRELATION) IN PANEL DATA
# ------------------------------------------------------------------------------
# Re-estimate Random Effects model to test idiosyncratic errors for serial correlation
rem <-plm(log(SP)~ log(GDP) + log(EMP) + log(Revenue), data=pdf, model="random")

# Breusch-Godfrey / Wooldridge test for serial correlation in panel models:
# H0: No serial correlation in idiosyncratic errors | H1: Serial correlation present
pbgtest(rem)
pbgtest(rem, order=1)
pbgtest(rem, order=5)


# Panel Durbin-Watson test for first-order serial correlation
# Values substantially below 2 indicate positive serial correlation
pdwtest(log(SP)~ log(GDP) + log(EMP) + log(Revenue), data=pdf, model="random")


# ------------------------------------------------------------------------------
# PANEL MODEL RE-ESTIMATION (CLEAN REBUILD OF POOLED, FE & RE)
# ------------------------------------------------------------------------------
# Rebuild panel data frame and re-estimate Pooled OLS, Fixed Effects, and Random Effects
# to ensure clean objects in memory prior to causality analysis
dfp <- data.frame(df)

install.packages("plm")
library("plm")
pdf<-pdata.frame(dfp,index=c("State", "year"))
pdim(pdf)

pooled <-plm(log(SP)~ log(GDP) + log(EMP)   + log(Revenue), data=pdf, model="pooling")
fem <-plm(log(SP)~ log(GDP) + log(EMP)   + log(Revenue), data=pdf, model="within")
summary(fem)


# Re-verify joint significance of state fixed effects and inspect individual state intercepts
pFtest(fem,pooled )
fixef(fem)

rem <-plm(log(SP)~ log(GDP) + log(EMP)   + log(Revenue), data=pdf, model="random")
summary(rem)


# ------------------------------------------------------------------------------
# PANEL GRANGER CAUSALITY TESTS (DUMITRESCU-HURLIN / Z-BAR STATISTIC)
# ------------------------------------------------------------------------------
library(lmtest)

# Re-create panel data frame keeping index columns ('State', 'year') visible in the data
pdf<-pdata.frame(dfp,index=c("State", "year"), drop.index=FALSE)

# Direction 1: Does log(SP) Granger-cause log(Revenue)?
# H0: log(SP) does not Granger-cause log(Revenue) for any state
# H1: log(SP) Granger-causes log(Revenue) for at least one state (tested across lags 1, 2, 3)
pgrt1=pgrangertest(log(Revenue) ~ log(SP) ,order=1L, data=pdf, test= "Zbar")
pgrt2=pgrangertest(log(Revenue) ~ log(SP) ,order=2L, data=pdf, test= "Zbar")
pgrt3=pgrangertest(log(Revenue) ~ log(SP) ,order=3L, data=pdf, test= "Zbar")

# Extract state-by-state (individual) Granger causality test statistics for lags 1 to 3
pgrt1$indgranger
pgrt2$indgranger
pgrt3$indgranger

# Direction 2: Does log(Revenue) Granger-cause log(SP)?
# H0: log(Revenue) does not Granger-cause log(SP) for any state (tested across lags 1 to 5)
pgrt11=pgrangertest(log(SP) ~log(Revenue)  ,order=1L, data=pdf, test= "Zbar")
pgrt22=pgrangertest(log(SP) ~log(Revenue) ,order=2L, data=pdf, test= "Zbar")
pgrt33=pgrangertest(log(SP) ~log(Revenue) ,order=3L, data=pdf, test= "Zbar")
pgrt44=pgrangertest(log(SP) ~log(Revenue) ,order=4L, data=pdf, test= "Zbar")
pgrt55=pgrangertest(log(SP) ~log(Revenue) ,order=5L, data=pdf, test= "Zbar")

# Extract state-by-state (individual) Granger causality test statistics for lags 1 to 5
pgrt11$indgranger
pgrt22$indgranger
pgrt33$indgranger
pgrt44$indgranger
pgrt55$indgranger




