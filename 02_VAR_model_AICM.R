############################################################
# VAR Model Estimation for AICM Monthly Time Series
# Reference: https://cran.r-project.org/web/packages/vars/vars.pdf
############################################################

# Set working directory
setwd("/Users/erickheredia/Library/CloudStorage/OneDrive-Personal/Documentos/Anahuac/7 trimestre/series de tiempo/")

# Load required packages
library(data.table)

# Load and clean the dataset
y <- fread(file = "aicm24.csv")
y <- na.omit(y)

# Install and load the VAR package
install.packages("vars")
library(vars)

# Inspect dataset dimensions
dim(y)

# Attach column names for direct reference
attach(y)

# Define the estimation sample and selected AICM series
var_data <- y[51:144, c(3:10)]

# Estimate the VAR model
# p = 2: lag order
# type = "both": includes both constant and deterministic trend
# season = 12: includes monthly seasonal components
estimado <- VAR(
  var_data,
  p = 2,
  type = "both",
  season = 12,
  exogen = NULL,
  lag.max = NULL,
  ic = c("AIC", "HQ", "SC", "FPE")
)

# Inspect the estimation sample and model output
var_data
estimado
coef(estimado)
residuals(estimado)

# Stability condition:
# all roots of the characteristic polynomial must have modulus lower than one
roots(estimado, modulus = TRUE)

# Lag-order selection using information criteria
selection <- VARselect(
  var_data,
  lag.max = 2,
  type = "both"
)

print(selection)

# Residual serial correlation test
# The null hypothesis is no serial correlation.
# A p-value higher than alpha suggests that residuals behave as white noise.
ser11 <- serial.test(
  estimado,
  lags.pt = 16,
  type = "PT.asymptotic"
)

ser11

# Multivariate normality test of residuals
norm1 <- normality.test(estimado)
norm1$jb.mul

# Summary of each VAR equation
summary(estimado, equation = "T1NL")
summary(estimado, equation = "T1NS")
summary(estimado, equation = "T1IL")
summary(estimado, equation = "T1IS")
summary(estimado, equation = "T2NL")
summary(estimado, equation = "T2NS")
summary(estimado, equation = "T2IL")
summary(estimado, equation = "T2IS")

############################################################
# Five-year-ahead forecasts
############################################################

# Generate 60-month-ahead forecasts with 95% confidence intervals
yf <- predict(
  estimado,
  n.ahead = 60,
  ci = 0.95,
  dumvar = NULL
)

yf