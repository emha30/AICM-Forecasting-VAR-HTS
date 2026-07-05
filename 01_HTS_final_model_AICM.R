############################################################
# Hierarchical Time Series Forecasting (HTS)
############################################################

# Set working directory
setwd("/Users/erickheredia/Library/CloudStorage/OneDrive-Personal/Documentos/Anahuac/8 trimestre/topicos avanzados series de tiempo/")

############################################################
# Install and load required packages
############################################################

InsPack <- function(pack) {
  if (!(pack %in% rownames(installed.packages()))) {
    print(paste("Installing", pack))
    install.packages(pack)
  }
}

InsPack("dygraphs")
library(dygraphs)

InsPack("hts")
library(hts)

InsPack("data.table")
library(data.table)

############################################################
# Load data
############################################################

D <- fread("aicm24.csv", head = TRUE)
D <- data.frame(D)

attach(D)

############################################################
# Construct the monthly time series
# Training period:
# February 2015 - December 2019
############################################################

DM <- ts(
  D[86:144, c(3:10)],
  start = c(2015, 2),
  end = c(2019, 12),
  frequency = 12
)

# Alternative training sample
# DM <- ts(D[,3:10], start = c(2012,3), end = c(2019,12), frequency = 12)

# Verify dimensions
dim(DM)

############################################################
# Define the hierarchical structure
############################################################

# Hierarchy:
#
#                Total
#              /       \
#            T1         T2
#          /   \      /   \
#        T1I  T1N   T2I  T2N
#       /  \  /  \  /  \  /  \
#    T1IL T1IS T1NL T1NS T2IL T2IS T2NL T2NS

nodes <- list(
  2,
  c(2, 2),
  c(2, 2, 2, 2)
)

y <- hts(
  DM,
  nodes,
  characters = c(2, 1, 1)
)

############################################################
# Visualize the hierarchy
############################################################

plot(y, levels = 1)
plot(y, levels = 2)
plot(y, levels = 3)
plot(y, levels = c(1, 2, 3))

# Display hierarchy information
print(y)

# Aggregation matrix
smatrix(y)

# Display all hierarchical series
allts(y)

############################################################
# Forecast settings
############################################################

H <- 60

# Available reconciliation methods:
#
# "comb"  : Optimal combination
# "bu"    : Bottom-up
# "mo"    : Middle-out
# "tdfp"  : Top-down (forecast proportions)
# "tdgsa" : Top-down (gross historical averages)
# "tdgsf" : Top-down (gross historical forecast)

############################################################
# Estimate reconciled hierarchical forecasts
############################################################

fcasts1.bu <- forecast(
  y,
  h = H,
  method = "comb",
  level = 1,
  fmethod = "ets",
  parallel = TRUE,
  keep.fitted = TRUE
)

############################################################
# Extract reconciled forecasts
############################################################

# aggts() returns the reconciled forecasts for every aggregation
# level of the hierarchy.
#
# This object (aggts4) contains the forecast values reported
# throughout the empirical analysis.

aggts4 <- aggts(fcasts1.bu)

aggts4

# Example:
# aggts4[1:10,]

summary(fcasts1.bu)

############################################################
# Residual analysis
############################################################

# Extract observed hierarchical series
series_originales <- allts(y)

# Extract fitted values from the HTS model
valores_ajustados <- fcasts1.bu$fitted

# Convert to matrices
orig_mat <- as.matrix(series_originales)
fit_mat  <- as.matrix(valores_ajustados)

# Verify dimensions
cat("Original series dimensions:", dim(orig_mat), "\n")
cat("Fitted values dimensions:", dim(fit_mat), "\n")

# Verify column names
cat("Original series:", colnames(orig_mat), "\n")
cat("Fitted series:", colnames(fit_mat), "\n")

# Align common columns
common_cols <- intersect(colnames(orig_mat), colnames(fit_mat))

if (length(common_cols) == 0) {
  stop("No common columns found.")
}

orig_mat <- orig_mat[, common_cols, drop = FALSE]
fit_mat  <- fit_mat[, common_cols, drop = FALSE]

# Align observations
n_orig <- nrow(orig_mat)
n_fit  <- nrow(fit_mat)

cat("Original observations:", n_orig, "\n")
cat("Fitted observations:", n_fit, "\n")

if (n_fit == n_orig - 1) {
  
  orig_aligned <- orig_mat[-1, , drop = FALSE]
  
} else if (n_fit < n_orig) {
  
  orig_aligned <- orig_mat[(n_orig - n_fit + 1):n_orig, , drop = FALSE]
  
} else if (n_fit == n_orig) {
  
  orig_aligned <- orig_mat
  
} else {
  
  stop("Original series contains fewer observations than fitted values.")
  
}

cat("Aligned dimensions:", dim(orig_aligned), "vs", dim(fit_mat), "\n")

# Compute residuals
residuales <- orig_aligned - fit_mat

# Display the first residuals
head(residuales[, 1])

############################################################
# Residual diagnostic tests
############################################################

# Select the first series
res <- residuales[, 1]

# Mean equal to zero
t_test_result <- t.test(res, mu = 0)

cat("Mean zero test\n")
print(t_test_result)

# Homoscedasticity
library(lmtest)

time_index <- 1:length(res)

bp_test_result <- bptest(res ~ time_index)

cat("\nBreusch-Pagan test\n")
print(bp_test_result)

# Serial independence
lb_test_result <- Box.test(
  res,
  lag = 20,
  type = "Ljung-Box"
)

cat("\nLjung-Box test\n")
print(lb_test_result)

# Normality
sw_test_result <- shapiro.test(res)

cat("\nShapiro-Wilk test\n")
print(sw_test_result)

############################################################
# Forecast plots
############################################################

plot(fcasts1.bu, include = 5)

plot(
  fcasts1.bu,
  include = 5,
  levels = c(0, 2)
)

fcasts1.bu %>%
  aggts(levels = 0:2) %>%
  autoplot(facet = FALSE)