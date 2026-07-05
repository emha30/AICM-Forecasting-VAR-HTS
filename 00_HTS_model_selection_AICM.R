############################################################
# Selection of Hierarchical Forecasting Specification
# AICM Monthly Time Series
############################################################

# Set working directory
setwd("/Users/erickheredia/Library/CloudStorage/OneDrive-Personal/Documentos/Anahuac/8 trimestre/topicos avanzados series de tiempo/")

############################################################
# Install and load required packages
############################################################

packages <- c("hts", "forecast", "lmtest", "openxlsx", "data.table")

for(pkg in packages) {
  if(!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

library(data.table)

############################################################
# Load data and construct the hierarchical time series
############################################################

D <- fread("aicm24.csv", header = TRUE)
D <- data.frame(D)

# Columns 3 to 10 contain the bottom-level AICM monthly series.
# The training sample runs from February 2015 to December 2019.

DM <- ts(
  D[86:144, c(3:10)],
  start = c(2015, 2),
  end = c(2019, 12),
  frequency = 12
)

# Alternative training sample:
# March 2016 to December 2019
# DM <- ts(D[99:144, c(3:10)], start = c(2016, 3), end = c(2019, 12), frequency = 12)

############################################################
# Define the hierarchical structure
############################################################

nodes <- list(2, c(2, 2), c(2, 2, 2, 2))

y <- hts(
  DM,
  nodes,
  characters = c(2, 1, 1)
)

# Forecast horizon: 60 months, equivalent to five years.
H <- 60

############################################################
# Define forecasting combinations to be evaluated
############################################################

# Reconciliation methods:
# comb  : optimal combination
# bu    : bottom-up
# mo    : middle-out
# tdgsa : top-down using gross historical averages
# tdgsf : top-down using gross historical forecasts
# tdfp  : top-down using forecast proportions

method_list <- c("comb", "bu", "mo", "tdgsa", "tdgsf", "tdfp")

# Base forecasting methods:
# ets   : exponential smoothing
# arima : ARIMA models
# rw    : random walk

fmethod_list <- c("ets", "arima", "rw")

############################################################
# Estimate all model combinations
############################################################

# This loop estimates all possible combinations between the
# reconciliation methods and base forecasting methods.
#
# In total, 18 models are evaluated:
# 6 reconciliation methods x 3 forecasting methods.

results_list <- list()

for(m in method_list) {
  for(fm in fmethod_list) {
    
    cat("Processing method:", m, "fmethod:", fm, "\n")
    
    try({
      
      fcasts <- forecast(
        y,
        h = H,
        method = m,
        level = 1,
        fmethod = fm,
        parallel = TRUE,
        keep.fitted = TRUE
      )
      
      ######################################################
      # Store forecast summary
      ######################################################
      
      sum_text <- paste(
        capture.output(summary(fcasts)),
        collapse = "\n"
      )
      
      ######################################################
      # Extract fitted values and compute residuals
      ######################################################
      
      # Bottom-level series are used to align observed values
      # with fitted values.
      
      orig_mat <- as.matrix(y$bts)
      fit_mat  <- as.matrix(fcasts$fitted)
      
      common_cols <- intersect(colnames(orig_mat), colnames(fit_mat))
      
      if(length(common_cols) == 0) {
        stop("No common columns were found between the original series and fitted values.")
      }
      
      orig_mat <- orig_mat[, common_cols, drop = FALSE]
      fit_mat  <- fit_mat[, common_cols, drop = FALSE]
      
      # Align observations according to the length of the fitted values.
      
      n_orig <- nrow(orig_mat)
      n_fit  <- nrow(fit_mat)
      
      if(n_fit == n_orig - 1) {
        
        orig_aligned <- orig_mat[-1, , drop = FALSE]
        
      } else if(n_fit < n_orig) {
        
        orig_aligned <- orig_mat[(n_orig - n_fit + 1):n_orig, , drop = FALSE]
        
      } else if(n_fit == n_orig) {
        
        orig_aligned <- orig_mat
        
      } else {
        
        stop("The original series contains fewer observations than the fitted values.")
        
      }
      
      residuals_matrix <- orig_aligned - fit_mat
      
      # The first bottom-level series is used for diagnostic testing.
      res <- residuals_matrix[, 1]
      
      ######################################################
      # Diagnostic tests
      ######################################################
      
      # Mean-zero test
      t_test_result <- paste(
        capture.output(t.test(res, mu = 0)),
        collapse = "\n"
      )
      
      # Homoscedasticity test
      time_index <- 1:length(res)
      
      bp_test_result <- paste(
        capture.output(bptest(res ~ time_index)),
        collapse = "\n"
      )
      
      # Serial correlation test
      lb_test_result <- paste(
        capture.output(Box.test(res, lag = 20, type = "Ljung-Box")),
        collapse = "\n"
      )
      
      # Normality test
      sw_test_result <- paste(
        capture.output(shapiro.test(res)),
        collapse = "\n"
      )
      
      ######################################################
      # Store results
      ######################################################
      
      key <- paste(m, fm, sep = "_")
      
      results_list[[key]] <- list(
        Method  = m,
        FMethod = fm,
        Summary = sum_text,
        T_Test  = t_test_result,
        BP_Test = bp_test_result,
        LB_Test = lb_test_result,
        SW_Test = sw_test_result
      )
      
    }, silent = TRUE)
  }
}

############################################################
# Function to split text output into tokens
############################################################

split_text_to_tokens <- function(text, fixed_cols) {
  
  lines <- unlist(strsplit(text, "\n"))
  rows <- list()
  line_number <- 1
  
  for(line in lines) {
    
    tokens <- strsplit(trimws(line), "\\s+")[[1]]
    
    row <- c(
      fixed_cols,
      Line = line_number,
      tokens
    )
    
    rows[[length(rows) + 1]] <- row
    line_number <- line_number + 1
  }
  
  return(rows)
}

############################################################
# Process forecast summaries
############################################################

summary_token_rows <- list()

for(key in names(results_list)) {
  
  res <- results_list[[key]]
  
  fixed_cols <- list(
    Combination = key,
    Method = res$Method,
    FMethod = res$FMethod
  )
  
  rows <- split_text_to_tokens(res$Summary, fixed_cols)
  summary_token_rows <- c(summary_token_rows, rows)
}

max_len_summary <- max(sapply(summary_token_rows, length))

summary_token_rows_padded <- lapply(summary_token_rows, function(row) {
  length(row) <- max_len_summary
  return(row)
})

df_summary_tokens <- as.data.frame(
  do.call(rbind, summary_token_rows_padded),
  stringsAsFactors = FALSE
)

num_tokens_summary <- max_len_summary - 4

colnames(df_summary_tokens)[1:4] <- c(
  "Combination",
  "Method",
  "FMethod",
  "Line"
)

if(num_tokens_summary > 0) {
  token_names <- paste0("Token", 1:num_tokens_summary)
  colnames(df_summary_tokens)[5:max_len_summary] <- token_names
}

############################################################
# Process diagnostic test results
############################################################

test_types <- c("T_Test", "BP_Test", "LB_Test", "SW_Test")

tests_token_rows <- list()

for(key in names(results_list)) {
  
  res <- results_list[[key]]
  
  for(test in test_types) {
    
    fixed_cols <- list(
      Combination = key,
      Method = res$Method,
      FMethod = res$FMethod,
      Test = test
    )
    
    rows <- split_text_to_tokens(res[[test]], fixed_cols)
    tests_token_rows <- c(tests_token_rows, rows)
  }
}

max_len_tests <- max(sapply(tests_token_rows, length))

tests_token_rows_padded <- lapply(tests_token_rows, function(row) {
  length(row) <- max_len_tests
  return(row)
})

df_tests_tokens <- as.data.frame(
  do.call(rbind, tests_token_rows_padded),
  stringsAsFactors = FALSE
)

num_tokens_tests <- max_len_tests - 5

colnames(df_tests_tokens)[1:5] <- c(
  "Combination",
  "Method",
  "FMethod",
  "Test",
  "Line"
)

if(num_tokens_tests > 0) {
  token_names <- paste0("Token", 1:num_tokens_tests)
  colnames(df_tests_tokens)[6:max_len_tests] <- token_names
}

############################################################
# Export results
############################################################

# These files contain the forecast summaries and diagnostic
# test outputs for all 18 model combinations.

write.xlsx(
  df_summary_tokens,
  file = "Resultados_Summary_Tokens.xlsx",
  sheetName = "Summary",
  rowNames = FALSE
)

write.xlsx(
  df_tests_tokens,
  file = "Resultados_Tests_Tokens.xlsx",
  sheetName = "Tests",
  rowNames = FALSE
)

cat("Process completed. Files 'Resultados_Summary_Tokens.xlsx' and 'Resultados_Tests_Tokens.xlsx' have been generated.\n")