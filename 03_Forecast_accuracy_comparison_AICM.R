############################################################
# Diebold-Mariano Test
# Forecast Accuracy Comparison: VAR vs HTS
############################################################

# Set working directory
setwd("/Users/erickheredia/Library/CloudStorage/OneDrive-Personal/Documentos/Anahuac/8 trimestre/topicos avanzados series de tiempo/")

############################################################
# Load required packages
############################################################

library(data.table)

# Load forecast comparison dataset
y <- fread(file = "forecast aicm24 hie var.csv")
y <- na.omit(y)

# Install and load required packages
install.packages("vars")
library(vars)

dim(y)

# Attach column names for direct reference
attach(y)

# Load forecast package for the Diebold-Mariano test
library(forecast)

############################################################
# Example: Diebold-Mariano test for one series
############################################################

# Compute raw forecast errors
e_VAR <- T2IS - VAR_T2IS
e_jer <- T2IS - HIE_T2IS

# Apply the Diebold-Mariano test
# Alternative = "less" evaluates whether the VAR forecast errors
# are statistically smaller than the HTS forecast errors.
resultado_DM <- dm.test(
  e_VAR,
  e_jer,
  alternative = "less",
  h = 1,
  power = 2
)

print(resultado_DM)

############################################################
# Diebold-Mariano test for all bottom-level series
############################################################

# Load package to export results to Excel
library(writexl)

# Bottom-level AICM series
seriesNames <- c(
  "T1NL", "T1NS", "T1IL", "T1IS",
  "T2NL", "T2NS", "T2IL", "T2IS"
)

# Empty data frame to store the results
resultados_df <- data.frame(
  Serie = character(),
  DM = numeric(),
  p.value = numeric(),
  stringsAsFactors = FALSE
)

# Iterate over each series
for(s in seriesNames) {
  
  # Observed series
  actual <- get(s)
  
  # VAR forecasts
  var_model <- get(paste0("VAR_", s))
  
  # HTS forecasts
  hie_model <- get(paste0("HIE_", s))
  
  # Compute forecast errors
  e_VAR <- actual - var_model
  e_jer <- actual - hie_model
  
  # Apply the Diebold-Mariano test
  res_DM <- dm.test(
    e_VAR,
    e_jer,
    alternative = "less",
    h = 1,
    power = 2
  )
  
  # Extract the DM statistic and p-value
  DM_stat <- as.numeric(res_DM$statistic)
  p_val <- res_DM$p.value
  
  # Store results
  resultados_df <- rbind(
    resultados_df,
    data.frame(
      Serie = s,
      DM = DM_stat,
      p.value = p_val,
      stringsAsFactors = FALSE
    )
  )
}

############################################################
# Export results
############################################################

write_xlsx(
  resultados_df,
  path = "resultados_DM_2.xlsx"
)

cat("The results have been saved in 'resultados_DM_2.xlsx'.\n")