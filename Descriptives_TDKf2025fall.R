##############################################
# Thesis: Volatility Analysis Preparation
# Author: Péter Lemnyi
##############################################

# --- Load packages ---
library(moments)
library(tseries)
library(readxl)
library(xts)
library(pracma)
library(forecast)
library(FinTS)

# --- Load data ---
setwd("C:/Users/Dell/Desktop/EKÖP/Adatok")
database <- read_excel("Data.xlsx", sheet = "Finale")
date <- as.POSIXct(database$Date, format = "%d.%m.%Y")
data <- xts(database[, -1], order.by = date)

# --- Handle missing values ---
data <- na.approx(data)

# --- Compute log returns ---
returns <- diff(log(data))
returns <- returns[-1, ]
returns <- na.approx(returns)
colnames(returns) <- c("Brent", "WTI", "Ural", "Ina", "MOL",
                       "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen")

sum(is.na(returns))

returns_df <- as.data.frame(returns)

################################################
# Descriptive Statistics (Rounded to 3 Decimals)
################################################

# --- Load required packages ---
library(moments)
library(tseries)
library(urca)

# --- Initialize table ---
summary_table <- data.frame(
  Variable = character(),
  Mean = numeric(),
  Variance = numeric(),
  SD = numeric(),              
  Skewness = numeric(),
  Kurtosis = numeric(),
  JarqueBera_p = numeric(),
  ADF_p = numeric(),
  KPSS_p = numeric(),
  stringsAsFactors = FALSE
)

# --- Helper function to add significance stars ---
add_stars <- function(p) {
  if (is.na(p)) return("")
  if (p < 0.01) return("***")
  else if (p < 0.05) return("**")
  else if (p < 0.1) return("*")
  else return("")
}

# --- Loop through each variable ---
for (colname in names(returns_df)) {
  x <- na.omit(returns_df[[colname]])
  
  Mean        <- mean(x)
  Variance    <- var(x)
  SD          <- sd(x)
  Skewness    <- skewness(x)
  Kurtosis    <- kurtosis(x)
  JB_pvalue   <- jarque.bera.test(x)$p.value
  ADF_pvalue  <- adf.test(x, alternative = "stationary")$p.value
  KPSS_pvalue <- suppressWarnings(kpss.test(x, null = "Level")$p.value)
  
  summary_table <- rbind(summary_table, data.frame(
    Variable = colname,
    Mean = Mean,
    Variance = Variance,
    SD = SD,
    Skewness = Skewness,
    Kurtosis = Kurtosis,
    JarqueBera_p = JB_pvalue,
    ADF_p = ADF_pvalue,
    KPSS_p = KPSS_pvalue
  ))
}

# --- Add significance stars ---
summary_table$JB_sig   <- sapply(summary_table$JarqueBera_p, add_stars)
summary_table$ADF_sig  <- sapply(summary_table$ADF_p, add_stars)
summary_table$KPSS_sig <- sapply(summary_table$KPSS_p, add_stars)

# --- Combine numeric p-values with stars ---
summary_table$JarqueBera_p <- sprintf("%.3f%s", summary_table$JarqueBera_p, summary_table$JB_sig)
summary_table$ADF_p        <- sprintf("%.3f%s", summary_table$ADF_p, summary_table$ADF_sig)
summary_table$KPSS_p       <- sprintf("%.3f%s", summary_table$KPSS_p, summary_table$KPSS_sig)

# --- Drop helper columns ---
summary_table <- subset(summary_table, select = -c(JB_sig, ADF_sig, KPSS_sig))

# --- Round numeric columns to 3 decimals ---
num_cols <- c("Mean", "Variance", "SD", "Skewness", "Kurtosis")
summary_table[, num_cols] <- round(summary_table[, num_cols], 3)

# --- Disable scientific notation ---
options(scipen = 999)

# --- Print formatted table ---
cat("\n### Descriptive Statistics (Rounded to 3 Decimals, with Significance Levels) ###\n")
print(summary_table, row.names = FALSE)

# --- Significance legend ---
cat("\nSignificance codes:  *** p < 0.01,  ** p < 0.05,  * p < 0.10\n")
