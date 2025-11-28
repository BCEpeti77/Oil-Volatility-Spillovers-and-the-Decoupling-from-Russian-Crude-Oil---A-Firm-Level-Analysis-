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

summary_table <- data.frame(
  Variable = character(),
  Mean = numeric(),
  Variance = numeric(),
  SD = numeric(),              # New column for daily volatility
  Skewness = numeric(),
  Kurtosis = numeric(),
  JarqueBera_p = numeric(),
  ADF_p = numeric(),
  KPSS_p = numeric(),
  stringsAsFactors = FALSE
)

for (colname in names(returns_df)) {
  x <- na.omit(returns_df[[colname]])
  Mean        <- mean(x)
  Variance    <- var(x)
  SD           <- sd(x)                 # Calculate standard deviation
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

#?adf.test

# Round numeric values and format display
summary_table[, sapply(summary_table, is.numeric)] <-
  round(summary_table[, sapply(summary_table, is.numeric)], 3)

# Force exactly three decimals in display
formatted_table <- summary_table
formatted_table[, sapply(formatted_table, is.numeric)] <-
  lapply(formatted_table[, sapply(formatted_table, is.numeric)],
         function(x) sprintf("%.3f", x))

# Disable scientific notation globally
options(scipen = 999)

# Print nicely formatted table
cat("\n### Descriptive Statistics (Rounded to 3 Decimals) ###\n")
print(formatted_table, row.names = FALSE)

# Save to .txt file
sink("Descriptive_Statistics.txt")
print(formatted_table, row.names = FALSE)
sink()



# --- Extract Ina return series ---
petroldd_returns <- na.omit(returns_df$PetrolDD)

# --- Run Phillips–Perron test ---
pp_result <- pp.test(petroldd_returns, alternative = "stationary")

# --- Display test output ---
print(pp_result)

# --- Interpretation helper ---
if (pp_result$p.value < 0.05) {
  cat("\nResult: Reject H0 → petroldd returns are stationary.\n")
} else {
  cat("\nResult: Fail to reject H0 → petroldd returns are non-stationary.\n")
}




##############################################
# Correlation Matrix
##############################################
cor_table <- cor(returns, use = "pairwise.complete.obs", method = "pearson")
corr_table <- round(cor_table, 3)
print(corr_table)

sink("CorrelationMatrix.txt")
print(corr_table, row.names = FALSE)
sink()



##############################################
# Plot: Prices, Returns, and Squared Returns
##############################################

# --- Load required packages ---

suppressPackageStartupMessages({
  library(ggplot2)
  library(reshape2)
})

# --- Compute squared returns ---
squared_returns <- returns^2

# --- Create tables for plotting ---
price_table <- data.frame(Date = index(data), coredata(data))
return_table <- data.frame(Date = index(returns), coredata(returns))
sqreturn_table <- data.frame(Date = index(squared_returns), coredata(squared_returns))

# --- Convert each table to long format ---
price_long <- melt(price_table, id.vars = "Date",
                   variable.name = "Series", value.name = "Price")
return_long <- melt(return_table, id.vars = "Date",
                    variable.name = "Series", value.name = "Return")
sqreturn_long <- melt(sqreturn_table, id.vars = "Date",
                      variable.name = "Series", value.name = "SquaredReturn")

# --- Price series plot ---
#p1 <- ggplot(price_long, aes(x = Date, y = Price)) +
#  geom_line(color = "steelblue") +
#  facet_wrap(~Series, scales = "free_y", ncol = 2) +
#  theme_minimal(base_size = 12) +
#  labs(title = "Price Series (Levels)",
#x = "Date", y = "Price")


# --- Return series plot ---
p2 <- ggplot(return_long, aes(x = Date, y = Return)) +
  geom_line(color = "darkorange") +
  facet_wrap(~Series, scales = "free_y", ncol = 2) +
  theme_minimal(base_size = 12) +
  scale_x_datetime(
    date_breaks = "2 years",   # adjust to "1 year" for denser ticks
    date_labels = "%Y",
    expand = c(0.01, 0.01)
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5)
  ) +
  labs(
    title = "Log Return Series",
    x = "Date",
    y = "Log Return"
  )


# --- Squared return series plot ---
p3 <- ggplot(sqreturn_long, aes(x = Date, y = SquaredReturn)) +
  geom_line(color = "darkred") +
  facet_wrap(~Series, scales = "free_y", ncol = 2) +
  theme_minimal(base_size = 12) +
  scale_x_datetime(
    date_breaks = "2 years",   # adjust to "1 year" for denser ticks
    date_labels = "%Y",
    expand = c(0.01, 0.01)
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5)
  ) +
  labs(
    title = "Squared Log Return Series",
    x = "Date",
    y = "Squared Return"
  )


# --- Display plots sequentially ---
# print(p1)
print(p2)
print(p3)

# --- Save plots as PNGs (high resolution) ---
# ggsave("Plot_Price_Series.png",  p1, width = 12, height = 8, dpi = 300)
ggsave("Plot_Return_Series.png", p2, width = 12, height = 8, dpi = 300)
ggsave("Plot_SquaredReturn_Series.png", p3, width = 12, height = 8, dpi = 300)








################################################################################
# Preliminary ARCH Tests (on Raw Returns) - Early test for volatility clustering
################################################################################

arch_raw <- data.frame(
  Variable = character(),
  Arch_LM_p = numeric(),
  Box_Sq_p  = numeric(),
  stringsAsFactors = FALSE
)

for (colname in names(returns_df)) {
  x <- na.omit(returns_df[[colname]])
  arch_p  <- ArchTest(x, lags = 10)$p.value
  boxsq_p <- Box.test(x^2, lag = 10, type = "Ljung")$p.value
  arch_raw <- rbind(arch_raw, data.frame(
    Variable = colname,
    Arch_LM_p = round(arch_p, 3),
    Box_Sq_p = round(boxsq_p, 3)
  ))
}

cat("\n### Preliminary ARCH Effect Tests (Raw Returns) ###\n")
print(arch_raw, row.names = FALSE)

sink("ARCH_Raw_Returns_Results.txt")
print(arch_raw, row.names = FALSE)
sink()

# 0 means Strong evidence of volatility clustering -> time varying volatility -> ARCH effects justifies using GARCH-type models
# In case of INA there is no evidence of volatility clustering (volatility seems stable and not clustered, possibly due to lower trading activity, different market microstructure, or smoother local price series.)



####################################################################
# Mean Autocorrelation & ARMA Selection (BIC) - Chooses (p,q) by BIC
####################################################################

arma_results <- data.frame(
  Variable = character(),
  LjungBox_p = numeric(),
  Best_p = integer(),
  Best_q = integer(),
  Best_AIC = numeric(),
  stringsAsFactors = FALSE
)

for (colname in names(returns_df)) {
  x <- na.omit(returns_df[[colname]])
  
  lb_p <- Box.test(x, lag = 10, type = "Ljung")$p.value
  
  grid <- expand.grid(p = 0:3, q = 0:3)
  bic_values <- rep(NA, nrow(grid))
  
  for (i in 1:nrow(grid)) {
    p <- grid$p[i]; q <- grid$q[i]
    fit <- try(arima(x, order = c(p, 0, q)), silent = TRUE)
    if (!inherits(fit, "try-error")) bic_values[i] <- AIC(fit)
  }
  
  best <- grid[which.min(bic_values), ]
  arma_results <- rbind(arma_results, data.frame(
    Variable = colname,
    LjungBox_p = round(lb_p, 3),
    Best_p = best$p,
    Best_q = best$q,
    Best_AIC = round(min(bic_values, na.rm = TRUE), 3)
  ))
}

cat("\n### ARMA Selection Results (BIC-based) ###\n")
print(arma_results, row.names = FALSE)

sink("ARMA_Selection_Results.txt")
print(arma_results, row.names = FALSE)
sink()


# AR(p): AutoRegressive part — current returns depend on past returns (momentum or mean-reversion).
# MA(q): Moving Average part — current returns depend on past shocks (error terms).

# Brent (0,0)
# WTI (0,1)
# Ural (3,3)
# Ina (0,2)
# MOL (2,2)
# Neste (3,0)
# OMV Petrom (2,2)
# OMV (2,3)
# PetrolDD (0,0)
# Orlen (3,0)


############################################################################################
# ARCH Effects on ARMA Residuals Confirm conditional heteroskedasticity after mean filtering
############################################################################################

# “Even after removing mean effects, does the variance of the series still depend on past shocks?” -> That’s exactly what this ARCH test on ARMA residuals checks.

# Clean arma_results to ensure unique rows and numeric p,q
arma_results$Variable <- trimws(arma_results$Variable)
arma_results <- arma_results[!duplicated(arma_results$Variable, fromLast = TRUE), ]
arma_results$Best_p <- as.integer(as.character(arma_results$Best_p))
arma_results$Best_q <- as.integer(as.character(arma_results$Best_q))

arch_results <- data.frame(
  Variable = character(),
  Arch_LM_p = numeric(),
  BG_p  = numeric(),
  stringsAsFactors = FALSE
)

for (colname in names(returns_df)) {
  x <- na.omit(returns_df[[colname]])
  if (length(x) < 30) next
  
  idx <- match(colname, arma_results$Variable)
  best_p <- ifelse(!is.na(idx), arma_results$Best_p[idx], 0)
  best_q <- ifelse(!is.na(idx), arma_results$Best_q[idx], 0)
  
  cat("Fitting ARMA(", best_p, ",", best_q, ") for", colname, "\n")
  
  arma_fit <- try(arima(x, order = c(best_p, 0, best_q)), silent = TRUE)
  if (inherits(arma_fit, "try-error")) {
    arma_fit <- arima(x, order = c(0, 0, 0))
    cat("Fallback to ARMA(0,0) for", colname, "\n")
  }
  
  e <- residuals(arma_fit)
  
  # --- ARCH LM test for volatility clustering ---
  arch_p <- tryCatch({
    ArchTest(e, lags = 10)$p.value
  }, error = function(err) {
    cat("ARCH test failed for", colname, "\n")
    NA
  })
  
  # --- Manual Breusch–Godfrey regression for autocorrelation ---
  # Regress residuals on their own lags up to order 10
  bg_p <- tryCatch({
    lag_e <- embed(e, 11)  # create matrix of lags (current + 10)
    y <- lag_e[, 1]
    X <- lag_e[, -1, drop = FALSE]
    model_bg <- lm(y ~ X)
    summary_bg <- summary(model_bg)
    # Compute LM statistic = n * R^2
    LM_stat <- length(y) * summary_bg$r.squared
    pval <- 1 - pchisq(LM_stat, df = 10)
    pval
  }, error = function(err) {
    cat("BG test failed for", colname, "\n")
    NA
  })
  
  arch_results <- rbind(arch_results, data.frame(
    Variable = colname,
    Arch_LM_p = round(as.numeric(arch_p), 3),
    BG_p = round(as.numeric(bg_p), 3)
  ))
}

cat("\n### ARCH Effect Tests (Residuals from ARMA Models) ###\n")
print(arch_results, row.names = FALSE)

sink("ARCH_Residuals_BG_Results.txt")
print(arch_results, row.names = FALSE)
sink()


# Engle’s ARCH-LM test (via ArchTest)
# H0: no ARCH effects -> variance is constant (homoskedastic)
# H1: presence of ARCH effects -> volatility depends on past shocks.

# INA’s volatility appears constant -> no ARCH effect
# BG test fails for -> WTI, URal, Neste, OMV

# BG test -> Mean adequately filtered via ARMA

# Results confirms that conditional heteroskedasticity is present —> meaning GARCH models are justified.

# ARMA filtering successfully removed mean autocorrelation, but volatility remains time-varying —> perfect for GARCH.
# This output is strong statistical justification for moving to DCC-GARCH and BEKK-GARCH modeling.



########################################################tests completed successfully. Ready for GARCH modeling



###########################    GARCH models  #############################


library(xts)
library(rugarch)
library(rmgarch)
library(forecast)

# GARCH (1,1), DCC, BEKK -> Összehasonlítani -> Gábor összehasonlítani
# Fanniéból -> DCC vs BEKK 
# pozitív negatív sokkra eltérő volatilitás ->DCC és BEKK is tudja elvileg


# modellek -> írok -> átbeszéljük
# Kérdéseket összeírni
# kritikák a BEKK, DCC, DY-ra -> Milán erről fog kérdezni -> szakirodalom kell
# egyenletek
# Ljungbox -> Hayashi könyv -> tőle kell a kritika
# Ferenci -> ljung keress rá


############################################################
# 📘 ARMA–GARCH(1,1)-t Estimation (with Persistence & Significance)
# Author: Péter Lemnyi
############################################################

library(rugarch)
library(xts)
library(dplyr)

#-----------------------------------------------------------
# Storage
#-----------------------------------------------------------
garch_results <- list()
vol_list <- list()

#-----------------------------------------------------------
# Helper: significance stars
#-----------------------------------------------------------
signif_stars <- function(pval) {
  if (is.na(pval)) return("")
  if (pval < 0.001) return("***")
  else if (pval < 0.01) return("**")
  else if (pval < 0.05) return("*")
  else if (pval < 0.1) return(".")
  else return("")
}

#-----------------------------------------------------------
# Loop through all assets (oil + companies)
#-----------------------------------------------------------
for (col in names(returns)) {
  cat("\n--- Fitting ARMA–GARCH(1,1)-t for", col, "---\n")
  
  # --- Retrieve ARMA orders
  idx <- match(col, arma_results$Variable)
  p <- arma_results$Best_p[idx]
  q <- arma_results$Best_q[idx]
  
  # --- Model specification
  spec <- ugarchspec(
    mean.model = list(armaOrder = c(p, q)),
    variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
    distribution.model = "std"
  )
  
  # --- Fit model safely
  fit <- try(ugarchfit(spec, data = na.omit(returns[, col])), silent = TRUE)
  if (inherits(fit, "try-error")) {
    cat("❌ Model failed for", col, "\n")
    next
  }
  
  # --- Extract coefficients and t-values
  cfs <- coef(fit)
  tvals <- fit@fit$tval
  pvals <- 2 * (1 - pnorm(abs(tvals)))
  
  # --- Compute persistence
  persistence <- cfs["alpha1"] + cfs["beta1"]
  
  # --- Store all results
  garch_results[[col]] <- data.frame(
    Variable = col,
    ARMA_p = p,
    ARMA_q = q,
    Omega = cfs["omega"],
    Omega_t = tvals["omega"],
    Omega_sig = signif_stars(pvals["omega"]),
    Alpha1 = cfs["alpha1"],
    Alpha1_t = tvals["alpha1"],
    Alpha1_sig = signif_stars(pvals["alpha1"]),
    Beta1 = cfs["beta1"],
    Beta1_t = tvals["beta1"],
    Beta1_sig = signif_stars(pvals["beta1"]),
    Persistence = persistence,
    Shape_t = cfs["shape"],
    AIC = infocriteria(fit)[1],
    BIC = infocriteria(fit)[2]
  )
  
  # --- Save volatility time series
  vol_list[[col]] <- xts(sigma(fit), order.by = index(na.omit(returns[, col])))
}

#-----------------------------------------------------------
# Combine results and format output
#-----------------------------------------------------------
garch_df <- do.call(rbind, garch_results)
rownames(garch_df) <- NULL

# Round numerical columns
garch_df <- garch_df %>%
  mutate(across(where(is.numeric), \(x) round(x, 6)))

#-----------------------------------------------------------
# Export Results
#-----------------------------------------------------------
cat("\n✅ ARMA–GARCH(1,1)-t estimation completed!\n")
print(garch_df)

write.csv(garch_df, "ARMA_GARCH_t_Results_withSignificance.csv", row.names = FALSE)
sink("ARMA_GARCH_t_Results_withSignificance.txt")
print(garch_df)
sink()

#-----------------------------------------------------------
# Save Conditional Volatilities
#-----------------------------------------------------------
Vol_all <- do.call(merge, vol_list)
write.zoo(Vol_all, file = "GARCH_Volatilities_withPersistence.csv", sep = ",", index.name = "Date")

cat("\n💾 Volatilities saved as 'GARCH_Volatilities_withPersistence.csv'\n")





##############################################
# Plot GARCH(1,1) Volatilities by Firm Name
##############################################

library(xts)
library(ggplot2)
library(tseries)

# --- Set descriptive column names (edit this line to match your order) ---
colnames(Vol_all) <- c(
  "Brent", "WTI", "Ural", "INA", "MOL", "Neste",
  "OMVPetrom", "OMV", "PetrolDD", "Orlen"
)

# --- Create output directory ---
dir.create("Plots_GARCH_Volatilities2", showWarnings = FALSE)

# --- Loop through each firm and plot ---
for (firm in colnames(Vol_all)) {
  cat("\n--- Checking volatility for:", firm, "---\n")
  
  # Extract volatility series
  vol <- na.omit(Vol_all[, firm])
  
  # Create data frame for ggplot
  df <- data.frame(
    Date = index(vol),
    Volatility = as.numeric(coredata(vol))
  )
  
  # --- Plot volatility time series ---
  p <- ggplot(df, aes(x = Date, y = Volatility)) +
    geom_line(color = "steelblue", linewidth = 0.8) +
    theme_minimal(base_size = 12) +
    labs(
      title = paste("GARCH(1,1) Volatility –", firm),
      x = "Date",
      y = "Conditional Volatility"
    ) +
    theme(plot.title = element_text(hjust = 0.5))
  
  print(p)
  
  # --- Save plot ---
  ggsave(
    filename = paste0("Plots_GARCH_Volatilities/GARCH_Volatility_", firm, ".png"),
    plot = p, width = 8, height = 4, dpi = 300
  )
  
  # --- Stationarity diagnostics ---
  adf_result <- adf.test(df$Volatility, alternative = "stationary")
  
  
  cat("ADF p-value:", round(adf_result$p.value, 4), "\n")
  
  
  if (adf_result$p.value < 0.05) {
    cat("✅ Likely stationary.\n")
  } else {
    cat("⚠️ Possibly non-stationary (check visually or difference it).\n")
  }
}

cat("\nAll firm-specific GARCH(1,1) volatility plots saved in 'Plots_GARCH_Volatilities'.\n")








############################################################
# 📘 GARCH(1,1) vs GARCH-X(1,1) Comparison with Volatilities
# Author: Péter Lemnyi
############################################################

library(rugarch)
library(xts)
library(dplyr)
library(ggplot2)

#-----------------------------------------------------------
# 📂 Data setup
#-----------------------------------------------------------
setwd("C:/Users/Dell/Desktop/EKÖP/Adatok")

# Your cleaned 'returns' xts object must already exist:
# columns = c("Brent","WTI","Ural","Ina","MOL","Neste","OMVPetrom","OMV","PetrolDD","Orlen")

oils <- c("Brent", "WTI", "Ural")
companies <- c("Ina", "MOL", "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen")

#-----------------------------------------------------------
# 📊 Prepare results storage
#-----------------------------------------------------------
results_table <- data.frame(
  Company = character(),
  Model = character(),
  AR_p = integer(),
  MA_q = integer(),
  AIC = numeric(),
  BIC = numeric(),
  LogLik = numeric(),
  MAE = numeric(),
  stringsAsFactors = FALSE
)

expected_cols <- c("Company", "Model", "AR_p", "MA_q", "AIC", "BIC", "LogLik", "MAE")

# Volatility storage
vol_garch_list  <- list()
vol_garchx_list <- list()

#-----------------------------------------------------------
# ⚙️ Loop through companies
#-----------------------------------------------------------
for (firm in companies) {
  cat("\n====================\n")
  cat("Estimating for:", firm, "\n")
  cat("====================\n")
  
  # --- Dependent variable: firm's return series
  y <- na.omit(returns[, firm])
  if (NROW(y) < 50) {
    cat("⚠️ Too few observations for", firm, "- skipping.\n")
    next
  }
  
  # --- External regressors: oil returns (aligned by date)
  X <- as.matrix(returns[index(y), oils])
  
  # --- Retrieve ARMA(p,q)
  idx <- match(firm, arma_results$Variable)
  if (!is.na(idx)) {
    p <- arma_results$Best_p[idx]
    q <- arma_results$Best_q[idx]
  } else {
    p <- 0; q <- 0
  }
  
  #--------------------------------------------------------
  # 1️⃣ Standard GARCH(1,1)
  #--------------------------------------------------------
  spec_garch <- ugarchspec(
    mean.model = list(armaOrder = c(p, q)),
    variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
    distribution.model = "std"
  )
  
  fit_garch <- try(ugarchfit(spec_garch, data = y), silent = TRUE)
  
  if (!inherits(fit_garch, "try-error")) {
    res_garch <- data.frame(
      Company = firm,
      Model = "GARCH(1,1)",
      AR_p = p,
      MA_q = q,
      AIC = infocriteria(fit_garch)[1],
      BIC = infocriteria(fit_garch)[2],
      LogLik = fit_garch@fit$LLH,
      MAE = mean(abs(residuals(fit_garch, standardize = TRUE)), na.rm = TRUE),
      stringsAsFactors = FALSE
    )[, expected_cols]
    results_table <- rbind(results_table, res_garch)
    
    # Save volatility
    vol_garch_list[[firm]] <- xts(sigma(fit_garch), order.by = index(y))
  } else {
    cat("❌ GARCH(1,1) failed for", firm, "\n")
  }
  
  #--------------------------------------------------------
  # 2️⃣ GARCH-X(1,1)
  #--------------------------------------------------------
  spec_garchx <- ugarchspec(
    mean.model = list(armaOrder = c(p, q)),
    variance.model = list(
      model = "sGARCH", garchOrder = c(1, 1),
      external.regressors = X
    ),
    distribution.model = "std"
  )
  
  fit_garchx <- try(ugarchfit(spec_garchx, data = y), silent = TRUE)
  
  if (!inherits(fit_garchx, "try-error")) {
    res_garchx <- data.frame(
      Company = firm,
      Model = "GARCH-X(1,1)",
      AR_p = p,
      MA_q = q,
      AIC = infocriteria(fit_garchx)[1],
      BIC = infocriteria(fit_garchx)[2],
      LogLik = fit_garchx@fit$LLH,
      MAE = mean(abs(residuals(fit_garchx, standardize = TRUE)), na.rm = TRUE),
      stringsAsFactors = FALSE
    )[, expected_cols]
    results_table <- rbind(results_table, res_garchx)
    
    # Save volatility
    vol_garchx_list[[firm]] <- xts(sigma(fit_garchx), order.by = index(y))
  } else {
    cat("❌ GARCH-X(1,1) failed for", firm, "\n")
  }
}

#-----------------------------------------------------------
# 💾 Save numeric results
#-----------------------------------------------------------
results_table <- results_table %>% arrange(Company, Model)
print(results_table, digits = 3)
write.csv(results_table, "GARCH_vs_GARCHX_Results.csv", row.names = FALSE)
cat("\n✅ Estimation complete! Results saved as 'GARCH_vs_GARCHX_Results.csv'\n")




########################################################################################################################################################


############################################################
# 📘 GARCH-X(1,1) for All Companies (Oil as Regressors)
#  + t-values, p-values, significance stars
# Author: Péter Lemnyi
############################################################

library(rugarch)
library(xts)
library(dplyr)

#-----------------------------------------------------------
# Settings
#-----------------------------------------------------------
oils <- c("Brent", "WTI", "Ural")
companies <- c("Ina", "MOL", "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen")

#-----------------------------------------------------------
# Helper for significance stars
#-----------------------------------------------------------
signif_stars <- function(p) {
  if (is.na(p)) return("")
  if (p < 0.001) return("***")
  else if (p < 0.01) return("**")
  else if (p < 0.05) return("*")
  else if (p < 0.1) return(".")
  else return("")
}

#-----------------------------------------------------------
# Output storage
#-----------------------------------------------------------
results_all <- data.frame(
  Company = character(),
  Coefficient = character(),
  Estimate = numeric(),
  t_value = numeric(),
  p_value = numeric(),
  Significance = character(),
  stringsAsFactors = FALSE
)

#-----------------------------------------------------------
# Loop through companies
#-----------------------------------------------------------
for (firm in companies) {
  cat("\n====================\n")
  cat("Estimating GARCH-X(1,1) for:", firm, "\n")
  cat("====================\n")
  
  # --- Dependent variable
  y <- returns[, firm]
  if (all(is.na(y))) {
    cat("⚠️ No data for", firm, "- skipping.\n")
    next
  }
  
  # --- Merge firm + oil returns to align dates
  merged <- na.omit(merge(y, returns[, oils], join = "inner"))
  colnames(merged) <- c("Firm", "Brent", "WTI", "Ural")
  
  y_aligned <- merged$Firm
  X_aligned <- scale(as.matrix(merged[, oils]))  # scale regressors
  
  # --- Retrieve ARMA orders
  idx <- match(firm, arma_results$Variable)
  if (!is.na(idx)) {
    p <- arma_results$Best_p[idx]
    q <- arma_results$Best_q[idx]
  } else {
    p <- 1; q <- 1
  }
  
  # --- Specify model
  spec <- ugarchspec(
    mean.model = list(armaOrder = c(p, q)),
    variance.model = list(
      model = "sGARCH",
      garchOrder = c(1, 1),
      external.regressors = X_aligned
    ),
    distribution.model = "std"
  )
  
  # --- Fit safely
  fit <- try(ugarchfit(spec = spec, data = y_aligned), silent = TRUE)
  if (inherits(fit, "try-error")) {
    cat("❌ Model failed for", firm, "\n")
    next
  }
  
  # --- Extract coefficients and t-values
  coefs <- coef(fit)
  tvals <- fit@fit$tval
  if (is.null(tvals) || length(tvals) != length(coefs)) {
    tvals <- rep(NA, length(coefs))
    names(tvals) <- names(coefs)
  }
  
  # --- p-values and stars
  pvals <- 2 * (1 - pnorm(abs(tvals)))
  stars <- sapply(pvals, signif_stars)
  
  # --- Combine all results
  firm_table <- data.frame(
    Company = firm,
    Coefficient = names(coefs),
    Estimate = round(coefs, 6),
    t_value = round(tvals, 4),
    p_value = round(pvals, 6),
    Significance = stars
  )
  
  results_all <- rbind(results_all, firm_table)
}

#-----------------------------------------------------------
# 💾 Export and print
#-----------------------------------------------------------
results_all <- results_all %>%
  arrange(Company)

print(results_all)
write.csv(results_all, "GARCHX_All_Companies_Significance.csv", row.names = FALSE)

cat("\n✅ All firm-level GARCH-X(1,1) models estimated with significance!\n")
cat("Results saved as 'GARCHX_All_Companies_Significance.csv'\n")





####################################################################################################################################################
####################################################################################################################################################




#######################################################
# DCC–GARCH(1,1)-t Estimation
#######################################################
oils <- c("Brent","WTI","Ural")
companies <- setdiff(colnames(returns), oils)
dir.create("DCC_Results2", showWarnings=FALSE)

get_uspec <- function(asset){
  idx <- match(asset, arma_results$Variable)
  ugarchspec(mean.model=list(armaOrder=c(arma_results$Best_p[idx],
                                         arma_results$Best_q[idx])),
             variance.model=list(model="sGARCH",garchOrder=c(1,1)),
             distribution.model="std")
}

for(firm in companies){
  subset_vars <- c(oils, firm)
  subdata <- na.omit(returns[, subset_vars])
  if(nrow(subdata)<300) next
  uspec <- multispec(lapply(subset_vars, get_uspec)) # replicate 4 helyett kell. Replicate(4, model) mindenhova ugyanazt az ARMA modellt becsülné
  dcc_spec <- dccspec(uspec=uspec,
                      dccOrder=c(1,1),
                      distribution="mvt")
  dcc_fit <- try(dccfit(dcc_spec,
                        data=subdata,
                        fit.control=list(eval.se=TRUE)), silent=TRUE)
  if(inherits(dcc_fit,"try-error")) next
  saveRDS(dcc_fit, paste0("DCC_Results2/DCC_Fit_",firm,".rds"))
  R_t <- rcor(dcc_fit)
  time_index <- index(subdata)
  firm_idx <- which(subset_vars==firm)
  cor_df <- do.call(merge, lapply(oils, function(o){
    oil_idx <- which(subset_vars==o)
    xts(R_t[oil_idx, firm_idx, ], order.by=time_index)
  }))
  colnames(cor_df) <- paste0(firm,"_",oils)
  write.zoo(cor_df, file=paste0("DCC_Results2/DCC_Correlations_",firm,".csv"),
            sep=",", index.name="Date")
  cat("✅ DCC–GARCH saved for", firm,"\n")
}



############################### Dynamic correlation plots ########################################


library(ggplot2)
library(reshape2)
library(lubridate)

setwd("C:/Users/Dell/Desktop/EKÖP/Adatok")
dir.create("Plots_DCC_Correlations2", showWarnings = FALSE)

# List all DCC correlation CSVs
files <- list.files("DCC_Results2", pattern = "DCC_Correlations_.*\\.csv$", full.names = TRUE)

#-----------------------------------------------------------
# 3️⃣ Color Palette (manually assigned)
#-----------------------------------------------------------
dcc_colors <- c(
  "Brent" = "steelblue",
  "WTI"   = "darkorange2",
  "Ural"  = "seagreen3"
)

#-----------------------------------------------------------
# 4️⃣ Loop Through Files
#-----------------------------------------------------------
for (f in files) {
  firm <- gsub(".*DCC_Correlations_|\\.csv", "", f)
  cat("\nGenerating DCC plot for:", firm, "\n")
  
  data <- read.csv(f, check.names = FALSE)
  
  # Detect and convert date format
  if (any(grepl("\\.", data$Date))) {
    data$Date <- as.Date(data$Date, format = "%d.%m.%Y")
  } else {
    data$Date <- as.Date(data$Date)
  }
  if (any(is.na(data$Date))) stop(paste("❌ Date conversion failed in", firm))
  
  # Reshape to long format
  df_long <- melt(data, id.vars = "Date", variable.name = "Pair", value.name = "Correlation")
  
  # Try to map the color labels (works if pairs end in Brent/WTI/Ural)
  df_long$OilType <- ifelse(grepl("Brent", df_long$Pair), "Brent",
                            ifelse(grepl("WTI", df_long$Pair), "WTI",
                                   ifelse(grepl("Ural", df_long$Pair), "Ural", "Other")))
  
  #-----------------------------------------------------------
  # 5️⃣ Dynamic Y-Axis Range
  #-----------------------------------------------------------
  corr_min <- min(df_long$Correlation, na.rm = TRUE)
  corr_max <- max(df_long$Correlation, na.rm = TRUE)
  buffer   <- (corr_max - corr_min) * 0.1
  y_limits <- c(corr_min - buffer, corr_max + buffer)
  
  #-----------------------------------------------------------
  # 6️⃣ Plot
  #-----------------------------------------------------------
  p <- ggplot(df_long, aes(x = Date, y = Correlation, color = OilType)) +
    geom_line(linewidth = 0.9) +
    
    # --- Event Lines ---
    geom_vline(xintercept = as.numeric(date_invasion),
               color = "#E74C3C", linetype = "dashed", linewidth = 1.2) +
    geom_vline(xintercept = as.numeric(date_embargo),
               color = "#8E44AD", linetype = "dashed", linewidth = 1.2) +
    
    # --- Event Labels ---
    annotate("text", x = date_invasion - 80, y = y_limits[2] * 0.98,
             label = "Invasion of Ukraine", color = "#E74C3C",
             size = 4.2, fontface = "bold", hjust = 1) +
    annotate("text", x = date_embargo + 80, y = y_limits[2] * 0.94,
             label = "EU Oil Embargo", color = "#8E44AD",
             size = 4.2, fontface = "bold", hjust = 0) +
    
    # --- Labels, Colors, and Theme ---
    scale_color_manual(values = dcc_colors) +
    labs(
      title = paste("Dynamic Conditional Correlations –", firm),
      x = "Date", y = "Dynamic Conditional Correlation",
      color = "Oil Benchmark"
    ) +
    scale_y_continuous(limits = y_limits) +
    scale_x_date(date_labels = "%Y", date_breaks = "2 year") +
    theme_minimal(base_size = 13) +
    theme(
      legend.position = "bottom",
      legend.title = element_blank(),
      plot.title = element_text(face = "bold", size = 15),
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.grid.minor = element_blank()
    )
  
  #-----------------------------------------------------------
  # 7️⃣ Save Plot
  #-----------------------------------------------------------
  print(p)
  ggsave(
    paste0("Plots_DCC_Correlations2/", firm, "_DCC.png"),
    plot = p, width = 9, height = 4.5, dpi = 350
  )
}






############################################################
# DCC–GARCH(1,1)-t: Model Evaluation (Coefficients + Significance + Fit)
############################################################



# --- Load the fitted DCC model for MOL
fit_mol <- readRDS("DCC_Results2/DCC_Fit_MOL.rds")

# --- Print all estimated coefficients
cat("\n📘 All estimated coefficients:\n")
print(coef(fit_mol))
show(fit_mol)



# --- Load the fitted DCC model for Ina
fit_ina <- readRDS("DCC_Results2/DCC_Fit_Ina.rds")

# --- Print all estimated coefficients
cat("\n📘 All estimated coefficients:\n")
print(coef(fit_ina))
show(fit_ina)


# --- Load the fitted DCC model for Neste
fit_Neste <- readRDS("DCC_Results2/DCC_Fit_Neste.rds")

# --- Print all estimated coefficients
cat("\n📘 All estimated coefficients:\n")
print(coef(fit_Neste))
show(fit_Neste)


# --- Load the fitted DCC model for OMV
fit_OMV <- readRDS("DCC_Results2/DCC_Fit_OMV.rds")

# --- Print all estimated coefficients
cat("\n📘 All estimated coefficients:\n")
print(coef(fit_OMV))
show(fit_OMV)


# --- Load the fitted DCC model for OMVPetrom
fit_OMVPetrom <- readRDS("DCC_Results2/DCC_Fit_OMVPetrom.rds")

# --- Print all estimated coefficients
cat("\n📘 All estimated coefficients:\n")
print(coef(fit_OMVPetrom))
show(fit_OMVPetrom)


# --- Load the fitted DCC model for Orlen
fit_Orlen <- readRDS("DCC_Results2/DCC_Fit_Orlen.rds")

# --- Print all estimated coefficients
cat("\n📘 All estimated coefficients:\n")
print(coef(fit_Orlen))
show(fit_Orlen)


# --- Load the fitted DCC model for PetrolDD
fit_PetrolDD <- readRDS("DCC_Results2/DCC_Fit_PetrolDD.rds")

# --- Print all estimated coefficients
cat("\n📘 All estimated coefficients:\n")
print(coef(fit_PetrolDD))
show(fit_PetrolDD)








##############################################################################################################


############################################################
# 📘 VARX(2,2) → Residuals → Diebold–Yilmaz Connectedness
# Input: GARCH-X(1,1) Conditional Volatilities
# Author: Péter Lemnyi
############################################################

# --- Load packages ---
library(readxl)
library(zoo)
library(xts)
library(dplyr)
library(vars)
library(ConnectednessApproach)
library(knitr)

# --------------------------------------------------------
# 0) LOAD GARCH-X VOLATILITIES
# --------------------------------------------------------
setwd("C:/Users/Dell/Desktop/EKÖP/Adatok")

# Load volatilities file — must contain a 'Date' column
Vol_all <- read.csv("GARCHX_Volatilities_withPersistence.csv")

# Convert to xts
Vol_all_xts <- xts(Vol_all[, -1], order.by = as.POSIXct(Vol_all$Date))
colnames(Vol_all_xts) <- c("Brent", "WTI", "Ural",
                           "Ina", "MOL", "Neste",
                           "OMVPetrom", "OMV", "PetrolDD", "Orlen")

# Quick NA check
cat("Missing values in GARCH-X volatilities:", sum(is.na(Vol_all_xts)), "\n")

# --------------------------------------------------------
# 1) SPLIT INTO ENDOGENOUS (FIRMS) AND EXOGENOUS (OILS)
# --------------------------------------------------------
oil_names  <- c("Brent", "WTI", "Ural")
firm_names <- c("Ina", "MOL", "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen")

Vol_firms <- Vol_all_xts[, firm_names]
Vol_oils  <- Vol_all_xts[, oil_names]

# --------------------------------------------------------
# 2) CREATE LAGGED EXOGENOUS MATRIX (Brent, WTI, Ural)
# --------------------------------------------------------
p_endog <- 2   # endogenous VAR lags
s_exog  <- 2   # number of exogenous lags

make_exog_lags <- function(X, s) {
  mats <- lapply(0:s, function(L) lag(X, k = L))
  exog <- do.call(cbind, mats)
  new_names <- unlist(lapply(0:s, function(L) paste0(colnames(X), "_L", L)))
  colnames(exog) <- new_names
  exog
}

Exog_lags <- make_exog_lags(Vol_oils, s_exog)

# Align data (drop leading NAs caused by lagging)
common_index <- zoo::index(na.omit(merge(Vol_firms, Exog_lags)))
Vol_firms_al <- Vol_firms[common_index]
Exog_lags_al <- Exog_lags[common_index]

# --------------------------------------------------------
# 3) ESTIMATE VARX(2,2) ON GARCH-X VOLATILITIES
# --------------------------------------------------------
cat("\n📈 Estimating VARX(2,2) on GARCH-X volatilities...\n")
varx_fit <- VAR(Vol_firms_al, p = p_endog, type = "const", exogen = Exog_lags_al)

# --------------------------------------------------------
# 4) EXTRACT RESIDUALS = OIL-ADJUSTED FIRM VOLATILITY SHOCKS
# --------------------------------------------------------
U <- resid(varx_fit)
U_xts <- xts(U, order.by = index(Vol_firms_al))
colnames(U_xts) <- firm_names

cat("✅ Extracted residuals (firm-specific, oil-purged shocks)\n")

# --------------------------------------------------------
# 5) DIEBOLD–YILMAZ CONNECTEDNESS (STATIC + DYNAMIC)
# --------------------------------------------------------
nlag_var <- 2       # VAR lag in DY model
nfore    <- 10      # forecast horizon
window_size <- 200  # rolling window for dynamic connectedness

cat("\n⚙️ Running Diebold–Yilmaz connectedness (static + dynamic)...\n")

# --- Static connectedness (full-sample) ---
dca_static <- ConnectednessApproach(
  U_xts,
  nlag = nlag_var,
  nfore = nfore,
  model = "VAR",
  corrected = TRUE,
  window.size = NULL,
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE)
  )
)

# --- Dynamic (rolling window) connectedness ---
dca_dynamic <- ConnectednessApproach(
  U_xts,
  nlag = nlag_var,
  nfore = nfore,
  model = "VAR",
  corrected = TRUE,
  window.size = window_size,
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE)
  )
)

# --------------------------------------------------------
# 6) OUTPUT AND VISUALIZATION
# --------------------------------------------------------
print(kable(dca_static$TABLE, digits = 2, caption = "Static Connectedness Table"))

# Plot total connectedness and directional measures
PlotTCI(dca_dynamic, ylim = c(0, 100))
PlotTO(dca_dynamic)
PlotFROM(dca_dynamic)
PlotNET(dca_dynamic)

cat("\n✅ DY connectedness (conditional on oil volatilities) completed!\n")

# --------------------------------------------------------
# 7) MODEL DIAGNOSTICS
# --------------------------------------------------------
cat("\n🔍 Checking model stability and residual diagnostics...\n")
print(vars::roots(varx_fit))   # stability (should be < 1)
print(serial.test(varx_fit, lags.pt = 12, type = "PT.asymptotic"))

cat("\n✅ VARX(2,2) stability and serial correlation checks completed.\n")







