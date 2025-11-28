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
ggsave("Plot_Return_Series.png", p2, width = 12, height = 12, dpi = 300)
ggsave("Plot_SquaredReturn_Series.png", p3, width = 12, height = 12, dpi = 300)




###############################################
# Combined Overview: Returns vs Squared Returns
###############################################

library(ggplot2)
library(gridExtra)

# --- Add Type column for identification ---
return_long$Type   <- "Return"
sqreturn_long$Type <- "Squared Return"

# --- Add unified Value column for both types ---
return_long$Value   <- return_long$Return
sqreturn_long$Value <- sqreturn_long$SquaredReturn

# --- Keep only common columns ---
return_sub   <- return_long[, c("Date", "Series", "Type", "Value")]
sqreturn_sub <- sqreturn_long[, c("Date", "Series", "Type", "Value")]

# --- Combine returns and squared returns only ---
combined_long <- rbind(return_sub, sqreturn_sub)

# --- Plot both layers stacked vertically (Type as row facet) ---
p_rs <- ggplot(combined_long, aes(x = Date, y = Value)) +
  geom_line(color = "steelblue") +
  facet_grid(Type ~ Series, scales = "free_y") +
  theme_minimal(base_size = 11) +
  labs(title = "Comparison of Returns and Squared Returns",
       x = "Date", y = "") +
  theme(
    strip.text.x = element_text(size = 9),
    strip.text.y = element_text(size = 10, face = "bold"),
    plot.title   = element_text(size = 13, face = "bold", hjust = 0.5)
  )

# --- Display plot ---
print(p_rs)

# --- Save high-resolution version ---
ggsave("Plot_Returns_vs_SquaredReturns.png", p_rs, width = 16, height = 8, dpi = 400)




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


#######################################################
# ARMA–GARCH(1,1)-t Estimation
#######################################################
garch_results <- list(); vol_list <- list()
for(col in names(returns)){
  cat("\n--- Fitting ARMA–GARCH(1,1)-t for", col,"---\n")
  idx <- match(col, arma_results$Variable)
  p <- arma_results$Best_p[idx]; q <- arma_results$Best_q[idx]
  spec <- ugarchspec(mean.model=list(armaOrder=c(p,q)),
                     variance.model=list(model="sGARCH",garchOrder=c(1,1)),
                     distribution.model="std",
                     )
  fit <- try(ugarchfit(spec, data=na.omit(returns[,col])), silent=TRUE)
  if(!inherits(fit,"try-error")){
    cfs <- coef(fit); ic <- infocriteria(fit)
    garch_results[[col]] <- c(ARMA_p=p, ARMA_q=q, Omega=cfs["omega"],
                              Alpha1=cfs["alpha1"], Beta1=cfs["beta1"],
                              Shape_t=cfs["shape"], AIC=ic[1], BIC=ic[2])
    vol_list[[col]] <- xts(sigma(fit), order.by=index(na.omit(returns[,col])))
  }
}
garch_df <- as.data.frame(do.call(rbind,garch_results))
print(garch_df)
round(print(garch_df),3)
sink("ARMA_GARCH_t_Results.txt"); round(print(garch_df),3); sink()

Vol_all <- do.call(merge, vol_list)
write.zoo(Vol_all, file="GARCH_Volatilities2.csv", sep=",", index.name="Date")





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





###### GARCH-X ###############################
############################################################

library(rugarch)
library(dplyr)

oils <- c("Brent", "WTI", "Ural")
companies <- c("Ina", "MOL", "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen")

egarchx_results <- list()
results_summary <- data.frame()

for (firm in companies) {
  cat("\n============================================\n")
  cat("Running EGARCH-X(1,1) for:", firm, "\n")
  cat("============================================\n")
  
  # Dependent variable: firm return
  y <- na.omit(returns[, firm])
  
  # Exogenous regressors: oil series
  X <- as.matrix(returns[, oils])
  
  # Get ARMA order from earlier AIC selection
  idx <- match(firm, arma_results$Variable)
  p <- arma_results$Best_p[idx]
  q <- arma_results$Best_q[idx]
  
  # EGARCH-X specification
  spec <- ugarchspec(
    variance.model = list(model = "eGARCH",
                          garchOrder = c(1,1),
                          external.regressors = X),
    mean.model = list(armaOrder = c(p, q)),
    distribution.model = "std"
  )
  
  # Fit model safely
  fit <- try(ugarchfit(spec, data = y, solver = "hybrid"), silent = TRUE)
  
  if (!inherits(fit, "try-error")) {
    
    # Extract coefficients
    coefs <- as.data.frame(t(coef(fit)))
    
    # Info criteria and diagnostics
    infocrit <- infocriteria(fit)
    llh <- likelihood(fit)
    mae <- mean(abs(residuals(fit, standardize = TRUE)), na.rm = TRUE)
    
    # Merge into one row
    temp <- data.frame(
      Firm = firm,
      AIC = infocrit["Akaike", 1],
      BIC = infocrit["Bayes", 1],
      MAE = mae,
      LogLikelihood = llh
    )
    
    # Combine with coefficients (flexible binding)
    temp <- bind_cols(temp, coefs)
    
    # Round numeric values to 3 decimals
    temp <- temp %>%
      mutate(across(where(is.numeric), ~ round(., 3)))
    
    results_summary <- bind_rows(results_summary, temp)
    egarchx_results[[firm]] <- fit
    
  } else {
    cat("❌ Model failed for:", firm, "\n")
  }
}

# Export summary
write.csv(results_summary, "EGARCHX_Results.csv", row.names = FALSE)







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
  # --- Extract conditional volatilities ---
  sigma_mat <- sigma(dcc_fit)  # matrix: T x 4 (Brent, WTI, Ural, Firm)
  sigma_xts <- xts(sigma_mat, order.by = index(subdata))
  colnames(sigma_xts) <- subset_vars
  
  write.zoo(sigma_xts,
            file = paste0("DCC_Results2/DCC_Volatilities_", firm, ".csv"),
            sep = ",", index.name = "Date")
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

setwd("C:/Users/Dell/Desktop/EKÖP/Adatok")
dir.create("Plots_DCC_Correlations2", showWarnings = FALSE)

# List all DCC correlation CSVs
files <- list.files("DCC_Results2", pattern = "DCC_Correlations_.*\\.csv$", full.names = TRUE)

for (f in files) {
  firm <- gsub(".*DCC_Correlations_|\\.csv", "", f)
  data <- read.csv(f)
  data$Date <- as.POSIXct(data$Date)
  
  df_long <- melt(data, id.vars = "Date", variable.name = "Pair", value.name = "Correlation")
  
  p <- ggplot(df_long, aes(x = Date, y = Correlation, color = Pair)) +
    geom_line() +
    theme_minimal() +
    labs(title = paste("Dynamic Correlations –", firm),
         x = "Date", y = "Correlation") +
    theme(legend.position = "bottom")
  
  print(p)
  ggsave(paste0("Plots_DCC_Correlations2/", firm, "_DCC.png"), p, width = 8, height = 4, dpi = 300)
}



#######################################################
# DCC–GARCH(1,1)-t: Model Evaluation (AIC, BIC, LogLik, MAE)
#######################################################

library(rmgarch)
library(xts)

dcc_eval <- data.frame(
  Firm = character(),
  LogLik = numeric(),
  AIC = numeric(),
  BIC = numeric(),
  MAE = numeric(),
  stringsAsFactors = FALSE
)

for (firm in companies) {
  file_path <- paste0("DCC_Results/DCC_Fit_", firm, ".rds")
  if (!file.exists(file_path)) {
    cat("⚠️ No DCC result found for", firm, "\n")
    next
  }
  
  fit <- readRDS(file_path)
  
  # --- Log-likelihood, AIC, BIC ---
  loglik <- likelihood(fit)
  n_params <- length(coef(fit))           # total number of estimated parameters
  n_obs <- nrow(fitted(fit))              # number of observations
  AIC_val <- -2 * loglik + 2 * n_params
  BIC_val <- -2 * loglik + log(n_obs) * n_params
  
  # --- Mean Absolute Error (MAE) ---
  subset_vars <- c(oils, firm)
  actual <- as.matrix(na.omit(returns[, subset_vars]))
  fitted_vals <- as.matrix(fitted(fit))
  
  # Align dimensions (just in case)
  min_len <- min(nrow(actual), nrow(fitted_vals))
  actual <- actual[(nrow(actual) - min_len + 1):nrow(actual), ]
  fitted_vals <- fitted_vals[(nrow(fitted_vals) - min_len + 1):nrow(fitted_vals), ]
  
  mae <- mean(abs(actual - fitted_vals), na.rm = TRUE)
  
  # --- Store results ---
  dcc_eval <- rbind(
    dcc_eval,
    data.frame(
      Firm = firm,
      LogLik = loglik,
      AIC = AIC_val,
      BIC = BIC_val,
      MAE = mae
    )
  )
  
  cat("✅ DCC Evaluation saved for", firm, "\n")
}

# --- Save evaluation results ---
write.csv(dcc_eval, "DCC_Model_Evaluation.csv", row.names = FALSE)
cat("\n✅ DCC Model evaluation table created: DCC_Model_Evaluation.csv\n")



############################################################
# 📈 Plot DCC–GARCH(1,1)-t Volatilities and Stationarity Test
# Author: Péter Lemnyi
############################################################

############################################################
# 📊 DCC–GARCH(1,1)-t: Company Volatility Extraction & Test
# Author: Péter Lemnyi
############################################################

library(xts)
library(ggplot2)
library(tseries)

# --- Settings ---
setwd("C:/Users/Dell/Desktop/EKÖP/Adatok")
input_dir  <- "DCC_Results2"
output_dir <- "Plots_DCC_FirmVols"
dir.create(output_dir, showWarnings = FALSE)

# --- Identify all DCC volatility CSVs ---
files <- list.files(input_dir, pattern = "DCC_Volatilities_.*\\.csv$", full.names = TRUE)

# --- Loop through each file ---
for (f in files) {
  firm <- gsub(".*DCC_Volatilities_|\\.csv", "", f)
  df <- read.csv(f)
  df$Date <- as.POSIXct(df$Date)
  
  # --- Extract only firm's volatility column ---
  if (!(firm %in% colnames(df))) next
  df_firm <- data.frame(Date = df$Date, Volatility = df[[firm]])
  
  # --- Plot firm's volatility time series ---
  p <- ggplot(df_firm, aes(x = Date, y = Volatility)) +
    geom_line(color = "steelblue", linewidth = 0.8) +
    theme_minimal(base_size = 12) +
    labs(
      title = paste("DCC–GARCH(1,1)-t Volatility –", firm),
      x = "Date",
      y = "Conditional Volatility"
    ) +
    theme(plot.title = element_text(hjust = 0.5))
  
  print(p)
  
  # --- Save plot ---
  ggsave(
    filename = paste0(output_dir, "/DCC_Volatility_", firm, ".png"),
    plot = p, width = 8, height = 4, dpi = 300
  )
  
  # --- Stationarity diagnostics ---
  adf_result <- adf.test(df_firm$Volatility, alternative = "stationary")
  cat("\n----------------------------------------------\n")
  cat("Firm:", firm, "\n")
  cat("ADF p-value:", round(adf_result$p.value, 4), "\n")
  if (adf_result$p.value < 0.05) {
    cat("✅ Likely stationary.\n")
  } else {
    cat("⚠️ Possibly non-stationary (consider log or difference).\n")
  }
}










###################################### Diebold and yilmaz ###################################### 


library(ConnectednessApproach)
library(knitr)
library(vars)

sum(is.na(Vol_all))
#Vol_all <- na.approx(Vol_all)


# VAR with lag selection
lag_selection <- VARselect(Vol_all, lag.max = 10, type = "const")
print(lag_selection$selection)
# AIC=8, HQ=2, SC=1, FPE=8

nlag <- lag_selection$selection[["AIC(n)"]] 

# === 4. Estimate VAR Model ===
Var_vol <- VAR(Vol_all, p = nlag, type = "const")
summary(Var_vol)

?ConnectednessApproach

# statikus
dca = ConnectednessApproach(Vol_all,
                            nlag=2,
                            nfore=10,
                            model="VAR",
                            corrected=TRUE,
                            window.size=NULL,
                            connectedness="Time",
                            Connectedness_config = list(
                              TimeConnectedness=list(generalized=TRUE)))

knitr::kable(dca$TABLE)

# dinamikus base
dynamic_ca = ConnectednessApproach(Vol_all,
                                   nlag=2,
                                   nfore=10,
                                   model="VAR",
                                   corrected=TRUE,
                                   connectedness="Time",
                                   window.size=200,
                                   Connectedness_config = list(
                                     TimeConnectedness=list(generalized=TRUE)))

knitr::kable(dynamic_ca$TABLE)

PlotTCI(dynamic_ca, ylim=c(0,100))
PlotTO(dynamic_ca, ylim=c(0,250))
PlotFROM(dynamic_ca, ylim=c(0,60))
PlotNET(dynamic_ca, ylim=c(-150,150))
PlotNPDC(dynamic_ca, ylim=c(-50,50))
# PlotPCI(dynamic_ca)
PlotNPT(dynamic_ca)



# dinamikus tesztelgetés
dynamic_ca = ConnectednessApproach(Vol_all,
                                   nlag=2,
                                   nfore=10,
                                   model="VAR",
                                   corrected=TRUE,
                                   connectedness="Time",
                                   window.size=500,
                                   Connectedness_config = list(
                                     TimeConnectedness=list(generalized=TRUE)))

knitr::kable(dynamic_ca$TABLE)

PlotTCI(dynamic_ca, ylim=c(0,100))
PlotTO(dynamic_ca, ylim=c(0,150))
PlotFROM(dynamic_ca, ylim=c(0,100))
PlotNET(dynamic_ca, ylim=c(-100,100))
PlotNPDC(dynamic_ca, ylim=c(-30,30))
PlotPCI(dynamic_ca) #  pairwise connectedness index
PlotNPT(dynamic_ca)




##############################################
# Diebold & Yilmaz (2012) Connectedness
# Keep only Ural (exclude Brent and WTI)
##############################################

library(ConnectednessApproach)
library(knitr)
library(vars)
library(zoo)

# --- 1. Keep only Brent + CEE oil companies ---
# Make sure the names exactly match your dataset (check colnames(Vol_all))
Vol_ural <- Vol_all[, colnames(Vol_all) %in% c(
  "Ural", "INA", "MOL", "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen"
)]

# --- 2. Check and handle missing values ---
sum(is.na(Vol_ural))
# If any missing values:
# Vol_ural <- na.approx(Vol_ural)

# --- 3. VAR lag selection (Information Criteria) ---
lag_selection <- VARselect(Vol_ural, lag.max = 10, type = "const")
print(lag_selection$selection)
# Example: AIC = 6, HQ = 1, SC = 1, FPE = 6


# --- 6. Dynamic (rolling-window) connectedness ---
dynamic_ca_ural <- ConnectednessApproach(
  Vol_ural,
  nlag = 2,
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  window.size = 250,             # rolling window size
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

knitr::kable(dynamic_ca_ural$TABLE)

# --- 7. Plot Dynamic Connectedness ---
PlotTCI(dynamic_ca_ural, ylim = c(0, 100))
PlotTO(dynamic_ca_ural, ylim = c(0, 250))
PlotFROM(dynamic_ca_ural, ylim = c(0, 150))
PlotNET(dynamic_ca_ural, ylim = c(-150, 150))
PlotNPDC(dynamic_ca_ural, ylim = c(-50, 50))
PlotPCI(dynamic_ca_ural)
PlotNPT(dynamic_ca_ural)







##############################################
# Diebold & Yilmaz (2012) Connectedness
# 3 oils + company
##############################################

library(ConnectednessApproach)
library(knitr)
library(vars)
library(zoo)

# --- 1. Keep only Brent + CEE oil companies ---
# Make sure the names exactly match your dataset (check colnames(Vol_all))
Vol_ina <- Vol_all[, colnames(Vol_all) %in% c(
  "Brent", "WTI", "Ural", "INA"
)]

# --- 2. Check and handle missing values ---
sum(is.na(Vol_ina))
# If any missing values:
# Vol_ina <- na.approx(Vol_ina)

# --- 3. VAR lag selection (Information Criteria) ---
lag_selection <- VARselect(Vol_ina, lag.max = 10, type = "const")
print(lag_selection$selection)
# Example: AIC = 6, HQ = 1, SC = 1, FPE = 6

# --- 4. Static (full-sample) connectedness ---
dca <- ConnectednessApproach(
  Vol_ina,
  nlag = 5,                     # or use AIC-optimal lag from VARselect
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  window.size = NULL,            # full sample
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

# --- 5. Display connectedness table ---
knitr::kable(dca$TABLE, digits = 2)


# --- 6. Dynamic (rolling-window) connectedness ---
dynamic_ca <- ConnectednessApproach(
  Vol_ina,
  nlag = 6,
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  window.size = 200,             # rolling window size
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

# --- 7. Plot Dynamic Connectedness ---
PlotTCI(dynamic_ca, ylim = c(0, 100))
PlotTO(dynamic_ca, ylim = c(0, 250))
PlotFROM(dynamic_ca, ylim = c(0, 150))
PlotNET(dynamic_ca, ylim = c(-150, 150))
PlotNPDC(dynamic_ca, ylim = c(-50, 50))
# PlotPCI(dynamic_ca)
PlotNPT(dynamic_ca)




?ConnectednessApproach




######################################################################Pre vs Post war #################################################



library(ConnectednessApproach)
library(ggplot2)
library(reshape2)
library(dplyr)
library(scales)
library(knitr)

# --- 1. Split sample -------------------------------------------------
break_pre_end    <- as.POSIXct("2022-08-31")
break_post_start <- as.POSIXct("2022-09-01")

Vol_pre  <- Vol_all[index(Vol_all) <= break_pre_end, ]
Vol_post <- Vol_all[index(Vol_all) >= break_post_start, ]

# --- 2. Run Connectedness Approach for both periods -----------------
nlag_use <- 8  # choose same lag for fairness

dca_pre <- ConnectednessApproach(
  Vol_pre,
  nlag = nlag_use, nfore = 10, model = "VAR",
  corrected = TRUE, connectedness = "Time", window.size = NULL,
  Connectedness_config = list(TimeConnectedness = list(generalized = TRUE))
)

dca_post <- ConnectednessApproach(
  Vol_post,
  nlag = nlag_use, nfore = 10, model = "VAR",
  corrected = TRUE, connectedness = "Time", window.size = NULL,
  Connectedness_config = list(TimeConnectedness = list(generalized = TRUE))
)

# --- 3. Extract results ---------------------------------------------
pre_TCI  <- round(dca_pre$TCI, 2)
post_TCI <- round(dca_post$TCI, 2)

cat("\n================= Total Connectedness Index (TCI) =================")
cat("\nPre-war (until Aug 2022):", pre_TCI, "%")
cat("\nPost-war (since Sep 2022):", post_TCI, "%")
cat("\nChange (Post - Pre):", round(post_TCI - pre_TCI, 2), "%")
cat("\n=================================================================\n")

# Directional spillovers
pre_dir  <- data.frame(Asset = rownames(dca_pre$TO), TO = dca_pre$TO, FROM = dca_pre$FROM, NET = dca_pre$NET)
post_dir <- data.frame(Asset = rownames(dca_post$TO), TO = dca_post$TO, FROM = dca_post$FROM, NET = dca_post$NET)

# --- 4. Visual comparison of Total Connectedness --------------------
TCI_df <- data.frame(
  Period = c("Pre-War", "Post-War"),
  TCI = c(pre_TCI, post_TCI)
)

ggplot(TCI_df, aes(x = Period, y = TCI, fill = Period)) +
  geom_col(width = 0.5, color = "black") +
  geom_text(aes(label = paste0(round(TCI, 1), "%")), vjust = -0.3, size = 5) +
  scale_fill_manual(values = c("#2874A6", "#A93226")) +
  labs(
    title = "Total Connectedness Index (Pre- vs Post-War)",
    subtitle = "Based on Diebold–Yilmaz (2012) framework with GARCH(1,1) volatilities",
    y = "Total Connectedness Index (%)", x = ""
  ) +
  ylim(0, 100) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

ggsave("DY_TCI_PrePost.png", width = 7, height = 5, dpi = 300)





################################################################## time varying - rolling window approach #########################################################



##############################################################
# Dynamic (Time-Varying) Diebold–Yilmaz Connectedness (DY, 2014)
# 200-day rolling window, using ConnectednessApproach package
##############################################################

library(ConnectednessApproach)
library(ggplot2)
library(dplyr)
library(scales)
library(zoo)

# === 1. Input: GARCH(1,1) volatility data ===
# Ensure your 'Vol_all' xts/zoo object exists and has column names:
# "Brent", "WTI", "Ural", "INA", "MOL", "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen"

cat("\nStarting dynamic connectedness estimation (rolling window = 200)...\n")

# === 2. Parameters ===
nlag_use <- nlag          # use same VAR lag as static DY or from VARselect()
nfore_use <- 10        # forecast horizon
window_size <- 200     # rolling window length

# === 3. Estimate dynamic (rolling) connectedness ===
dynamic_dy <- ConnectednessApproach(
  Vol_all,
  nlag = nlag_use,
  nfore = nfore_use,
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  window.size = window_size,
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE)
  )
)

cat("\n✅ Rolling DY estimation finished.\n")

# === 4. Extract time-varying results ===

# Total Connectedness Index (TCI)
TCI_df <- data.frame(Date = index(dynamic_dy$TCI),
                     TCI = coredata(dynamic_dy$TCI))

# Directional NET spillovers (TO − FROM)
NET_df <- data.frame(Date = index(dynamic_dy$NET),
                     coredata(dynamic_dy$NET))

# Optional: save results for reproducibility
write.csv(TCI_df, "DY_Rolling_TCI.csv", row.names = FALSE)
write.csv(NET_df, "DY_Rolling_NET.csv", row.names = FALSE)

library(ggplot2)
library(scales)
library(dplyr)

# 1️⃣ Rebuild Date column from your original volatility index
# dynamic_dy$TCI is shorter than Vol_all because of rolling window (e.g. 4840 - 200)
# So we align the last N rows:
real_dates <- index(Vol_all)[(length(index(Vol_all)) - nrow(dynamic_dy$TCI) + 1):length(index(Vol_all))]

TCI_df <- data.frame(
  Date = as.Date(real_dates),
  TCI = as.numeric(dynamic_dy$TCI)
)

# 2️⃣ Clean any NAs
TCI_df <- TCI_df %>% filter(!is.na(TCI))

# 3️⃣ High-quality plot
ggplot(TCI_df, aes(x = Date, y = TCI)) +
  geom_line(color = "#2471A3", linewidth = 1.1) +
  geom_smooth(se = FALSE, color = "gray60", linewidth = 0.5, linetype = "dotted") +
  
  # Event markers
  geom_vline(xintercept = as.Date("2022-02-24"), linetype = "dashed", color = "black", linewidth = 0.8) +
  geom_vline(xintercept = as.Date("2022-12-05"), linetype = "dashed", color = "#8E44AD", linewidth = 0.8) +
  
  annotate("text", x = as.Date("2022-02-24"), y = max(TCI_df$TCI, na.rm = TRUE)*0.97,
           label = "Invasion of Ukraine", angle = 90, size = 3.3, vjust = -0.5, color = "black") +
  annotate("text", x = as.Date("2022-12-05"), y = max(TCI_df$TCI, na.rm = TRUE)*0.97,
           label = "EU Oil Embargo", angle = 90, size = 3.3, vjust = -0.5, color = "#8E44AD") +
  
  scale_x_date(
    breaks = pretty_breaks(n = 10),
    date_labels = "%Y"
  ) +
  labs(
    title = "Dynamic Total Connectedness Index (200-day Rolling Window)",
    subtitle = "CEE oil companies and oil benchmarks — GARCH(1,1) volatility spillovers",
    x = "Year",
    y = "Total Connectedness Index (%)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

ggsave("DY_TCI_PERVSPOST.png", width = 9, height = 5, dpi = 300)





library(ggplot2)
library(scales)
library(dplyr)
library(tidyr)

# 1️⃣ Real rolling window dates
real_dates <- index(Vol_all)[(length(index(Vol_all)) - nrow(dynamic_dy$NET) + 1):length(index(Vol_all))]

# 2️⃣ Convert NET matrix to data frame
NET_matrix <- as.data.frame(dynamic_dy$NET)

# Adjust to your actual variable order
colnames(NET_matrix) <- c("Brent", "WTI", "Ural", "Ina", "MOL",
                          "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen")

# Check column names
print(colnames(NET_matrix))

# 3️⃣ Create aligned NET data frame (adjust names if necessary)
NET_df <- data.frame(
  Date  = as.Date(real_dates),
  Brent = as.numeric(NET_matrix[,"Brent"]),
  Ural  = as.numeric(NET_matrix[,"Ural"])
)

# 4️⃣ Clean missing data
NET_df <- NET_df %>% filter(!is.na(Brent) & !is.na(Ural))

# 5️⃣ Convert to long format
NET_long <- NET_df %>%
  pivot_longer(cols = c("Brent", "Ural"),
               names_to = "Asset",
               values_to = "Net_Spillover")

# 6️⃣ Plot
ggplot(NET_long, aes(x = Date, y = Net_Spillover, color = Asset)) +
  geom_line(linewidth = 1.0, alpha = 0.9) +
  
  # Events
  geom_vline(xintercept = as.Date("2022-02-24"), linetype = "dashed", color = "black", linewidth = 0.8) +
  geom_vline(xintercept = as.Date("2022-12-05"), linetype = "dashed", color = "#8E44AD", linewidth = 0.8) +
  
  annotate("text", x = as.Date("2022-02-24"), y = max(NET_long$Net_Spillover, na.rm = TRUE)*0.9,
           label = "Invasion of Ukraine", angle = 90, size = 3.3, color = "black", vjust = -0.5) +
  annotate("text", x = as.Date("2022-12-05"), y = max(NET_long$Net_Spillover, na.rm = TRUE)*0.9,
           label = "EU Oil Embargo", angle = 90, size = 3.3, color = "#8E44AD", vjust = -0.5) +
  
  scale_color_manual(values = c("Brent" = "#1F618D", "Ural" = "#C0392B")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  
  labs(
    title = "Dynamic Net Spillovers: Brent vs Ural",
    subtitle = "200-day rolling Diebold–Yilmaz connectedness (based on GARCH(1,1) volatilities)",
    y = "Net Spillover (%)",
    x = "Year",
    color = "Asset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

# 7️⃣ Save clean figure
ggsave("DY_NET_Ural_Brent.png", width = 9, height = 5, dpi = 300)












library(zoo)
library(ggplot2)
library(dplyr)
library(scales)

# --- 1. Prepare data (NET_df already created earlier) ---
# Ensure no NA values
NET_df_clean <- NET_df %>% 
  filter(!is.na(Brent) & !is.na(Ural)) %>%
  arrange(Date)

# --- 2. Compute 200-day rolling correlation ---
roll_window <- 200

NET_df_clean$RollingCorr <- rollapply(
  data = NET_df_clean[, c("Brent", "Ural")],
  width = roll_window,
  FUN = function(x) cor(x[,1], x[,2], use = "pairwise.complete.obs"),
  by.column = FALSE,
  align = "right",
  fill = NA
)

# --- 3. Compute pre/post averages for interpretation ---
pre_period  <- NET_df_clean %>% filter(Date < as.Date("2022-02-24"))
post_period <- NET_df_clean %>% filter(Date >= as.Date("2022-02-24"))

mean_pre  <- mean(pre_period$RollingCorr, na.rm = TRUE)
mean_post <- mean(post_period$RollingCorr, na.rm = TRUE)

cat("\n===============================================")
cat("\nRolling Correlation (200-day window): Brent vs Ural")
cat("\n-----------------------------------------------")
cat("\nMean correlation before Feb 2022 :", round(mean_pre, 3))
cat("\nMean correlation after Feb 2022  :", round(mean_post, 3))
cat("\nDifference (post - pre)          :", round(mean_post - mean_pre, 3))
cat("\n===============================================\n\n")

# --- 4. Plot rolling correlation over time ---
ggplot(NET_df_clean, aes(x = Date, y = RollingCorr)) +
  geom_line(color = "#2E86C1", linewidth = 1.1) +
  geom_hline(yintercept = 0, linetype = "dotted", color = "gray40") +
  
  # Mark key geopolitical events
  geom_vline(xintercept = as.Date("2022-02-24"), linetype = "dashed",
             color = "black", linewidth = 0.8) +
  geom_vline(xintercept = as.Date("2022-12-05"), linetype = "dashed",
             color = "#8E44AD", linewidth = 0.8) +
  annotate("text", x = as.Date("2022-02-24"), y = 0.95, label = "Invasion of Ukraine",
           angle = 90, vjust = -0.5, hjust = 1, size = 3.3) +
  annotate("text", x = as.Date("2022-12-05"), y = 0.95, label = "EU Oil Embargo",
           angle = 90, vjust = -0.5, hjust = 1, size = 3.3, color = "#8E44AD") +
  
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = scales::number_format(accuracy = 0.1),
                     limits = c(-1, 1)) +
  
  labs(
    title = "Rolling Correlation of Net Spillovers (Brent vs Ural)",
    subtitle = "200-day rolling window — based on Diebold–Yilmaz Net Spillovers from GARCH(1,1) volatilities",
    y = "Rolling correlation (Brent vs Ural)",
    x = "Year"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# --- 5. Save output ---
ggsave("DY_RollingCorr_Brent_Ural.png", width = 9, height = 5, dpi = 300)
















































##############################################
# Diebold & Yilmaz (2012) Connectedness (excluding Ural)
##############################################

library(ConnectednessApproach)
library(knitr)
library(vars)
library(zoo)

# --- 1. Remove "Ural" column ---
# Make sure the column name matches exactly (check colnames(Vol_all))
Vol_exUral <- Vol_all[, !colnames(Vol_all) %in% c("Ural")]

# --- 2. Check for missing values ---
sum(is.na(Vol_exUral))
# If there are any NAs, interpolate them
# Vol_exUral <- na.approx(Vol_exUral)

# --- 3. VAR lag selection based on ICs ---
lag_selection <- VARselect(Vol_exUral, lag.max = 10, type = "const")
print(lag_selection$selection)
# Example result comment:
# AIC = 8, HQ = 1, SC = 1, FPE = 8

# --- 4. Static Connectedness Table (full sample) ---
dca <- ConnectednessApproach(
  Vol_exUral,
  nlag = 8,                     # or replace with your chosen lag from VARselect
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  window.size = NULL,            # full sample (static)
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

# Display connectedness table
knitr::kable(dca$TABLE, digits = 2)



# --- 5. Dynamic Connectedness (rolling window = 200) ---
dynamic_ca <- ConnectednessApproach(
  Vol_exUral,
  nlag = 8,
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  window.size = 200,             # rolling window
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

# --- 6. Plot Dynamic Connectedness ---
PlotTCI(dynamic_ca, ylim = c(0, 100))
PlotTO(dynamic_ca, ylim = c(0, 250))
PlotFROM(dynamic_ca, ylim = c(0, 60))
PlotNET(dynamic_ca, ylim = c(-200, 200))
PlotNPDC(dynamic_ca, ylim = c(-50, 50))
# PlotPCI(dynamic_ca)
PlotNPT(dynamic_ca)







##############################################
# Diebold & Yilmaz (2012) Connectedness
# Keep only Brent (exclude WTI and Ural)
##############################################

library(ConnectednessApproach)
library(knitr)
library(vars)
library(zoo)

# --- 1. Keep only Brent + CEE oil companies ---
# Make sure the names exactly match your dataset (check colnames(Vol_all))
Vol_brent <- Vol_all[, colnames(Vol_all) %in% c(
  "Brent", "INA", "MOL", "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen"
)]

# --- 2. Check and handle missing values ---
sum(is.na(Vol_brent))
# If any missing values:
# Vol_brent <- na.approx(Vol_brent)

# --- 3. VAR lag selection (Information Criteria) ---
lag_selection <- VARselect(Vol_brent, lag.max = 10, type = "const")
print(lag_selection$selection)
# Example: AIC = 5, HQ = 1, SC = 1, FPE = 5

# --- 4. Static (full-sample) connectedness ---
dca <- ConnectednessApproach(
  Vol_brent,
  nlag = 5,                     # or use AIC-optimal lag from VARselect
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  window.size = NULL,            # full sample
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

# --- 5. Display connectedness table ---
knitr::kable(dca$TABLE, digits = 2)


# --- 6. Dynamic (rolling-window) connectedness ---
dynamic_ca <- ConnectednessApproach(
  Vol_brent,
  nlag = 5,
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  window.size = 200,             # rolling window size
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

# --- 7. Plot Dynamic Connectedness ---
PlotTCI(dynamic_ca, ylim = c(0, 100))
PlotTO(dynamic_ca, ylim = c(0, 250))
PlotFROM(dynamic_ca, ylim = c(0, 60))
PlotNET(dynamic_ca, ylim = c(-100, 100))
PlotNPDC(dynamic_ca, ylim = c(-50, 50))
# PlotPCI(dynamic_ca)
PlotNPT(dynamic_ca)






##############################################
# Diebold & Yilmaz (2012) Connectedness
# Keep only WTI (exclude Brent and Ural)
##############################################

library(ConnectednessApproach)
library(knitr)
library(vars)
library(zoo)

# --- 1. Keep only Brent + CEE oil companies ---
# Make sure the names exactly match your dataset (check colnames(Vol_all))
Vol_wti <- Vol_all[, colnames(Vol_all) %in% c(
  "WTI", "INA", "MOL", "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen"
)]

# --- 2. Check and handle missing values ---
sum(is.na(Vol_wti))
# If any missing values:
# Vol_wti <- na.approx(Vol_wti)

# --- 3. VAR lag selection (Information Criteria) ---
lag_selection <- VARselect(Vol_wti, lag.max = 10, type = "const")
print(lag_selection$selection)
# Example: AIC = 5, HQ = 1, SC = 1, FPE = 5

# --- 4. Static (full-sample) connectedness ---
dca <- ConnectednessApproach(
  Vol_wti,
  nlag = 5,                     # or use AIC-optimal lag from VARselect
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  window.size = NULL,            # full sample
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

# --- 5. Display connectedness table ---
knitr::kable(dca$TABLE, digits = 2)


# --- 6. Dynamic (rolling-window) connectedness ---
dynamic_ca <- ConnectednessApproach(
  Vol_wti,
  nlag = 5,
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  window.size = 200,             # rolling window size
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

# --- 7. Plot Dynamic Connectedness ---
PlotTCI(dynamic_ca, ylim = c(0, 100))
PlotTO(dynamic_ca, ylim = c(0, 250))
PlotFROM(dynamic_ca, ylim = c(0, 60))
PlotNET(dynamic_ca, ylim = c(-100, 100))
PlotNPDC(dynamic_ca, ylim = c(-50, 50))
# PlotPCI(dynamic_ca)
PlotNPT(dynamic_ca)





##############################################
# Diebold & Yilmaz (2012) Connectedness
# Keep only Ural (exclude Brent and WTI)
##############################################

library(ConnectednessApproach)
library(knitr)
library(vars)
library(zoo)

# --- 1. Keep only Brent + CEE oil companies ---
# Make sure the names exactly match your dataset (check colnames(Vol_all))
Vol_ural <- Vol_all[, colnames(Vol_all) %in% c(
  "Ural", "INA", "MOL", "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen"
)]

# --- 2. Check and handle missing values ---
sum(is.na(Vol_ural))
# If any missing values:
# Vol_ural <- na.approx(Vol_ural)

# --- 3. VAR lag selection (Information Criteria) ---
lag_selection <- VARselect(Vol_ural, lag.max = 10, type = "const")
print(lag_selection$selection)
# Example: AIC = 6, HQ = 1, SC = 1, FPE = 6

# --- 4. Static (full-sample) connectedness ---
dca <- ConnectednessApproach(
  Vol_ural,
  nlag = 6,                     # or use AIC-optimal lag from VARselect
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  window.size = NULL,            # full sample
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

# --- 5. Display connectedness table ---
knitr::kable(dca$TABLE, digits = 2)


# --- 6. Dynamic (rolling-window) connectedness ---
dynamic_ca <- ConnectednessApproach(
  Vol_ural,
  nlag = 6,
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  window.size = 200,             # rolling window size
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

# --- 7. Plot Dynamic Connectedness ---
PlotTCI(dynamic_ca, ylim = c(0, 100))
PlotTO(dynamic_ca, ylim = c(0, 250))
PlotFROM(dynamic_ca, ylim = c(0, 150))
PlotNET(dynamic_ca, ylim = c(-150, 150))
PlotNPDC(dynamic_ca, ylim = c(-50, 50))
# PlotPCI(dynamic_ca)
PlotNPT(dynamic_ca)







##############################################
# Diebold & Yilmaz (2012) Connectedness
# 3 oils + company
##############################################

library(ConnectednessApproach)
library(knitr)
library(vars)
library(zoo)

# --- 1. Keep only Brent + CEE oil companies ---
# Make sure the names exactly match your dataset (check colnames(Vol_all))
Vol_ina <- Vol_all[, colnames(Vol_all) %in% c(
   "Brent", "WTI", "Ural", "INA"
)]

# --- 2. Check and handle missing values ---
sum(is.na(Vol_ina))
# If any missing values:
# Vol_ina <- na.approx(Vol_ina)

# --- 3. VAR lag selection (Information Criteria) ---
lag_selection <- VARselect(Vol_ina, lag.max = 10, type = "const")
print(lag_selection$selection)
# Example: AIC = 6, HQ = 1, SC = 1, FPE = 6

# --- 4. Static (full-sample) connectedness ---
dca <- ConnectednessApproach(
  Vol_ina,
  nlag = 5,                     # or use AIC-optimal lag from VARselect
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  window.size = NULL,            # full sample
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

# --- 5. Display connectedness table ---
knitr::kable(dca$TABLE, digits = 2)


# --- 6. Dynamic (rolling-window) connectedness ---
dynamic_ca <- ConnectednessApproach(
  Vol_ina,
  nlag = 6,
  nfore = 10,
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  window.size = 200,             # rolling window size
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE))
)

# --- 7. Plot Dynamic Connectedness ---
PlotTCI(dynamic_ca, ylim = c(0, 100))
PlotTO(dynamic_ca, ylim = c(0, 250))
PlotFROM(dynamic_ca, ylim = c(0, 150))
PlotNET(dynamic_ca, ylim = c(-150, 150))
PlotNPDC(dynamic_ca, ylim = c(-50, 50))
# PlotPCI(dynamic_ca)
PlotNPT(dynamic_ca)








