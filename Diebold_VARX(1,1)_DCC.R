############################################################
# 📊 VARX(1,1) Estimation and Diagnostics
# Author: Péter Lemnyi
############################################################

# --- Load Packages ---
library(xts)
library(ggplot2)
library(tseries)
library(readxl)
library(vars)

#-----------------------------------------------------------
# 1️⃣ Load Data and Convert to xts
#-----------------------------------------------------------
setwd("C:/Users/Dell/Desktop/EKÖP/Adatok")

databaseDY <- read_excel("DCC_vol.xlsx")
date <- as.POSIXct(databaseDY$Date, format = "%d.%m.%Y")

# Convert to xts
vol_all <- xts(databaseDY[ , -1], order.by = date)

#-----------------------------------------------------------
# 2️⃣ Split Endogenous & Exogenous Variables
#-----------------------------------------------------------
oils <- vol_all[, c("Brent", "WTI", "Ural")]
companies <- vol_all[, c("Ina", "MOL", "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen")]

#-----------------------------------------------------------
# 3️⃣ Create 1 lag of exogenous variables (VARX(1,1))
#-----------------------------------------------------------
oil_lag1 <- stats::lag(oils, k = 1)

exog_vars <- merge(oils, oil_lag1)
colnames(exog_vars) <- c(
  paste0(colnames(oils), "_L0"),
  paste0(colnames(oils), "_L1")
)

#-----------------------------------------------------------
# 4️⃣ Align Datasets and Remove Missing Values
#-----------------------------------------------------------
aligned <- na.omit(merge(companies, exog_vars))
companies_aligned <- aligned[, colnames(companies)]
exog_aligned <- aligned[, colnames(exog_vars)]

#-----------------------------------------------------------
# 5️⃣ Ensure Numeric Data Types (critical fix)
#-----------------------------------------------------------
companies_aligned <- data.frame(lapply(companies_aligned, function(x) as.numeric(as.character(x))))
exog_aligned <- data.frame(lapply(exog_aligned, function(x) as.numeric(as.character(x))))

cat("✅ Final sample size:", nrow(companies_aligned), "observations\n")


# Use the aligned endogenous dataset (without exogenous vars)
lag_selection <- VARselect(
  companies_aligned,
  lag.max = 10,       # check up to 10 lags
  type = "const"      # include constant term
)

# Display results
lag_selection$selection
# AIC=5
# HQ=1
# SC=1



#-----------------------------------------------------------
# 6️⃣ Estimate VARX(1,1)
#-----------------------------------------------------------
varx_model <- vars::VAR(
  y = companies_aligned,
  p = 1,               # 1 lag of endogenous vars
  type = "const",
  exogen = as.matrix(exog_aligned)  # exogenous vars with 1 lag
)

?serial.test
serial.test(varx_model, lags.bg = 5, type = "ES")
serial.test(varx_model, lags.bg = 10, type = "BG")
acf(resid(varx_model)[, "MOL"], main = "ACF – MOL residuals")

#-----------------------------------------------------------
# 7️⃣ Summary & Diagnostics
#-----------------------------------------------------------
summary(varx_model)

# Information Criteria
cat("\nInformation Criteria:\n")
print(c(AIC = AIC(varx_model), BIC = BIC(varx_model)))

# Residual autocorrelation (Portmanteau test)
cat("\nPortmanteau test for residual autocorrelation:\n")
serial_test <- serial.test(varx_model, lags.pt = 10, type = "PT.asymptotic")
print(serial_test$serial)

# Stability check (roots must be < 1)
cat("\nStability check (modulus of roots):\n")
print(Mod(roots(varx_model)))

#-----------------------------------------------------------
# 8️⃣ Optional: Plot Stability
#-----------------------------------------------------------
plot(stability(varx_model), main = "VARX(1,1) Stability (Inverse Roots of AR Characteristic Polynomial)")


############################################################
# 🔄 Diebold–Yilmaz Connectedness from VARX(2,2) Residuals
# Author: Péter Lemnyi
############################################################

library(ConnectednessApproach)
library(vars)
library(xts)

############################################################
# ✅ Extract Residuals from VARX(2,2) properly
############################################################

# Residuals matrix (already in correct order)
residuals_varx <- resid(varx_model)

# Match correct dates (keep last 4832)
date_resid <- tail(index(aligned), nrow(residuals_varx))

# Convert to xts
residuals_xts <- xts(residuals_varx, order.by = date_resid)
colnames(residuals_xts) <- colnames(companies_aligned)

# Check dimensions
cat("✅ Residuals xts created with", nrow(residuals_xts), "rows\n")
head(residuals_xts)

#-----------------------------------------------------------
# 2️⃣ Estimate Connectedness (Static)
#-----------------------------------------------------------
dca_static <- ConnectednessApproach(
  residuals_xts,
  nlag = 1,           # same lag as VARX
  nfore = 10,         # 10-step-ahead FEVD horizon
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE)
  )
)


# --- 3. Display connectedness table ---
knitr::kable(dca_static$TABLE, digits = 2)






#-----------------------------------------------------------
# 4️⃣ Dynamic Connectedness (Rolling Window)
#-----------------------------------------------------------
# 200-day rolling window (example)
dca_dynamic <- ConnectednessApproach(
  residuals_xts,
  nlag = 1,
  nfore = 10,
  window.size = 200,     # rolling window length
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE)
  )
)


knitr::kable(dca_dynamic$TABLE, digits = 2)


# Plot connectedness indices
PlotTCI(dca_dynamic, ylim = c(0, 100))
PlotTO(dca_dynamic, ylim = c(0, 100))
PlotFROM(dca_dynamic, ylim = c(0, 100))
PlotNET(dca_dynamic, ylim = c(-60, 60))
PlotNET(dca_dynamic, ylim = c(-100, 100))


#-----------------------------------------------------------
# 4️⃣ Dynamic Connectedness (Rolling Window)
#-----------------------------------------------------------
# 250-day rolling window (example)
dca_dynamic <- ConnectednessApproach(
  residuals_xts,
  nlag = 1,
  nfore = 10,
  window.size = 250,     # rolling window length
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE)
  )
)


knitr::kable(dca_dynamic$TABLE, digits = 2)

# --- Plot TCI with custom title ---
p <- PlotTCI(dca_dynamic, ylim = c(0, 100)) +
  ggtitle("Dynamic Total Connectedness Index (250-day rolling window)") +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14)
  )

# --- Display the plot ---
plot(p)

library(ggplot2)

# Extract dynamic TCI values
tci_data <- as.data.frame(dca_dynamic$TCI)
tci_data$Date <- as.Date(rownames(tci_data))

# Plot with ggplot2
ggplot(tci_data, aes(x = Date, y = TCI)) +
  geom_area(fill = "black") +
  labs(
    title = "Dynamic Total Connectedness Index (250-day rolling window)",
    y = "TCI (%)",
    x = NULL
  ) +
  ylim(0, 100) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

# Plot connectedness indices
PlotTCI(dca_dynamic, ylim = c(0, 100))
PlotTO(dca_dynamic, ylim = c(0, 100))
PlotFROM(dca_dynamic, ylim = c(0, 100))
PlotNET(dca_dynamic, ylim = c(-60, 60))
PlotNET(dca_dynamic, ylim = c(-100, 100))


#-----------------------------------------------------------
# 4️⃣ Dynamic Connectedness (Rolling Window)
#-----------------------------------------------------------
# 300-day rolling window (example)
dca_dynamic <- ConnectednessApproach(
  residuals_xts,
  nlag = 1,
  nfore = 10,
  window.size = 300,     # rolling window length
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE)
  )
)


knitr::kable(dca_dynamic$TABLE, digits = 2)


# Extract dynamic TCI values
tci_data <- as.data.frame(dca_dynamic$TCI)
tci_data$Date <- as.Date(rownames(tci_data))

# Plot with ggplot2
ggplot(tci_data, aes(x = Date, y = TCI)) +
  geom_area(fill = "black") +
  labs(
    title = "Dynamic Total Connectedness Index (300-day rolling window)",
    y = "TCI (%)",
    x = NULL
  ) +
  ylim(0, 100) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

#-----------------------------------------------------------
# 4️⃣ Dynamic Connectedness (Rolling Window)
#-----------------------------------------------------------
# 500-day rolling window (example)
dca_dynamic <- ConnectednessApproach(
  residuals_xts,
  nlag = 1,
  nfore = 10,
  window.size = 500,     # rolling window length
  model = "VAR",
  corrected = TRUE,
  connectedness = "Time",
  Connectedness_config = list(
    TimeConnectedness = list(generalized = TRUE)
  )
)


knitr::kable(dca_dynamic$TABLE, digits = 2)


# Extract dynamic TCI values
tci_data <- as.data.frame(dca_dynamic$TCI)
tci_data$Date <- as.Date(rownames(tci_data))

# Plot with ggplot2
ggplot(tci_data, aes(x = Date, y = TCI)) +
  geom_area(fill = "black") +
  labs(
    title = "Dynamic Total Connectedness Index (500-day rolling window)",
    y = "TCI (%)",
    x = NULL
  ) +
  ylim(0, 100) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

library(ggplot2)
library(scales)
library(dplyr)
library(reshape2)

library(ggplot2)
library(scales)
library(dplyr)
library(reshape2)

# 1️⃣ Extract time index (rolling-window dates)
real_dates <- index(residuals_xts)[
  (length(index(residuals_xts)) - nrow(dca_dynamic$TCI) + 1) :
    length(index(residuals_xts))
]

# 2️⃣ Prepare DataFrames for TO, FROM, NET
TO_df   <- as.data.frame(dca_dynamic$TO)
FROM_df <- as.data.frame(dca_dynamic$FROM)
NET_df  <- as.data.frame(dca_dynamic$NET)

# Add Date column manually
TO_df$Date   <- as.Date(real_dates)
FROM_df$Date <- as.Date(real_dates)
NET_df$Date  <- as.Date(real_dates)

# 3️⃣ Reshape to long format for ggplot
TO_long   <- melt(TO_df,   id.vars = "Date", variable.name = "Firm", value.name = "TO")
FROM_long <- melt(FROM_df, id.vars = "Date", variable.name = "Firm", value.name = "FROM")
NET_long  <- melt(NET_df,  id.vars = "Date", variable.name = "Firm", value.name = "NET")

# 4️⃣ Define unified color palette
cols <- c("#1F77B4", "#FF7F0E", "#2CA02C", "#D62728", "#9467BD",
          "#8C564B", "#17BECF")

#-----------------------------------------------------------
# 5️⃣ TO Connectedness
#-----------------------------------------------------------
ggplot(TO_long, aes(x = Date, y = TO, color = Firm)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = cols) +
  labs(title = "Dynamic 'TO' Connectedness (Volatility Transmitted)",
       subtitle = "200-day rolling window — oil-adjusted volatilities",
       x = "Year", y = "TO (%)", color = "Firm") +
  scale_x_date(breaks = pretty_breaks(n = 10), date_labels = "%Y") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "bottom",
        legend.title = element_text(face = "bold"))

ggsave("DY_VARX_TO_Custom.png", width = 8, height = 4.8, dpi = 400)

#-----------------------------------------------------------
# 6️⃣ FROM Connectedness
#-----------------------------------------------------------
ggplot(FROM_long, aes(x = Date, y = FROM, color = Firm)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = cols) +
  labs(title = "Dynamic 'FROM' Connectedness (Volatility Received)",
       subtitle = "200-day rolling window — oil-adjusted volatilities",
       x = "Year", y = "FROM (%)", color = "Firm") +
  scale_x_date(breaks = pretty_breaks(n = 10), date_labels = "%Y") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "bottom",
        legend.title = element_text(face = "bold"))

ggsave("DY_VARX_FROM_Custom.png", width = 8, height = 4.8, dpi = 400)



#NET_long <- NET_long %>%
#  mutate(NET = ifelse(abs(NET) > 150, NA, NET))  # removes unrealistic outliers

# Faceted plot
ggplot(NET_long, aes(x = Date, y = NET, fill = Firm)) +
  geom_area(alpha = 0.35, color = "black", linewidth = 0.25) +  # fill + thin outline
  geom_hline(yintercept = 0, color = "black", linetype = "dashed") +
  facet_wrap(~ Firm, ncol = 2, scales = "free_y") +
  scale_fill_manual(values = cols) +
  scale_x_date(breaks = pretty_breaks(n = 8), date_labels = "%Y") +
  scale_y_continuous(labels = scales::number_format(accuracy = 1)) +
  labs(
    title = "Dynamic NET Connectedness — CEE Oil Companies",
    x = "Year", y = "NET Connectedness (%)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 12),
    strip.text = element_text(face = "bold", size = 11),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1.2, "lines")
  )

# Save
ggsave("DY_VARX_NET_DCC.png", width = 9, height = 8, dpi = 400)



######################################################################
# 🕊️ Pre- vs Post-War Diebold–Yilmaz Connectedness (VARX Residuals)
# Author: Péter Lemnyi
######################################################################

library(ConnectednessApproach)
library(ggplot2)
library(dplyr)
library(scales)
library(knitr)
library(xts)

#-----------------------------------------------------------
# 1️⃣ Split sample
#-----------------------------------------------------------
break_pre_end    <- as.POSIXct("2022-02-24")
break_post_start <- as.POSIXct("2022-02-25")

# residuals_xts already created earlier from VARX(2,2)
resid_pre  <- residuals_xts[index(residuals_xts) <= break_pre_end, ]
resid_post <- residuals_xts[index(residuals_xts) >= break_post_start, ]

#-----------------------------------------------------------
# 2️⃣ Run Connectedness Approach (same settings for fairness)
#-----------------------------------------------------------
nlag_use <- 1  # use same lag as VARX model
nfore_use <- 10

cat("Running ConnectednessApproach for Pre-war period...\n")
dca_pre <- ConnectednessApproach(
  resid_pre,
  nlag = nlag_use, nfore = nfore_use,
  model = "VAR", corrected = TRUE,
  connectedness = "Time", window.size = NULL,
  Connectedness_config = list(TimeConnectedness = list(generalized = TRUE))
)

cat("Running ConnectednessApproach for Post-war period...\n")
dca_post <- ConnectednessApproach(
  resid_post,
  nlag = nlag_use, nfore = nfore_use,
  model = "VAR", corrected = TRUE,
  connectedness = "Time", window.size = NULL,
  Connectedness_config = list(TimeConnectedness = list(generalized = TRUE))
)

#-----------------------------------------------------------
# 3️⃣ Extract Total Connectedness Index (TCI)
#-----------------------------------------------------------
pre_TCI  <- round(dca_pre$TCI, 2)
post_TCI <- round(dca_post$TCI, 2)

cat("\n================= Total Connectedness Index (TCI) =================")
cat("\nPre-war (until Aug 2022):", pre_TCI, "%")
cat("\nPost-war (since Sep 2022):", post_TCI, "%")
cat("\nChange (Post - Pre):", round(post_TCI - pre_TCI, 2), "%")
cat("\n=================================================================\n")

#-----------------------------------------------------------
# 4️⃣ Directional spillovers (optional summary)
#-----------------------------------------------------------
pre_dir  <- data.frame(Asset = rownames(dca_pre$TO),
                       TO = dca_pre$TO, FROM = dca_pre$FROM, NET = dca_pre$NET)

post_dir <- data.frame(Asset = rownames(dca_post$TO),
                       TO = dca_post$TO, FROM = dca_post$FROM, NET = dca_post$NET)

#-----------------------------------------------------------
# 5️⃣ Visualization: Total Connectedness Comparison
#-----------------------------------------------------------
TCI_df <- data.frame(
  Period = factor(c("Pre-War", "Post-War"), levels = c("Pre-War", "Post-War")),
  TCI = c(pre_TCI, post_TCI)
)

ggplot(TCI_df, aes(x = Period, y = TCI, fill = Period)) +
  geom_col(width = 0.55, color = "black") +
  geom_text(aes(label = paste0(round(TCI, 1), "%")),
            vjust = -0.3, size = 5, fontface = "bold") +
  scale_fill_manual(values = c("#2874A6", "#A93226")) +
  labs(
    title = "Total Connectedness Index (Pre- vs Post-War)",
    subtitle = "Based on DCC volatility spillovers",
    y = "Total Connectedness Index (%)", x = ""
  ) +
  ylim(0, 100) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold"))

# Save figure
ggsave("DY_VARX(1,1)_TCI_PrePost_DCC.png", width = 9, height = 5.5, dpi = 400)






######################################################################
# ⏱️ Dynamic (Time-Varying) Diebold–Yilmaz Connectedness (VARX Residuals)
# 200-day rolling window — oil-adjusted volatilities
# Author: Péter Lemnyi
######################################################################

library(ConnectednessApproach)
library(ggplot2)
library(dplyr)
library(scales)
library(zoo)
library(xts)

#-----------------------------------------------------------
# 1️⃣ Input: VARX residuals
#-----------------------------------------------------------
cat("\nStarting dynamic connectedness estimation (rolling window = 200)...\n")

# Make sure residuals_xts (from VARX(2,2)) exists
stopifnot(exists("residuals_xts"))

#-----------------------------------------------------------
# 2️⃣ Parameters
#-----------------------------------------------------------
nlag_use <- 1           # same as VARX lag
nfore_use <- 10         # forecast horizon
window_size <- 200      # rolling window length

#-----------------------------------------------------------
# 3️⃣ Dynamic (rolling) connectedness estimation
#-----------------------------------------------------------
dynamic_dy_varx <- ConnectednessApproach(
  residuals_xts,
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

#-----------------------------------------------------------
# 4️⃣ Extract time-varying Total Connectedness Index (TCI)
#-----------------------------------------------------------
# Because of rolling window, TCI length < residual series
real_dates <- index(residuals_xts)[
  (length(index(residuals_xts)) - nrow(dynamic_dy_varx$TCI) + 1) :
    length(index(residuals_xts))
]

TCI_df <- data.frame(
  Date = as.Date(real_dates),
  TCI = as.numeric(dynamic_dy_varx$TCI)
) %>%
  filter(!is.na(TCI))

# Optional: save results
write.csv(TCI_df, "DY_VARX_Rolling_TCI.csv", row.names = FALSE)

#-----------------------------------------------------------
# 5️⃣ High-quality dynamic plot
#-----------------------------------------------------------
ggplot(TCI_df, aes(x = Date, y = TCI)) +
  # main line
  geom_line(color = "#1F618D", linewidth = 1.15) +
  geom_smooth(se = FALSE, color = "gray60", linewidth = 0.6, linetype = "dotted") +
  
  # vertical event lines
  geom_vline(xintercept = as.Date("2022-02-24"),
             linetype = "dashed", color = "#E74C3C", linewidth = 1.3) +
  geom_vline(xintercept = as.Date("2022-12-05"),
             linetype = "dashed", color = "#8E44AD", linewidth = 1.3) +
  
  # 🟥 Invasion of Ukraine — on the LEFT side
  annotate("text",
           x = as.Date("2022-02-24") - 90,                 # shift left
           y = max(TCI_df$TCI, na.rm = TRUE) * 0.94,
           label = "Invasion of Ukraine",
           color = "#E74C3C", size = 3.5, fontface = "bold",
           hjust = 1) +
  
  # 🟣 EU Oil Embargo — on the RIGHT side
  annotate("text",
           x = as.Date("2022-12-05") + 90,                 # shift right
           y = max(TCI_df$TCI, na.rm = TRUE) * 0.86,
           label = "EU Oil Embargo",
           color = "#8E44AD", size = 3.5, fontface = "bold",
           hjust = 0) +
  
  # axis and layout
  scale_x_date(
    breaks = pretty_breaks(n = 10),
    date_labels = "%Y"
  ) +
  scale_y_continuous(labels = scales::number_format(accuracy = 1)) +
  
  labs(
    title = "Dynamic Total Connectedness Index (200-Day Rolling Window)",
    subtitle = "CEE oil companies based on DCC volatilities",
    x = "Year",
    y = "Total Connectedness Index (%)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 13),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

ggsave("DY_VARX(1,1)_TCI_Dynamic_DCC.png", width = 9, height = 5.5, dpi = 400)
cat("\n✅ Dynamic DY plot saved: DY_VARX_TCI_Dynamic.png\n")
