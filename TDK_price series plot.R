# --- Load data ---
setwd("C:/Users/Dell/Desktop/EKÖP/Adatok")
database <- read_excel("Data.xlsx", sheet = "Finale")
date <- as.POSIXct(database$Date, format = "%d.%m.%Y")
data <- xts(database[, -1], order.by = date)

# --- Handle missing values ---
data <- na.approx(data)

# ✅ Rename PKN column to Orlen (for consistency)
colnames(data)[colnames(data) == "PKN"] <- "Orlen"

# --- Compute log returns ---
returns <- diff(log(data))
returns <- returns[-1, ]
returns <- na.approx(returns)
colnames(returns) <- c("Brent", "WTI", "Ural", "Ina", "MOL",
                       "Neste", "OMVPetrom", "OMV", "PetrolDD", "Orlen")

# --- Descriptive statistics ---
returns_df <- as.data.frame(returns)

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

summary_table[, sapply(summary_table, is.numeric)] <-
  round(summary_table[, sapply(summary_table, is.numeric)], 3)

# --- Correlation matrix ---
cor_table <- cor(returns, use = "pairwise.complete.obs", method = "pearson")
corr_table <- round(cor_table, 3)
print(corr_table)

# --- Plot Price Series (Orlen instead of PKN) ---
price_table <- data.frame(Date = index(data), coredata(data))
price_long <- melt(price_table, id.vars = "Date",
                   variable.name = "Series", value.name = "Price")

p1 <- ggplot(price_long, aes(x = Date, y = Price)) +
  geom_line(color = "steelblue") +
  facet_wrap(~Series, scales = "free_y", ncol = 2) +
  theme_minimal(base_size = 12) +
  scale_x_datetime(
    date_breaks = "2 years",
    date_labels = "%Y",
    expand = c(0.01, 0.01)
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5)
  ) +
  labs(
    title = "Daily Price Series for Oil Benchmarks and CEE Oil Companies",
    x = "Date",
    y = "Price"
  )

print(p1)
ggsave("Plot_Price_Series.png", p1, width = 12, height = 12, dpi = 300)
