
######################## JPM MODEL ########################

# Install packages

if (!requireNamespace("pacman", quietly = TRUE)) {
  install.packages("pacman")
}

pacman::p_load(zoo, dplyr, readxl, readr,
               stringr, data.table, stargazer)


# Clear all objects including hidden objects

rm(list = ls(all.names = TRUE))

# Clear all plots

graphics.off()

# Clear console

cat("\014")


# Import data

lerner.df <- read.csv("JPM US Equity.csv", skip = 1)


# Rename columns

colnames(lerner.df) <- c(
  "t", "IE", "PE", "TNIE", "Asset",
  "Revenue", "Equity", "ROA", "Loan", "Deposit"
)


# Convert the format of date

lerner.df$date = as.Date(strptime(lerner.df$t, "%m/%d/%Y"))


# Sort data chronologically

lerner.df <- lerner.df %>%
  arrange(date)


# Create variables

lerner.df <- lerner.df %>%
  
  mutate(OE = TNIE - PE,
         Cost = IE + PE + OE,
         W1 = IE/Deposit,
         W2 = PE/Asset,
         W3 = OE/Asset,
         e_a = Equity/Asset,
         loan_a = Loan/Asset,
         deposit_a = Deposit/Asset,
         roa = ROA/100,
         w1 = log(W1),
         w2 = log(W2),
         w3 = log(W3),
         c = log(Cost),
         a = log(Asset),
         w1_sq = w1^2,
         w2_sq = w2^2,
         w3_sq = w3^2,
         a_sq = a^2,
         w1_a = w1*a,
         w2_a = w2*a,
         w3_a = w3*a,
         w12 = w1*w2,
         w13 = w1*w3,
         w23 = w2*w3,
         roa_mean = rollapply(roa, width = 8, FUN = mean,
                              fill = NA, align = "right"),
         roa_sd = rollapply(roa, width = 8, FUN = sd,
                            fill = NA, align = "right"),
         z = (e_a + roa_mean)/roa_sd)


# Select the date range

start_date <- as.Date("2014-03-31")
end_date <- as.Date("2024-09-30")

lerner.df1 <- lerner.df[lerner.df$date >= start_date &
                          lerner.df$date <= end_date, ]


# Translog cost function

translog_model = lm(c ~ w1 + w2 + w3 + a +
                      w1_sq + w2_sq + w3_sq + a_sq +
                      w1_a + w2_a + w3_a + w12 + w13 + w23,
                    data = lerner.df1)

summary(translog_model)


# Create a regression table

stargazer(
  translog_model,
  type = "html",
  out = "JPM_translog.html",
  title = "Translog Cost Function: JPMorgan Chase",
  dep.var.labels = "Log Total Cost",
  single.row = TRUE,
  no.space = TRUE,
  keep.stat = c("n", "rsq", "adj.rsq"),
  digits = 3
)


# Extract estimated coefficients

b <- coef(translog_model)


# Compute cost elasticity and Lerner index

lerner.df1 <- lerner.df1 %>%
  mutate(
    elas = b["a"] +
      2*b["a_sq"]*a +
      b["w1_a"]*w1 +
      b["w2_a"]*w2 +
      b["w3_a"]*w3,
    
    Lerner = 1 - elas*(Cost/Revenue),
    
    Lerner_sq = Lerner^2
  )

# Create a time series dataset

lerner.ts <- ts(
  lerner.df1[, c("elas", "z", "Lerner")],
  start = 2014,
  frequency = 4
)


# Plot the results

plot(
  lerner.ts,
  plot.type = "multiple",
  main = "JPMorgan Chase (2014Q1-2024Q3)",
  xlab = "Year",
  yax.labels = c("elas", "z", "Lerner")
)


#################### MACROECONOMIC VARIABLES ####################


# Import Unemployment Rate from FRED

unemp.df <- read.csv(
  "https://fred.stlouisfed.org/graph/fredgraph.csv?id=UNRATE&cosd=2014-01-01&coed=2024-09-30",
  na.strings = c(".", "", "NA")
)

colnames(unemp.df) <- c("date", "unemployment")


# Calculate quarterly average unemployment rate

unemp.df <- unemp.df %>%
  mutate(date = as.Date(date),
         quarter = as.yearqtr(date)) %>%
  group_by(quarter) %>%
  summarise(unemployment = mean(unemployment),
            .groups = "drop")


# Import Consumer Price Index from FRED

cpi.df <- read.csv(
  "https://fred.stlouisfed.org/graph/fredgraph.csv?id=CPIAUCSL&cosd=2013-01-01&coed=2024-09-30",
  na.strings = c(".", "", "NA")
)

colnames(cpi.df) <- c("date", "CPI")


# Calculate quarterly average CPI

cpi.df <- cpi.df %>%
  mutate(date = as.Date(date),
         quarter = as.yearqtr(date)) %>%
  group_by(quarter) %>%
  summarise(CPI = mean(CPI),
            .groups = "drop") %>%
  arrange(quarter)


# Calculate year-over-year inflation

cpi.df <- cpi.df %>%
  mutate(inflation = (CPI/dplyr::lag(CPI, 4) - 1)*100)


# Merge macroeconomic variables with JPMorgan data

lerner.df1 <- lerner.df1 %>%
  mutate(quarter = as.yearqtr(date)) %>%
  left_join(unemp.df, by = "quarter") %>%
  left_join(cpi.df[, c("quarter", "inflation")],
            by = "quarter")


# Check macroeconomic data

summary(lerner.df1[, c("unemployment", "inflation")])

stopifnot(all(is.finite(lerner.df1$unemployment)),
          all(is.finite(lerner.df1$inflation)))


# Check that all regression variables are available

stopifnot(all(complete.cases(
  lerner.df1[, c("z", "Lerner", "loan_a",
                 "deposit_a", "unemployment",
                 "inflation", "Lerner_sq")]
)))


#################### REGRESSION: Z & LERNER ####################


# Model 1: Linear

Model1 = lm(z ~ Lerner, data = lerner.df1)

summary(Model1)


# Model 2: With Controls

Model2 = lm(z ~ Lerner + loan_a + deposit_a +
              unemployment + inflation,
            data = lerner.df1)

summary(Model2)


# Model 3: Quadratic

Model3 = lm(z ~ Lerner + loan_a + deposit_a +
              unemployment + inflation + Lerner_sq,
            data = lerner.df1)

summary(Model3)


# Create a regression table

stargazer(
  Model1, Model2, Model3,
  type = "html",
  out = "JPM_stability_regressions.html",
  title = "Market Power and Bank Stability: JPMorgan Chase",
  column.labels = c("Linear", "With Controls", "Quadratic"),
  dep.var.labels = "Z-score",
  covariate.labels = c(
    "Lerner Index",
    "Loan-to-Asset Ratio",
    "Deposit-to-Asset Ratio",
    "Unemployment Rate",
    "Inflation Rate",
    "Lerner Index Squared"
  ),
  single.row = TRUE,
  no.space = TRUE,
  digits = 3
)


# Export cleaned data

write.csv(lerner.df1, "JPM_lerner.full.data.csv",
          row.names = FALSE)


########################## END ##########################
