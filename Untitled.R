install.packages("tidyverse")
install.packages("janitor")

library(tidyverse)
library(janitor)

raw_df <- readr::read_csv("Iowa_Liquor_Sales_2025half_clean.csv")
glimpse(raw_df)

df <- raw_df[!duplicated(raw_df), ]

df <- na.omit(df)

df <- df[df$bottles_sold > 0 & df$sale_dollars >= 0, ]

df <- clean_names(df)

df$bottles_sold <- as.numeric(df$bottles_sold)
df$date <- as.Date(df$date)
df$zip_code <- as.character(df$zip_code)

str(df)
head(df)
sapply(df, class)

arith_mean <- mean(df$sale_dollars, na.rm = TRUE)
install.packages("psych")
library(psych)
harm_mean <- psych::harmonic.mean(df$sale_dollars[df$sale_dollars > 0])
geom_mean <- psych::geometric.mean(df$sale_dollars[df$sale_dollars > 0])
central_measures <- tibble::tibble(
  Measure = c("Artithmetic Mean", "Harmonic Mean", "Geometric Mean"),
  Value = round(c(arith_mean, harm_mean, geom_mean), 2),
  Business_Interpretation = c(
    "Average sales revenue per transaction",
    "Average price per unit when sales volumes differ",
    "Compounded average growth rate of sales"
  )
)
print(central_measures)
View(central_measures)

sales_range <- max(df$sale_dollars, na.rm = TRUE) - min(df$sale_dollars, na.rm = TRUE)
sales_variance <- var(df$sale_dollars, na.rm = TRUE)
sales_sd <- sd(df$sale_dollars, na.rm = TRUE)
dispersion_measures <- tibble::tibble(
  Measure = c("Range", "Variance", "Standard Deviation"),
  Value = round(c(sales_range, sales_variance, sales_sd), 2),
  Business_Interpretation = c(
    "Diffrence between highest and lowest transaction values - indicates volatility.",
    "Average of squared deviations from mean - high variance signals unpredictability.",
    "Typical deviation from average revenue - shows sales risk or instability.")
)

view(dispersion_measures)

install.packages("moments")
library(moments)
overall_skewness <- skewness(df$sale_dollars, na.rm = TRUE)
overall_skewness

mean_sales <- mean(df$sale_dollars, na.rm = TRUE)
median_sales <- median(df$sale_dollars, na.rm = TRUE)

ggplot(df, aes(x = sale_dollars)) +
  geom_histogram(aes(y = ...density...), bins = 50, fill = "lightblue", color = "white", alpha = 0.7) +
  geom_density(libewidth = 1.2) +
  geom_vline(aes(xintercept = mean_sales),
             linetype = "dashed", linewidth = 1, color = "blue") +
  geom_vline(aes(xintercept = median_sales),
             linetype = "dotted", linewidth = 1, color = "red") +
  labs(
    title = "Distrib"
    subtitle = paste(
      "Skewness =", round(overall_skewness, 2), 
    )
  )