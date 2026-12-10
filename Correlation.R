library(tidyverse)

FIFA_20 <- read_csv("FIFA_20.csv")
df <- FIFA_20
summary(df$wage_eur)
summary(df$overall)

df2 <- subset(df, wage_eur < 100000)
nrow(df) - nrow(df2)

ggplot(df2, aes(x = wage_eur)) +
  geom_histogram(binwidth = 2500, fill = "steelblue", colour = "white") +
  labs(title = "Histogram of Weekly Wage", x = "Weekly wage (EUR)", y = "Number of players") +
  theme_minimal()

ggplot(df2, aes(x = overall)) +
  geom_histogram(binwidth = 2, fill = "darkgreen", colour = "white") +
  labs(title = "Histogram of Overall Rating", x = "Overall rating", y = "Number of players") +
  theme_minimal()

cor.test(df2$overall, df2$wage_eur, method = "spearman", exact = FALSE)

cor.test(df2$overall, df2$wage_eur, method = "pearson")

ggplot(df2, aes(x = overall, y = wage_eur)) +
  geom_point(alpha = 0.3, colour = "steelblue") +
  geom_smooth(method = "lm", colour = "red", se = FALSE) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Scatterplot of Overall Rating vs Weekly Wage",
       x = "Overall rating", y = "Weekly wage (EUR)") +
  theme_minimal()

ggplot(df2, aes(x = overall, y = wage_eur)) +
  geom_point(alpha = 0.3, colour = "steelblue") +
  geom_smooth(method = "lm", colour = "red", se = FALSE) +
  scale_y_log10(labels = scales::comma) +
  labs(title = "Overall Rating vs Weekly Wage (log scale)",
       x = "Overall rating", y = "Weekly wage (EUR, log scale)") +
  theme_minimal()