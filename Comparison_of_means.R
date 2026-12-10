library(tidyverse)

FIFA_20 <- read_csv("FIFA_20.csv")
df <- FIFA_20

summary(df)
names(df)

df$isForward <- ifelse(df$position == "Forward", "Forward", "Not Forward")
table(df$isForward)

df2 <- subset(df, overall >= 40 & overall <= 99)

ggplot(df2, aes(x = overall)) +
  geom_histogram(binwidth = 2, fill = "steelblue", colour = "white") +
  labs(title = "Histogram of Overall Rating", x = "Overall rating", y = "Number of players") +
  theme_minimal()

ggplot(df2, aes(x = overall, fill = isForward)) +
  geom_histogram(binwidth = 2, colour = "white", show.legend = FALSE) +
  facet_wrap(~ isForward, scales = "free_y") +
  labs(title = "Overall Rating: Forwards vs Not Forwards", x = "Overall rating", y = "Number of players") +
  theme_minimal()

t.test(df2$overall ~ df2$isForward)

wilcox.test(df2$overall ~ df2$isForward)

aggregate(overall ~ isForward, df2, median)
aggregate(overall ~ isForward, df2, mean)

ggplot(df2, aes(x = isForward, y = overall, fill = isForward)) +
  geom_boxplot(show.legend = FALSE) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, show.legend = FALSE) +
  labs(title = "Overall Rating of Forwards vs Non-Forwards", x = "Position group", y = "Overall rating") +
  theme_minimal()