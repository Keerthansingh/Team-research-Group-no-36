library(tidyverse)

FIFA_20 <- read_csv("FIFA_20.csv")
df <- FIFA_20
summary(df)

df2 <- subset(df, (preferred_foot == "Left" | preferred_foot == "Right") &
                  position %in% c("Defender", "Midfielder", "Forward"))
df2$position <- factor(df2$position, levels = c("Defender", "Midfielder", "Forward"))

pt <- table(df2$preferred_foot, df2$position)
pt

chisq.test(pt)

percentages <- prop.table(pt, margin = 2) * 100
round(percentages, 1)

perc_df <- as.data.frame(percentages)
names(perc_df) <- c("foot", "position", "percent")

ggplot(perc_df, aes(x = position, y = percent, fill = foot)) +
  geom_col() +
  geom_text(aes(label = paste0(round(percent, 1), "%")),
            position = position_stack(vjust = 0.5), colour = "white") +
  scale_fill_manual(values = c("Left" = "darkorange", "Right" = "steelblue")) +
  labs(title = "Stacked Bar of Preferred Foot by Position",
       x = "Position", y = "Percentage", fill = "Preferred foot") +
  theme_minimal()

tpercentages <- prop.table(t(pt), margin = 2) * 100
tperc_df <- as.data.frame(tpercentages)
names(tperc_df) <- c("position", "foot", "percent")

ggplot(tperc_df, aes(x = foot, y = percent, fill = position)) +
  geom_col() +
  geom_text(aes(label = paste0(round(percent, 1), "%")),
            position = position_stack(vjust = 0.5)) +
  labs(title = "Stacked Bar of Position by Preferred Foot",
       x = "Preferred foot", y = "Percentage", fill = "Position") +
  theme_minimal()

left_only <- subset(perc_df, foot == "Left")

ggplot(left_only, aes(x = position, y = percent, fill = position)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = paste0(round(percent, 1), "%")), vjust = -0.5) +
  ylim(0, 40) +
  labs(title = "Percentage of Left-Footed Players by Position",
       x = "Position", y = "% left-footed") +
  theme_minimal()