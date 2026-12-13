# 7COM1079 Team Research and Development Project
# Dataset: FIFA 20 (FIFA_20.csv)
# RQ: Is there a correlation between a player's overall rating and wage (EUR)?
# H0: rho = 0 (no correlation); H1: rho != 0 (two-sided), alpha = 0.05

# ---- 1. Load and check data -------------------------------------------------
# Looks for FIFA_20.csv in the working directory; if not found, asks you to pick it
data_file <- "FIFA_20.csv"
if (!file.exists(data_file)) data_file <- file.choose()
fifa <- read.csv(data_file, stringsAsFactors = FALSE)
fifa <- fifa[, c("overall", "wage_eur")]
cat("Rows:", nrow(fifa), " Missing overall:", sum(is.na(fifa$overall)),
    " Missing wage_eur:", sum(is.na(fifa$wage_eur)), "\n\n")
 
# ---- 2. Descriptive statistics ----------------------------------------------
cat("Summary of overall:\n");  print(summary(fifa$overall))
cat("SD overall:", round(sd(fifa$overall), 2), "\n\n")
cat("Summary of wage_eur:\n"); print(summary(fifa$wage_eur))
cat("SD wage_eur:", round(sd(fifa$wage_eur), 1), "\n\n")
 
# ---- 3. Visualisation 1: scatterplot (main plot for a correlation RQ) -------
png("fig1_scatter.png", width = 1800, height = 1200, res = 220)
par(mar = c(5, 7.5, 4, 2))
plot(fifa$overall, fifa$wage_eur,
     xlim = c(40, 100), ylim = c(0, 620000),
     pch = 16, col = rgb(0.12, 0.35, 0.65, 0.25), cex = 0.7,
     xlab = "Overall rating (0-100)", ylab = "",
     main = "Player wage against overall rating, FIFA 20 (n = 16,042)",
     yaxt = "n")
axis(2, at = seq(0, 600000, 100000),
     labels = format(seq(0, 600000, 100000), big.mark = ",", scientific = FALSE),
     las = 1)
title(ylab = "Wage (EUR)", line = 5.5)
lines(lowess(fifa$overall, fifa$wage_eur, f = 0.3), col = "red", lwd = 2.5)
legend("topleft", legend = c("Player", "LOWESS trend"),
       pch = c(16, NA), lty = c(NA, 1), lwd = c(NA, 2.5),
       col = c(rgb(0.12, 0.35, 0.65, 0.6), "red"), bty = "n")
dev.off()
 
# ---- 4. Visualisation 2: histogram of wage with normal curve overlay --------
png("fig2_hist_wage.png", width = 1800, height = 1200, res = 220)
par(mar = c(5, 6, 4, 2))
bw <- 15000                                   # bin width (EUR)
h <- hist(fifa$wage_eur, breaks = seq(0, 600000, by = bw),
          xlim = c(-50000, 600000), ylim = c(0, 14000), col = "grey80", border = "white",
          xlab = "Wage (EUR)", ylab = "", las = 1,
          main = "Distribution of player wage with normal curve overlay",
          xaxt = "n")
title(ylab = "Number of players", line = 4.5)
axis(1, at = seq(0, 600000, 100000),
     labels = format(seq(0, 600000, 100000), big.mark = ",", scientific = FALSE))
# normal curve with the same mean and SD, scaled to counts per bin
xx <- seq(-50000, 600000, length.out = 500)
lines(xx, dnorm(xx, mean(fifa$wage_eur), sd(fifa$wage_eur)) * nrow(fifa) * bw,
      col = "blue", lwd = 2.5)
abline(v = c(mean(fifa$wage_eur), median(fifa$wage_eur)),
       col = c("red", "darkgreen"), lty = c(2, 3), lwd = 2)
legend("topright",
       legend = c("Normal curve (same mean and SD)",
                  paste0("Mean = ", format(round(mean(fifa$wage_eur)), big.mark = ",")),
                  paste0("Median = ", format(median(fifa$wage_eur), big.mark = ","))),
       col = c("blue", "red", "darkgreen"), lty = c(1, 2, 3), lwd = 2, bty = "n")
dev.off()
 
# ---- 5. Additional plot: log10 wage vs rating (monotonic check) -------------
png("fig3_log_scatter.png", width = 1800, height = 1200, res = 220)
plot(fifa$overall, log10(fifa$wage_eur),
     xlim = c(40, 100), ylim = c(2.5, 6),
     pch = 16, col = rgb(0.12, 0.35, 0.65, 0.25), cex = 0.7,
     xlab = "Overall rating (0-100)", ylab = "Wage (log10 EUR)",
     main = "Log-scaled wage against overall rating")
lines(lowess(fifa$overall, log10(fifa$wage_eur), f = 0.3), col = "red", lwd = 2.5)
legend("topleft", legend = c("Player", "LOWESS trend"),
       pch = c(16, NA), lty = c(NA, 1), lwd = c(NA, 2.5),
       col = c(rgb(0.12, 0.35, 0.65, 0.6), "red"), bty = "n")
dev.off()
 
# ---- 6. Skewness check (supports choice of non-parametric test) -------------
skew <- function(x) mean((x - mean(x))^3) / sd(x)^3
cat("Skewness of wage_eur:", round(skew(fifa$wage_eur), 2),
    "| Skewness of overall:", round(skew(fifa$overall), 2), "\n\n")
 
# ---- 7. Hypothesis test: Spearman's rank correlation -----------------------
# H0: rho = 0 (no correlation)   H1: rho != 0 (two-sided)
res <- cor.test(fifa$overall, fifa$wage_eur, method = "spearman", exact = FALSE)
print(res)
cat("\nPearson r (for comparison only):",
    round(cor(fifa$overall, fifa$wage_eur), 3), "\n")
cat("Spearman rho:", round(unname(res$estimate), 3),
    "| p-value:", ifelse(res$p.value < 2.2e-16, "< 2.2e-16", format(res$p.value, digits = 3)), "\n")
cat("Decision at alpha = 0.05:",
    ifelse(res$p.value < 0.05, "reject H0", "fail to reject H0"), "\n")