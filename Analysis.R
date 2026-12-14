# 7COM1079 Team Research and Development Project
# Dataset: FIFA 20 (FIFA_20.csv)
# RQ: Is there a correlation between a player's overall rating and wage (EUR)?
# H0: rho = 0 (no correlation); H1: rho != 0 (two-sided), alpha = 0.05

# ---- 1. Load data -----------------------------------------------------------
data_file <- "FIFA_20.csv"
if (!file.exists(data_file)) data_file <- file.choose()
fifa <- read.csv(data_file, stringsAsFactors = FALSE)
fifa <- fifa[, c("overall", "wage_eur")]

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