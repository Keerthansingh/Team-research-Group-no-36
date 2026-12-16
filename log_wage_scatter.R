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