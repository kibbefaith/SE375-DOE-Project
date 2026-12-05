# SE375 DOE Project: Statapult screening analysis
# Run from repository root (folder containing code/ and data/).
# Required package: ggplot2
# install.packages("ggplot2") # run once if needed

library(ggplot2)

# Import data exported from SE 375 Project.xlsx
full <- read.csv("data/full_factorial_data.csv", stringsAsFactors = FALSE)
fractional <- read.csv("data/fractional_factorial_data.csv", stringsAsFactors = FALSE)

factor_cols_full <- c("Stop_Angle", "Tension_Pin", "Projectile_Type")
factor_cols_frac <- c("Hook_Position", "Stop_Angle", "Tension_Pin", "Projectile_Type")

for (v in factor_cols_full) {
  full[[v]] <- factor(trimws(full[[v]]), levels = c("-", "+"),
                      labels = c("Low (-)", "High (+)"))
}
for (v in factor_cols_frac) {
  fractional[[v]] <- factor(trimws(fractional[[v]]), levels = c("-", "+"),
                            labels = c("Low (-)", "High (+)"))
}

stopifnot(!anyNA(full$Distance_in), !anyNA(fractional$Distance_in))
stopifnot(all(complete.cases(full[, factor_cols_full])))
stopifnot(all(complete.cases(fractional[, factor_cols_frac])))

cat("\\nFULL-FACTORIAL DISTANCE SUMMARY (inches)\\n")
print(summary(full$Distance_in))
cat("\\nFOUR-FACTOR SHEET DISTANCE SUMMARY (inches)\\n")
print(summary(fractional$Distance_in))

# Full-factorial sheet: 3 factors, all main effects and interactions.
full_lm <- lm(Distance_in ~ Stop_Angle * Tension_Pin * Projectile_Type, data = full)
cat("\\nFULL-FACTORIAL LINEAR MODEL SUMMARY\\n")
print(summary(full_lm))
cat("\\nFULL-FACTORIAL ANOVA\\n")
print(anova(full_lm))

# Sheet labelled "Fractional Factorial Design": main effects + all 2-factor interactions.
# Check design/alias structure before interpreting terms.
fractional_lm <- lm(
  Distance_in ~ (Hook_Position + Stop_Angle + Tension_Pin + Projectile_Type)^2,
  data = fractional
)
cat("\\nFOUR-FACTOR LINEAR MODEL SUMMARY\\n")
print(summary(fractional_lm))
cat("\\nFOUR-FACTOR ANOVA\\n")
print(anova(fractional_lm))

fractional_main_lm <- lm(
  Distance_in ~ Hook_Position + Stop_Angle + Tension_Pin + Projectile_Type,
  data = fractional
)
cat("\\nNESTED MODEL TEST: main effects vs. main effects + 2-factor interactions\\n")
print(anova(fractional_main_lm, fractional_lm))

# Factor-level plots (boxplots + individual observations).
full_long <- rbind(
  data.frame(Factor = "Stop angle", Level = full$Stop_Angle, Distance_in = full$Distance_in),
  data.frame(Factor = "Tension pin", Level = full$Tension_Pin, Distance_in = full$Distance_in),
  data.frame(Factor = "Projectile type", Level = full$Projectile_Type, Distance_in = full$Distance_in)
)
p_full <- ggplot(full_long, aes(Level, Distance_in)) +
  geom_boxplot() + geom_jitter(width = 0.12, alpha = 0.65) +
  facet_wrap(~Factor, scales = "free_x") +
  labs(title = "Full-factorial sheet: launch distance by factor level",
       x = "Factor level", y = "Launch distance (inches)") + theme_minimal()
print(p_full)
ggsave("full_factorial_factor_plots.png", p_full, width = 9, height = 5, dpi = 300)

frac_long <- rbind(
  data.frame(Factor = "Hook position", Level = fractional$Hook_Position, Distance_in = fractional$Distance_in),
  data.frame(Factor = "Stop angle", Level = fractional$Stop_Angle, Distance_in = fractional$Distance_in),
  data.frame(Factor = "Tension pin", Level = fractional$Tension_Pin, Distance_in = fractional$Distance_in),
  data.frame(Factor = "Projectile type", Level = fractional$Projectile_Type, Distance_in = fractional$Distance_in)
)
p_frac <- ggplot(frac_long, aes(Level, Distance_in)) +
  geom_boxplot() + geom_jitter(width = 0.12, alpha = 0.65) +
  facet_wrap(~Factor, scales = "free_x") +
  labs(title = "Four-factor sheet: launch distance by factor level",
       x = "Factor level", y = "Launch distance (inches)") + theme_minimal()
print(p_frac)
ggsave("four_factor_factor_plots.png", p_frac, width = 10, height = 5, dpi = 300)

# Standard linear-model diagnostic plots.
png("full_factorial_lm_diagnostics.png", width = 1200, height = 900, res = 140)
par(mfrow = c(2, 2)); plot(full_lm); dev.off()

png("four_factor_lm_diagnostics.png", width = 1200, height = 900, res = 140)
par(mfrow = c(2, 2)); plot(fractional_lm); dev.off()

# Observed vs predicted values for the four-factor model.
frac_pred <- data.frame(Observed = fractional$Distance_in, Predicted = fitted(fractional_lm))
p_pred <- ggplot(frac_pred, aes(Predicted, Observed)) +
  geom_point() + geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  labs(title = "Four-factor model: observed vs predicted distance",
       x = "Predicted distance (inches)", y = "Observed distance (inches)") +
  theme_minimal()
print(p_pred)
ggsave("four_factor_observed_vs_predicted.png", p_pred, width = 6, height = 5, dpi = 300)

cat("\\nAnalysis complete. PNG files saved in the repository root.\\n")
