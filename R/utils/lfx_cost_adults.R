# COMPREHENSIVE DOSE, TABLET, AND COST ANALYSIS
library(ggplot2)
library(scales)
library(patchwork) # For combining plots

set.seed(123)

# Parameters
n_sim <- 10000          # Simulations
dose_range <- c(10, 15) # mg/kg
max_dose <- 1500         # mg cap
tablet_strength <- 500  # mg
cost_per_100 <- c(9.52, 10.25) # USD
treatment_days <- 180   # 6 months
weight_mean <- 70       # kg
weight_sd <- 14         # kg

# Simulate variability
weights <- pmax(rnorm(n_sim, weight_mean, weight_sd), 40) # Min 40kg
dose_rates <- runif(n_sim, dose_range[1], dose_range[2])
cost_rates <- runif(n_sim, cost_per_100[1], cost_per_100[2])

# Calculate all metrics
results <- data.frame(
  Weight_kg = weights,
  Uncapped_mg = weights * dose_rates
)

# Then add subsequent columns
results$Dose_mg <- pmin(results$Uncapped_mg, max_dose)
results$Tablets <- ceiling(results$Dose_mg / tablet_strength)
results$Cost_per_tablet <- cost_rates/100
results$Daily_cost <- results$Tablets * results$Cost_per_tablet
results$Capped <- (results$Uncapped_mg > max_dose)
results$Total_cost <- results$Daily_cost * treatment_days
# Summary statistics
summarize_metrics <- function(x, is_cost = FALSE) {
  fmt <- ifelse(is_cost, "$%.2f", "%.1f")
  stats <- c(
    Mean = mean(x),
    Median = median(x),
    SD = sd(x),
    CI_95 = quantile(x, c(0.025, 0.975))
  )
  return(stats)
}

# Generate all summaries
daily_dose_summary <- summarize_metrics(results$Dose_mg)
tablet_summary <- summarize_metrics(results$Tablets)
daily_cost_summary <- summarize_metrics(results$Daily_cost, TRUE)
total_cost_summary <- summarize_metrics(results$Total_cost, TRUE)

# Print consolidated results
cat("=== COMPREHENSIVE TREATMENT ANALYSIS ===\n",
    sprintf("\n[1] DAILY DOSE (%.0f-%.0f mg/kg, capped at %.0fmg):",
            dose_range[1], dose_range[2], max_dose),
    sprintf("\n%-12s: %.1f mg", "Mean", daily_dose_summary["Mean"]),
    # sprintf("\n%-12s: %.1f mg (%.1f%%)", "Capped", mean(results$Capped)*100),
    sprintf("\n%-12s: %.1f-%.1f mg", "95% CI", daily_dose_summary["CI_95.2.5%"], daily_dose_summary["CI_95.97.5%"]),

    sprintf("\n\n[2] TABLETS (%.0fmg):", tablet_strength),
    sprintf("\n%-12s: %.1f", "Mean/day", tablet_summary["Mean"]),
    sprintf("\n%-12s: %.0f-%.0f", "Range/day", tablet_summary["CI_95.2.5%"], tablet_summary["CI_95.97.5%"]),

    sprintf("\n\n[3] COST ANALYSIS:"),
    sprintf("\n%-12s: $%.2f/day", "Daily", daily_cost_summary["Mean"]),
    sprintf("\n%-12s: $%.2f/6mo", "Total", total_cost_summary["Mean"]),
    sprintf("\n%-12s: $%.2f-%.2f", "95% CI", total_cost_summary["CI_95.2.5%"], total_cost_summary["CI_95.97.5%"])
)

# Visualizations
p1 <- ggplot(results, aes(x = Dose_mg)) +
  geom_histogram(fill = "#1E88E5", bins = 30) +
  geom_vline(xintercept = max_dose, color = "red", linetype = "dashed") +
  labs(title = "Daily Dose (mg)", x = "", y = "Count")

p2 <- ggplot(results, aes(x = factor(Tablets))) +
  geom_bar(fill = "#FFC107") +
  labs(title = "Tablets/Day", x = "", y = "") +
  scale_y_continuous(labels = comma)

p3 <- ggplot(results, aes(x = Daily_cost)) +
  geom_histogram(fill = "#4CAF50", bins = 30) +
  labs(title = "Daily Cost (USD)", x = "", y = "") +
  scale_x_continuous(labels = dollar)

p4 <- ggplot(results, aes(x = Total_cost)) +
  geom_histogram(fill = "#6A0DAD", bins = 30) +
  labs(title = "6-Month Cost (USD)", x = "", y = "") +
  scale_x_continuous(labels = dollar)

# Combine plots
(p1 + p2) / (p3 + p4) +
  plot_annotation(title = "Treatment Outcome Distributions",
                  theme = theme(plot.title = element_text(hjust = 0.5, face = "bold")))
