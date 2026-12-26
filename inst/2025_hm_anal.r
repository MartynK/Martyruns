# 2025 Half Marathon Data Analysis
# Fits a natural spline and logistic growth model on HR vs. time and plots both

library(splines)
library(ggplot2)

# Read the data
data_path <- here::here("inst", "extdata", "2025_HM_data.csv")
hm_data <- read.csv(data_path)

# Remove rows with missing HR
hm_data <- hm_data[!is.na(hm_data$heartrate), ]

# Fit natural spline with 3 degrees of freedom
ns_fit <- lm(heartrate ~ ns(time, df = 3), data = hm_data)

# Generate predictions for smooth curve
time_seq <- seq(min(hm_data$time), max(hm_data$time), length.out = 500)
predictions <- predict(ns_fit, newdata = data.frame(time = time_seq))

# Create data frame for plotting
plot_data_ns <- data.frame(
  time = time_seq,
  heartrate = predictions
)

# ===== Logistic Growth Model =====
# Logistic function: HR = L / (1 + exp(-k * (time - t0)))
# L = upper asymptote (max HR)
# k = growth rate
# t0 = inflection point (midpoint)

# Set initial parameter values
start_vals <- list(
  L = max(hm_data$heartrate) * 1.05,  # slightly above max
  k = 0.001,                           # growth rate
  t0 = median(hm_data$time)            # midpoint of time range
)

# Fit logistic model
logistic_fit <- nls(
  heartrate ~ L / (1 + exp(-k * (time - t0))),
  data = hm_data,
  start = start_vals,
  control = nls.control(maxiter = 100)
)

# Generate predictions for logistic curve
predictions_logistic <- predict(logistic_fit, newdata = data.frame(time = time_seq))

plot_data_logistic <- data.frame(
  time = time_seq,
  heartrate = predictions_logistic
)

# Plot with both fits
ggplot() +
  geom_point(data = hm_data, aes(x = time, y = heartrate),
             alpha = 0.3, size = 0.5, color = "gray40") +
  geom_line(data = plot_data_ns, aes(x = time, y = heartrate, color = "Natural Spline"),
            size = 1) +
  geom_line(data = plot_data_logistic, aes(x = time, y = heartrate, color = "Logistic Growth"),
            size = 1, linetype = "dashed") +
  scale_color_manual(
    name = "Model",
    values = c("Natural Spline" = "red", "Logistic Growth" = "blue")
  ) +
  labs(
    title = "2025 Half Marathon: Heart Rate vs. Time",
    subtitle = "Comparison of Natural Spline and Logistic Growth Models",
    x = "Time (seconds)",
    y = "Heart Rate (bpm)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

# Print summaries
cat("\n=== Natural Spline Model Summary ===\n")
print(summary(ns_fit))

cat("\n=== Logistic Growth Model Summary ===\n")
print(summary(logistic_fit))

# Extract logistic parameters
coefs <- coef(logistic_fit)
cat("\nLogistic Parameters:\n")
cat("  L (asymptotic max HR):", round(coefs["L"], 2), "bpm\n")
cat("  k (growth rate):", format(coefs["k"], scientific = FALSE), "\n")
cat("  t0 (inflection point):", round(coefs["t0"], 0), "seconds\n")

cat("\n=== Data Overview ===\n")
cat("Total observations:", nrow(hm_data), "\n")
cat("Time range:", min(hm_data$time), "to", max(hm_data$time), "seconds\n")
cat("HR range:", min(hm_data$heartrate, na.rm = TRUE), "to",
    max(hm_data$heartrate, na.rm = TRUE), "bpm\n")

# ===== Export Results =====

# Get predictions for the actual data points
hm_data$hr_ns_fit <- predict(ns_fit, newdata = hm_data)
hm_data$hr_logistic_fit <- predict(logistic_fit, newdata = hm_data)

# Create sorted version of ns fit
hm_data$hr_ns_fit_sorted <- sort(hm_data$hr_ns_fit)

# Select and rename columns for export
export_data <- data.frame(
  time = hm_data$time,
  hr = hm_data$heartrate,
  speed = hm_data$velocity_smooth,
  hr_ns_fit = hm_data$hr_ns_fit,
  hr_logistic_fit = hm_data$hr_logistic_fit,
  hr_ns_fit_sorted = hm_data$hr_ns_fit_sorted
)

# Export to CSV
output_path <- here::here("inst", "extdata", "2025_HM_out.csv")
write.csv(export_data, output_path, row.names = FALSE)

cat("\n=== Export Complete ===\n")
cat("Results exported to:", output_path, "\n")
cat("Columns: time, hr, speed, hr_ns_fit, hr_logistic_fit, hr_ns_fit_sorted\n")
