# generate_sample.R
# Generate synthetic trade data for testing and examples.
# This script creates realistic monthly trade data with trend, seasonality,
# structural breaks, and anomalies.

set.seed(42)

# --- Parameters ---
n_months <- 120  # 10 years of monthly data
start_year <- 2014
start_month <- 1

# --- Helper: generate single commodity trade series ---
generate_commodity_series <- function(n, base_level, trend_slope, seasonal_amplitude,
                                      noise_sd, break_point = NULL, break_magnitude = 0) {
  trend <- base_level + trend_slope * (1:n)
  seasonal <- seasonal_amplitude * sin(2 * pi * (1:n) / 12)

  # Add structural break if specified
  if (!is.null(break_point) && break_point > 0 && break_point < n) {
    trend[(break_point + 1):n] <- trend[(break_point + 1):n] + break_magnitude
  }

  noise <- rnorm(n, sd = noise_sd)
  pmax(0, trend + seasonal + noise)  # Trade values are non-negative
}

# --- Generate monthly export data ---
cat("Generating monthly export data...\n")

exports <- data.frame(
  date = seq(as.Date(paste0(start_year, "-", start_month, "-01")),
             by = "month", length.out = n_months),
  # HS Chapter 01: Live animals (moderate seasonal, upward trend)
  ch01_value = generate_commodity_series(n_months, 50, 0.3, 15, 5),
  # HS Chapter 27: Mineral fuels (high volume, break in 2018)
  ch27_value = generate_commodity_series(n_months, 500, -0.5, 80, 30,
                                          break_point = 48, break_magnitude = -100),
  # HS Chapter 61: Knitted apparel (strong seasonal)
  ch61_value = generate_commodity_series(n_months, 200, 0.8, 60, 15),
  # HS Chapter 84: Machinery (steady growth, low seasonal)
  ch84_value = generate_commodity_series(n_months, 300, 1.5, 20, 25),
  # HS Chapter 08: Fruits (very strong seasonal)
  ch08_value = generate_commodity_series(n_months, 100, 0.2, 45, 8)
)

# Add total
exports$total_value <- rowSums(exports[, -1])

# --- Generate monthly import data ---
cat("Generating monthly import data...\n")

imports <- data.frame(
  date = seq(as.Date(paste0(start_year, "-", start_month, "-01")),
             by = "month", length.out = n_months),
  ch27_value = generate_commodity_series(n_months, 800, 0.5, 100, 40),
  ch84_value = generate_commodity_series(n_months, 400, 2.0, 30, 20),
  ch85_value = generate_commodity_series(n_months, 350, 1.2, 25, 18),
  ch30_value = generate_commodity_series(n_months, 150, 0.8, 10, 12),
  ch87_value = generate_commodity_series(n_months, 250, 0.3, 35, 22)
)

imports$total_value <- rowSums(imports[, -1])

# --- Generate bilateral trade data ---
cat("Generating bilateral trade corridor data...\n")

# Country A exports -> Country B imports (with 2-month lag)
country_a_exports <- generate_commodity_series(n_months, 200, 0.5, 30, 10)
country_b_imports <- c(
  rnorm(2, 200, 10),
  country_a_exports[1:(n_months - 2)] * runif(n_months - 2, 0.8, 1.2) + rnorm(n_months - 2, sd = 5)
)

bilateral <- data.frame(
  date = seq(as.Date(paste0(start_year, "-", start_month, "-01")),
             by = "month", length.out = n_months),
  country_a_exports = country_a_exports,
  country_b_imports = pmax(0, country_b_imports)
)

# --- Generate HS code concentration data ---
cat("Generating HS code concentration data...\n")

n_declarations <- 10000
hs_chapters <- sprintf("%02d", 1:97)
# Zipf-like distribution for HS chapters
chapter_probs <- 1 / (1:97)^0.8
chapter_probs <- chapter_probs / sum(chapter_probs)

declarations <- data.frame(
  declaration_id = paste0("DCL", sprintf("%06d", 1:n_declarations)),
  hs_chapter = sample(hs_chapters, n_declarations, replace = TRUE, prob = chapter_probs),
  trade_value = round(rlnorm(n_declarations, meanlog = 8, sdlog = 2), 2),
  weight_kg = round(rlnorm(n_declarations, meanlog = 6, sdlog = 1.5), 2),
  country = sample(c("CN", "DE", "US", "TR", "RU", "JP", "KR", "IT", "FR", "GB"),
                   n_declarations, replace = TRUE,
                   prob = c(0.25, 0.12, 0.15, 0.10, 0.08, 0.07, 0.06, 0.06, 0.06, 0.05))
)

# --- Inject anomalies for anomaly detection testing ---
cat("Injecting anomalies...\n")

anomaly_data <- generate_commodity_series(n_months, 100, 0.5, 20, 8)
# Inject known anomalies at specific positions
anomaly_positions <- c(15, 42, 67, 89, 105)
anomaly_data[anomaly_positions] <- anomaly_data[anomaly_positions] * c(3, 0.1, 2.5, 0.2, 2.8)

anomalies_df <- data.frame(
  date = seq(as.Date(paste0(start_year, "-", start_month, "-01")),
             by = "month", length.out = n_months),
  value = anomaly_data,
  is_anomaly = seq_len(n_months) %in% anomaly_positions
)

# --- Save datasets ---
output_dir <- file.path(dirname(getwd()), "inst", "extdata")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

cat("Saving datasets to", output_dir, "...\n")

write.csv(exports, file.path(output_dir, "sample_exports.csv"), row.names = FALSE)
write.csv(imports, file.path(output_dir, "sample_imports.csv"), row.names = FALSE)
write.csv(bilateral, file.path(output_dir, "sample_bilateral.csv"), row.names = FALSE)
write.csv(declarations, file.path(output_dir, "sample_declarations.csv"), row.names = FALSE)
write.csv(anomalies_df, file.path(output_dir, "sample_anomalies.csv"), row.names = FALSE)

cat("Done. Generated the following datasets:\n")
cat("  - sample_exports.csv (", nrow(exports), "rows)\n")
cat("  - sample_imports.csv (", nrow(imports), "rows)\n")
cat("  - sample_bilateral.csv (", nrow(bilateral), "rows)\n")
cat("  - sample_declarations.csv (", nrow(declarations), "rows)\n")
cat("  - sample_anomalies.csv (", nrow(anomalies_df), "rows)\n")
