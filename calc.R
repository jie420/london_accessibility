library(dplyr)
library(readr)

# Load the analysis dataset from Stage 3
analysis_df <- read_csv("output/analysis_results.csv") %>%
  mutate(imd_decile = factor(imd_decile, levels = 1:10))

# ---- Mean and median A45/A60 by IMD decile ----
decile_summary <- analysis_df %>%
  group_by(imd_decile) %>%
  summarise(
    mean_A45   = mean(A45, na.rm = TRUE),
    median_A45 = median(A45, na.rm = TRUE),
    mean_A60   = mean(A60, na.rm = TRUE),
    median_A60 = median(A60, na.rm = TRUE),
    n          = n()
  )

print(decile_summary, n = 10)

# ---- Rounded, comma-formatted version for the dissertation tables ----
decile_summary_formatted <- decile_summary %>%
  mutate(
    mean_A45   = format(round(mean_A45), big.mark = ","),
    median_A45 = format(round(median_A45), big.mark = ","),
    mean_A60   = format(round(mean_A60), big.mark = ","),
    median_A60 = format(round(median_A60), big.mark = ",")
  )

print(decile_summary_formatted, n = 10)

# ---- Median gap between Decile 1 and Decile 10 (A45 and A60) ----
gap_A45 <- decile_summary$median_A45[decile_summary$imd_decile == 1] -
  decile_summary$median_A45[decile_summary$imd_decile == 10]
gap_A60 <- decile_summary$median_A60[decile_summary$imd_decile == 1] -
  decile_summary$median_A60[decile_summary$imd_decile == 10]

cat("\nMedian gap (Decile 1 - Decile 10):\n")
cat("A45:", format(round(gap_A45), big.mark = ","), "\n")
cat("A60:", format(round(gap_A60), big.mark = ","), "\n")

# ---- Save to CSV for reference ----
write_csv(decile_summary, "output/decile_summary_stats.csv")