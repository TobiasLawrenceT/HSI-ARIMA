# scripts/01_make_screening_table.R
# Entry point to run the screening pipeline and save a CSV.

source("R/screening.R")

# Path to your ticker list (first column should be tickers like "0005.HK")
input_csv <- "data/initial_list.csv"

results <- run_screening(input_csv)
print(head(results))

# Save output table
dir.create("output", showWarnings = FALSE)
write.csv(results, "output/screening_results.csv", row.names = FALSE)
cat("\nSaved: output/screening_results.csv\n")
