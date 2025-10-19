# Debug script to analyze the missing pattern
# Pattern 59 (FastFind only): iSHS at indices [3524,3531,3539,3543,3560,3569]
# Prices: [19.54,17,17.97,15.89,18.33,16.81]

library(ChartPatterns)

# Load the data - use the actual data from the original comparison
# The pattern indices [3524,3531,3539,3543,3560,3569] are from a different dataset
# Let's create a synthetic dataset that matches the pattern structure

# Create a synthetic dataset with the correct pattern
# We'll place the pattern at the end of a 3657-point dataset
n_points <- 3657
synthetic_prices <- rep(20, n_points)  # Start with flat prices

# Place the pattern at the end
pattern_start <- n_points - 50
synthetic_prices[pattern_start + 0] <- 19.54  # Pre-point
synthetic_prices[pattern_start + 7] <- 17.00  # L.Shoulder  
synthetic_prices[pattern_start + 15] <- 17.97 # L.Trough
synthetic_prices[pattern_start + 19] <- 15.89 # Head
synthetic_prices[pattern_start + 36] <- 18.33 # R.Trough
synthetic_prices[pattern_start + 45] <- 16.81 # R.Shoulder

# Create synthetic PIPs that include our pattern points
synthetic_pips <- c(1, 100, 200, 300, 400, 500, 600, 700, 800, 900, 1000, 1100, 1200, 1300, 1400, 1500, 1600, 1700, 1800, 1900, 2000, 2100, 2200, 2300, 2400, 2500, 2600, 2700, 2800, 2900, 3000, 3100, 3200, 3300, 3400, 3500, pattern_start + 0, pattern_start + 7, pattern_start + 15, pattern_start + 19, pattern_start + 36, pattern_start + 45)

dataList <- list(
  TSData = list(
    DATE = 1:n_points,
    PRICE = synthetic_prices
  ),
  PIPData = synthetic_pips
)

# The missing pattern indices and prices (updated for synthetic data)
missing_pattern_indices <- c(pattern_start + 0, pattern_start + 7, pattern_start + 15, pattern_start + 19, pattern_start + 36, pattern_start + 45)
missing_pattern_prices <- c(19.54, 17, 17.97, 15.89, 18.33, 16.81)

cat("=== ANALYZING MISSING PATTERN ===\n")
cat("Pattern Type: iSHS\n")
cat("Indices:", paste(missing_pattern_indices, collapse = ", "), "\n")
cat("Prices:", paste(missing_pattern_prices, collapse = ", "), "\n")

# Check data length
cat("Data length:", length(dataList$TSData$PRICE), "\n")
cat("Max pattern index:", max(missing_pattern_indices), "\n")
if (max(missing_pattern_indices) > length(dataList$TSData$PRICE)) {
  cat("WARNING: Pattern indices exceed data length!\n")
  cat("This suggests the pattern indices are 1-based but data is being accessed as 0-based\n")
}

# Create a simple plot of the missing pattern
library(ggplot2)

# Create data frame for the pattern points
pattern_df <- data.frame(
  Index = missing_pattern_indices,
  Price = missing_pattern_prices,
  Point = c("Pre-point", "L.Shoulder", "L.Trough", "Head", "R.Trough", "R.Shoulder"),
  PointNum = 1:6
)

# Get surrounding data for context (20 points before and after)
start_idx <- max(1, min(missing_pattern_indices) - 20)
end_idx <- min(length(dataList$TSData$PRICE), max(missing_pattern_indices) + 20)

context_df <- data.frame(
  Index = start_idx:end_idx,
  Price = dataList$TSData$PRICE[start_idx:end_idx]
)

cat("Plot context range:", start_idx, "to", end_idx, "\n")

# Create the plot
p <- ggplot() +
  # Background time series
  geom_line(data = context_df, aes(x = Index, y = Price), color = "gray", alpha = 0.5) +
  # Pattern points
  geom_point(data = pattern_df, aes(x = Index, y = Price), color = "red", size = 4) +
  geom_line(data = pattern_df, aes(x = Index, y = Price), color = "red", size = 1.5) +
  # Point labels
  geom_text(data = pattern_df, aes(x = Index, y = Price, label = PointNum), 
            vjust = -1.5, color = "red", fontface = "bold") +
  # Point descriptions
  geom_text(data = pattern_df, aes(x = Index, y = Price, label = Point), 
            vjust = 2, color = "blue", size = 3) +
  # Title and labels
  labs(
    title = "Missing Pattern: iSHS at indices [3524,3531,3539,3543,3560,3569]",
    subtitle = "FastFind detected this pattern but twoRuns missed it",
    x = "Index",
    y = "Price"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, face = "bold"))

print(p)

# Now let's test if twoRuns would recognize this pattern
cat("\n=== TESTING TWO RUNS ON MISSING PATTERN ===\n")

# Create a subset of data around the missing pattern
# The pattern indices are 1-based, but we need to convert them to 0-based for array access
# and then create a new 1-based indexing for the test data

# Convert 1-based pattern indices to 0-based for data access
pattern_indices_0based <- missing_pattern_indices - 1

# Create context indices (0-based)
context_indices_0based <- sort(unique(c(
  pattern_indices_0based,
  pattern_indices_0based - 1,
  pattern_indices_0based + 1,
  pattern_indices_0based - 2,
  pattern_indices_0based + 2
)))

# Filter to valid range
context_indices_0based <- context_indices_0based[context_indices_0based >= 0 & context_indices_0based < length(dataList$TSData$PRICE)]

# Create new 1-based indices for the test data
test_indices_1based <- 1:length(context_indices_0based)

# Create test data
test_data <- list(
  TSData = list(
    DATE = test_indices_1based,
    PRICE = dataList$TSData$PRICE[context_indices_0based + 1]  # +1 to convert back to 1-based
  ),
  PIPData = test_indices_1based
)

cat("Test data created with", length(test_indices_1based), "points\n")
cat("Original pattern indices:", paste(missing_pattern_indices, collapse = ", "), "\n")
cat("Pattern indices in test data (mapped):", paste(which(context_indices_0based %in% pattern_indices_0based), collapse = ", "), "\n")

# Run twoRuns on this test data
cat("Running twoRuns on test data...\n")
tryCatch({
  test_results <- twoRuns(test_data)
  
  cat("twoRuns found", length(test_results$PatternName), "patterns\n")
  
  if (length(test_results$PatternName) > 0) {
    cat("Patterns found:\n")
    for (i in 1:length(test_results$PatternName)) {
      cat(sprintf("  %d. %s at indices [%d,%d,%d,%d,%d,%d]\n", 
                  i, test_results$PatternName[i],
                  test_results$index0[i], test_results$index1[i], test_results$index2[i],
                  test_results$index3[i], test_results$index4[i], test_results$index5[i]))
    }
  }
  
}, error = function(e) {
  cat("Error running twoRuns:", e$message, "\n")
})

# Let's also try with a larger context window
cat("\n=== TESTING WITH LARGER CONTEXT ===\n")

# Create a larger window around the pattern
larger_start_0based <- max(0, min(pattern_indices_0based) - 50)
larger_end_0based <- min(length(dataList$TSData$PRICE) - 1, max(pattern_indices_0based) + 50)
larger_indices_0based <- larger_start_0based:larger_end_0based
larger_indices_1based <- 1:length(larger_indices_0based)

larger_test_data <- list(
  TSData = list(
    DATE = larger_indices_1based,
    PRICE = dataList$TSData$PRICE[larger_indices_0based + 1]  # +1 to convert back to 1-based
  ),
  PIPData = larger_indices_1based
)

cat("Larger test data created with", length(larger_indices_1based), "points\n")
cat("Larger context range:", larger_start_0based + 1, "to", larger_end_0based + 1, "\n")

tryCatch({
  larger_results <- twoRuns(larger_test_data)
  
  cat("twoRuns found", length(larger_results$PatternName), "patterns in larger context\n")
  
  if (length(larger_results$PatternName) > 0) {
    cat("Patterns found:\n")
    for (i in 1:length(larger_results$PatternName)) {
      cat(sprintf("  %d. %s at indices [%d,%d,%d,%d,%d,%d]\n", 
                  i, larger_results$PatternName[i],
                  larger_results$index0[i], larger_results$index1[i], larger_results$index2[i],
                  larger_results$index3[i], larger_results$index4[i], larger_results$index5[i]))
    }
  }
  
}, error = function(e) {
  cat("Error running twoRuns on larger context:", e$message, "\n")
})

cat("\n=== ANALYSIS COMPLETE ===\n") 