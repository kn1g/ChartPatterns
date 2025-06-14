# Load the package
library(ChartPatterns)
library(xts)

# Generate sample test data with proper structure
generate_test_data <- function(n_points = 1000, n_pips = 50) {
  # Generate random price series
  prices <- cumsum(rnorm(n_points, mean = 0, sd = 0.01)) + 100
  dates <- as.numeric(seq(from = as.POSIXct("2020-01-01"), 
                          by = "hour", 
                          length.out = n_points))
  
  # Generate PIPs (should be increasing indices)
  pip_indices <- sort(sample(1:n_points, n_pips, replace = FALSE))
  
  # Create the required data structure
  TSData <- list(
    DATE = dates,
    PRICE = prices
  )
  
  dataList <- list(
    TSData = TSData,
    PIPData = pip_indices
  )
  
  return(dataList)
}

# Test with different sizes
cat("=== Benchmark Comparison: Incremental Pattern Detection ===\n\n")

test_sizes <- list(
  list(name = "Small", n_points = 500, n_pips = 20),
  list(name = "Medium", n_points = 1000, n_pips = 50),
  list(name = "Large", n_points = 2000, n_pips = 100)
)

for (test in test_sizes) {
  cat(sprintf("Testing %s dataset: %d points, %d PIPs\n", 
              test$name, test$n_points, test$n_pips))
  
  # Generate test data
  test_data <- generate_test_data(test$n_points, test$n_pips)
  
  # Run benchmark
  result <- benchmarkComparison(test_data)
  
  cat(sprintf("  - Incremental Time: %d microseconds\n", result$incrementalTime_us))
  cat(sprintf("  - Patterns Found: %d\n", result$incrementalPatterns))
  cat(sprintf("  - Complexity: %s\n", result$complexity))
  cat("\n")
}

# Test the incremental function directly with a medium dataset
cat("=== Testing incrementalPatternRex directly ===\n")
test_data <- generate_test_data(1000, 50)

cat("Running incremental pattern detection...\n")
start_time <- Sys.time()
patterns <- incrementalPatternRex(test_data)
end_time <- Sys.time()

cat(sprintf("Time taken: %.4f seconds\n", as.numeric(end_time - start_time)))
cat(sprintf("Number of patterns found: %d\n", length(patterns)))

if (length(patterns) > 0) {
  cat("\nFirst few patterns:\n")
  for (i in 1:min(3, length(patterns))) {
    p <- patterns[[i]]
    cat(sprintf("Pattern %d: %s, Valid: %s, PIP Level: %d\n", 
                i, p$PatternName[1], p$validPattern[1], p$PIPlvl[1]))
  }
}

cat("\n=== Benchmark Complete ===\n") 