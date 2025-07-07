# Test script for find_non_perfect_matches function
library(ChartPatterns)

# Create sample pattern data for testing
create_test_patterns <- function(algo_name, n_patterns = 5) {
  data.frame(
    pattern_id = paste0(algo_name, "_", 1:n_patterns),
    algorithm = rep(algo_name, n_patterns),
    pattern_name = rep("SHS", n_patterns),
    valid_pattern = rep(TRUE, n_patterns),
    pip_level = rep(100, n_patterns),
    first_index_prepro = 1:n_patterns,
    date1 = as.Date("2023-01-01") + (1:n_patterns) * 10,
    date2 = as.Date("2023-01-01") + (1:n_patterns) * 10 + 5,
    date3 = as.Date("2023-01-01") + (1:n_patterns) * 10 + 10,
    date4 = as.Date("2023-01-01") + (1:n_patterns) * 10 + 15,
    date5 = as.Date("2023-01-01") + (1:n_patterns) * 10 + 20,
    date6 = as.Date("2023-01-01") + (1:n_patterns) * 10 + 25,
    price1 = runif(n_patterns, 10, 15),
    price2 = runif(n_patterns, 12, 17),
    price3 = runif(n_patterns, 11, 16),
    price4 = runif(n_patterns, 13, 18),
    price5 = runif(n_patterns, 10, 15),
    price6 = runif(n_patterns, 14, 19),
    index1 = (1:n_patterns) * 10,
    index2 = (1:n_patterns) * 10 + 5,
    index3 = (1:n_patterns) * 10 + 10,
    index4 = (1:n_patterns) * 10 + 15,
    index5 = (1:n_patterns) * 10 + 20,
    index6 = (1:n_patterns) * 10 + 25,
    stringsAsFactors = FALSE
  )
}

# Create test data
patterns_algo1 <- create_test_patterns("algo1", 3)
patterns_algo2 <- create_test_patterns("algo2", 3)

# Make one pattern identical (should get 100% match and be excluded)
patterns_algo2[1, c("date1", "date2", "date3", "date4", "date5", "date6")] <- 
  patterns_algo1[1, c("date1", "date2", "date3", "date4", "date5", "date6")]

# Make one pattern partially match (should get ~50% match and be included)
patterns_algo2[2, c("date1", "date2", "date3")] <- 
  patterns_algo1[2, c("date1", "date2", "date3")]

cat("=== TEST DATA ===\n")
cat("Algorithm 1 patterns:\n")
print(patterns_algo1[, c("pattern_id", "date1", "date2", "date3", "date4", "date5", "date6")])

cat("\nAlgorithm 2 patterns:\n")
print(patterns_algo2[, c("pattern_id", "date1", "date2", "date3", "date4", "date5", "date6")])

cat("\n=== RUNNING find_non_perfect_matches ===\n")

# Test the function
result <- find_non_perfect_matches(patterns_algo1, patterns_algo2)

cat("\n=== RESULTS ===\n")
cat("Number of rows returned:", nrow(result), "\n")
cat("Column names:", paste(names(result), collapse = ", "), "\n")

if (nrow(result) > 0) {
  cat("\nFirst few rows:\n")
  print(result[, c("pattern_id", "algorithm", "best_match_percentage", "best_match_pattern_id")])
  
  cat("\nMatch percentage distribution:\n")
  print(table(result$best_match_percentage))
} else {
  cat("No results returned - this might indicate an issue!\n")
} 