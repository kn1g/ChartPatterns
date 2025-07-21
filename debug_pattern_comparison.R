# Simple function to extract pattern data and test against algorithms

# Helper function to flatten FastFindII_chaosRegin output
flatten_chaos_output <- function(chaos_result) {
  if (is.null(chaos_result$patternInfo) || nrow(chaos_result$patternInfo) == 0) {
    return(data.frame())  # Empty result
  }
  
  # Flatten the nested structure
  flattened <- data.frame(chaos_result$patternInfo)
  colnames(flattened) <- paste0("patternInfo.", colnames(flattened))
  
  if (!is.null(chaos_result$Features2)) {
    features2 <- data.frame(chaos_result$Features2)
    colnames(features2) <- paste0("Features2.", colnames(features2))
    flattened <- cbind(flattened, features2)
  }
  
  if (!is.null(chaos_result$Features21to40)) {
    features21 <- data.frame(chaos_result$Features21to40)
    colnames(features21) <- paste0("Features21to40.", colnames(features21))
    flattened <- cbind(flattened, features21)
  }
  
  return(flattened)
}

extract_pattern_for_testing <- function(pattern_row, original_pip_array, original_times, original_prices) {
  
  # Get the PIP level where this pattern was discovered
  pip_level <- pattern_row$PIPlvl
  first_index_in_prepro <- pattern_row$patternInfo.firstIndexinPrePro
  
  # Step 1: Cut PIP array at PIPlvl (the state when pattern was found)
  pips_at_discovery <- original_pip_array[1:pip_level]
  
  # Step 2: Reconstruct the zigzag sequence from these PIPs
  # Sort PIPs by time to create zigzag
  times_at_pips <- original_times
  prices_at_pips <- original_prices
  
  # Create time-ordered sequence
  ordered_pips <- sort(pips_at_discovery)
  
  # Step 3: Extract the 6 pattern PIPs starting from firstIndexinPrePro
  pattern_pip <- ordered_pips[first_index_in_prepro:(first_index_in_prepro+5)]
  
  # Add first and last as boundaries for algorithm context
  context_pips <- c(1, pattern_pip, length(original_times))
  
  # Create input list for algorithms
  test_data <- list(
    TSData = list(
      DATE = original_times,
      PRICE = original_prices
    ),
    PIPData = context_pips
  )
  
  cat("PIPlvl:", pip_level, "-> Reconstructed", length(ordered_pips), "PIPs in zigzag\n")
  cat("Pattern starts at zigzag index:", first_index_in_prepro, "\n")
  cat("Using context PIPs:", paste(context_pips, collapse = ", "), "\n")
  
  return(test_data)
}

test_pattern <- function(pattern_row, original_pip_array, original_times, original_prices) {
  
  cat("Original pattern:", pattern_row$patternInfo.PatternName, 
      "(PIPlvl:", pattern_row$PIPlvl, ", ZigZag index:", pattern_row$patternInfo.firstIndexinPrePro, ")\n")
  
  # Extract test data with reconstructed zigzag context
  test_data <- extract_pattern_for_testing(pattern_row, original_pip_array, original_times, original_prices)
  
  # Test twoRuns
  cat("Testing twoRuns...\n")
  result1 <- twoRuns(test_data)
  cat("  Found", nrow(result1), "patterns\n")
  
  # Test FastFindII_chaosRegin  
  cat("Testing FastFindII_chaosRegin...\n")
  result2_raw <- FastFindII_chaosRegin(test_data$PIPData, test_data$TSData$DATE, test_data$TSData$PRICE)
  result2 <- flatten_chaos_output(result2_raw)  # Flatten for consistency
  n_patterns <- nrow(result2)
  cat("  Found", n_patterns, "patterns\n")
  
  return(list(twoRuns = result1, chaosRegin = result2))
} 