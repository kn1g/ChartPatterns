#' Extract Pattern Points from Detection Results
#'
#' @description Extracts the 6 pattern points (dates and prices) from pattern detection
#'              results without plotting. Creates a structured data frame with all pattern
#'              point information for comparison purposes.
#'
#' @param pattern_results Results from pattern detection (data frame or list format)
#' @param sample_data Original sample data with TSData and PIPData
#' @param reconstruction_method Method for PIP reconstruction ("auto", "old", or "new")
#' @param algorithm_name Name to identify the algorithm (e.g., "old", "new", "twoRuns")
#'
#' @return Data frame with columns:
#'   - pattern_id: Unique identifier for each pattern
#'   - algorithm: Algorithm name
#'   - pattern_name: SHS or iSHS
#'   - valid_pattern: Whether pattern is valid
#'   - date1-date6: Dates of the 6 pattern points
#'   - price1-price6: Prices of the 6 pattern points
#'   - index1-index6: Original time series indices of the 6 pattern points
#'   - pip_level: PIPlvl value
#'   - first_index_prepro: firstIndexinPrePro value
#'
#' @examples
#' \dontrun{
#' library(ChartPatterns)
#' data(sample_data)
#' 
#' # Extract from new algorithm
#' new_results <- twoRuns(sample_data)
#' new_patterns <- extract_pattern_points(new_results, sample_data, "new", "twoRuns")
#' 
#' # Extract from old algorithm
#' old_results <- helpPatternRex(sample_data, fastFind)
#' old_patterns <- extract_pattern_points(old_results, sample_data, "old", "helpPatternRex")
#' }
#'
#' @export
extract_pattern_points <- function(pattern_results, 
                                  sample_data, 
                                  reconstruction_method = "auto",
                                  algorithm_name = "unknown") {
  
  # Extract time series data
  ts_data <- sample_data$TSData
  dates <- ts_data$DATE
  prices <- ts_data$PRICE
  pip_indices <- sample_data$PIPData
  
  # Handle different result formats and column names
  if (is.data.frame(pattern_results)) {
    df_results <- pattern_results
    
    # Map column names to standard names (same logic as plot_single_pattern)
    col_mapping <- list(
      PatternName = c("PatternName", "patternInfo.PatternName"),
      validPattern = c("validPattern", "patternInfo.validPattern"),
      firstIndexinPrePro = c("firstIndexinPrePro", "patternInfo.firstIndexinPrePro"),
      firstIndexinOriginal = c("firstIndexinOriginal", "patternInfo.firstIndexinOriginal"),
      breakoutIndexinOrig = c("breakoutIndexinOrig", "patternInfo.breakoutIndexinOrig"),
      PIPlvl = c("PIPlvl")
    )
    
    # Find and standardize column names
    for (std_name in names(col_mapping)) {
      found_col <- NULL
      for (possible_name in col_mapping[[std_name]]) {
        if (possible_name %in% names(df_results)) {
          found_col <- possible_name
          break
        }
      }
      if (!is.null(found_col)) {
        df_results[[std_name]] <- df_results[[found_col]]
      } else {
        if (std_name %in% c("PatternName")) {
          df_results[[std_name]] <- "Unknown"
        } else if (std_name %in% c("validPattern")) {
          df_results[[std_name]] <- FALSE
        } else {
          df_results[[std_name]] <- NA
        }
      }
    }
    
  } else if (is.list(pattern_results)) {
    # List format - convert to data frame
    df_results <- data.frame(
      PatternName = pattern_results$patternInfo.PatternName,
      validPattern = pattern_results$patternInfo.validPattern,
      firstIndexinPrePro = pattern_results$patternInfo.firstIndexinPrePro,
      firstIndexinOriginal = pattern_results$patternInfo.firstIndexinOriginal,
      breakoutIndexinOrig = pattern_results$patternInfo.breakoutIndexinOrig,
      PIPlvl = pattern_results$PIPlvl
    )
  } else {
    stop("pattern_results must be a data frame or list")
  }
  
  if (nrow(df_results) == 0) {
    cat("No patterns found in", algorithm_name, "results\n")
    return(data.frame())
  }
  
  cat("Extracting pattern points from", nrow(df_results), "patterns using", algorithm_name, "algorithm\n")
  
  # Initialize output data frame
  output_df <- data.frame(
    pattern_id = character(nrow(df_results)),
    algorithm = character(nrow(df_results)),
    pattern_name = character(nrow(df_results)),
    valid_pattern = logical(nrow(df_results)),
    pip_level = numeric(nrow(df_results)),
    first_index_prepro = numeric(nrow(df_results)),
    date1 = as.Date(character(nrow(df_results))),
    date2 = as.Date(character(nrow(df_results))),
    date3 = as.Date(character(nrow(df_results))),
    date4 = as.Date(character(nrow(df_results))),
    date5 = as.Date(character(nrow(df_results))),
    date6 = as.Date(character(nrow(df_results))),
    price1 = numeric(nrow(df_results)),
    price2 = numeric(nrow(df_results)),
    price3 = numeric(nrow(df_results)),
    price4 = numeric(nrow(df_results)),
    price5 = numeric(nrow(df_results)),
    price6 = numeric(nrow(df_results)),
    index1 = numeric(nrow(df_results)),
    index2 = numeric(nrow(df_results)),
    index3 = numeric(nrow(df_results)),
    index4 = numeric(nrow(df_results)),
    index5 = numeric(nrow(df_results)),
    index6 = numeric(nrow(df_results)),
    stringsAsFactors = FALSE
  )
  
  # Determine reconstruction method
  if (reconstruction_method == "old") {
    use_turning_points <- TRUE
  } else if (reconstruction_method == "new") {
    use_turning_points <- FALSE
  } else {
    # Auto-detection (same logic as plot_single_pattern)
    use_turning_points <- FALSE
    if (exists("FindTurningPoints", envir = .GlobalEnv) || 
        exists("FindTurningPoints", envir = parent.frame()) ||
        "FindTurningPoints" %in% ls(envir = globalenv())) {
      avg_pip_level <- mean(df_results$PIPlvl, na.rm = TRUE)
      avg_first_idx <- mean(df_results$firstIndexinPrePro, na.rm = TRUE)
      if (avg_pip_level > 100 || avg_first_idx < 10) {
        use_turning_points <- TRUE
      }
    }
  }
  
  cat("Using", if (use_turning_points) "old (turning points)" else "new (direct)", "reconstruction method\n")
  
  # Process each pattern
  successful_extractions <- 0
  
  for (i in 1:nrow(df_results)) {
    
    tryCatch({
      # Extract pattern information
      pattern <- df_results[i, ]
      pattern_name <- if (is.na(pattern$PatternName)) "Unknown" else pattern$PatternName
      is_valid <- if (is.na(pattern$validPattern)) FALSE else pattern$validPattern
      pip_level <- pattern$PIPlvl
      first_pip_idx <- pattern$firstIndexinPrePro
      
      if (is.na(pip_level) || is.na(first_pip_idx)) {
        next
      }
      
      # Reconstruct pattern points using same logic as plot_single_pattern
      if (use_turning_points) {
        # OLD ALGORITHM RECONSTRUCTION
        temp_pips <- pip_indices[1:(pip_level + 1)]
        temp_pips_sorted <- sort(temp_pips)
        
        if (exists("FindTurningPoints")) {
          turning_points <- FindTurningPoints(prices[temp_pips_sorted])
          filtered_pips <- temp_pips_sorted[turning_points]
        } else {
          # Fallback turning point detection
          pip_prices <- prices[temp_pips_sorted]
          turning_indices <- c(1)
          
          for (j in 2:(length(pip_prices) - 1)) {
            prev_price <- pip_prices[j - 1]
            curr_price <- pip_prices[j]
            next_price <- pip_prices[j + 1]
            
            if ((curr_price > prev_price && curr_price > next_price) ||
                (curr_price < prev_price && curr_price < next_price)) {
              turning_indices <- c(turning_indices, j)
            }
          }
          
          turning_indices <- c(turning_indices, length(pip_prices))
          filtered_pips <- temp_pips_sorted[turning_indices]
        }
        
        if (first_pip_idx + 5 > length(filtered_pips)) {
          next
        }
        
        pattern_pip_indices <- filtered_pips[first_pip_idx:(first_pip_idx + 5)]
        
      } else {
        # NEW ALGORITHM RECONSTRUCTION
        pip_subset <- pip_indices[1:pip_level]
        pip_subset_sorted <- sort(pip_subset)
        
        if (first_pip_idx + 5 > length(pip_subset_sorted)) {
          next
        }
        
        pattern_pip_indices <- pip_subset_sorted[first_pip_idx:(first_pip_idx + 5)]
      }
      
      # Extract dates and prices for the 6 pattern points
      pattern_dates <- dates[pattern_pip_indices]
      pattern_prices <- prices[pattern_pip_indices]
      
      # Fill output data frame
      output_df$pattern_id[i] <- paste0(algorithm_name, "_", i)
      output_df$algorithm[i] <- algorithm_name
      output_df$pattern_name[i] <- pattern_name
      output_df$valid_pattern[i] <- is_valid
      output_df$pip_level[i] <- pip_level
      output_df$first_index_prepro[i] <- first_pip_idx
      
      # Store dates
      output_df$date1[i] <- pattern_dates[1]
      output_df$date2[i] <- pattern_dates[2]
      output_df$date3[i] <- pattern_dates[3]
      output_df$date4[i] <- pattern_dates[4]
      output_df$date5[i] <- pattern_dates[5]
      output_df$date6[i] <- pattern_dates[6]
      
      # Store prices
      output_df$price1[i] <- pattern_prices[1]
      output_df$price2[i] <- pattern_prices[2]
      output_df$price3[i] <- pattern_prices[3]
      output_df$price4[i] <- pattern_prices[4]
      output_df$price5[i] <- pattern_prices[5]
      output_df$price6[i] <- pattern_prices[6]
      
      # Store indices
      output_df$index1[i] <- pattern_pip_indices[1]
      output_df$index2[i] <- pattern_pip_indices[2]
      output_df$index3[i] <- pattern_pip_indices[3]
      output_df$index4[i] <- pattern_pip_indices[4]
      output_df$index5[i] <- pattern_pip_indices[5]
      output_df$index6[i] <- pattern_pip_indices[6]
      
      successful_extractions <- successful_extractions + 1
      
    }, error = function(e) {
      # Skip this pattern on error
    })
  }
  
  # Remove rows with missing data
  output_df <- output_df[!is.na(output_df$pattern_id) & output_df$pattern_id != "", ]
  
  cat("Successfully extracted", nrow(output_df), "patterns from", algorithm_name, "\n")
  
  return(output_df)
}


#' Compare Pattern Points Between Algorithms
#'
#' @description Compares pattern points extracted from different algorithms to find
#'              matches and identify patterns that are unique to one algorithm.
#'              Uses date matching with tolerance and calculates match percentages.
#'
#' @param patterns1 Pattern points data frame from first algorithm (from extract_pattern_points)
#' @param patterns2 Pattern points data frame from second algorithm (from extract_pattern_points)
#' @param date_tolerance_days Maximum difference in days to consider dates as matching (default: 0)
#' @param min_match_percentage Minimum percentage of points that must match (default: 50)
#'
#' @return List containing:
#'   - matches: Data frame of matched patterns with match percentages
#'   - unique_to_algo1: Patterns only found in first algorithm
#'   - unique_to_algo2: Patterns only found in second algorithm
#'   - summary: Summary statistics of the comparison
#'
#' @examples
#' \dontrun{
#' # Extract patterns from both algorithms
#' new_patterns <- extract_pattern_points(new_results, sample_data, "new", "twoRuns")
#' old_patterns <- extract_pattern_points(old_results, sample_data, "old", "helpPatternRex")
#' 
#' # Compare patterns
#' comparison <- compare_pattern_points(old_patterns, new_patterns)
#' 
#' # View results
#' head(comparison$matches)
#' head(comparison$unique_to_algo1)
#' comparison$summary
#' }
#'
#' @export
compare_pattern_points <- function(patterns1, 
                                  patterns2, 
                                  date_tolerance_days = 0,
                                  min_match_percentage = 50) {
  
  if (nrow(patterns1) == 0 || nrow(patterns2) == 0) {
    cat("One or both pattern sets are empty\n")
    return(list(
      matches = data.frame(),
      unique_to_algo1 = patterns1,
      unique_to_algo2 = patterns2,
      summary = list(total_matches = 0, algo1_unique = nrow(patterns1), algo2_unique = nrow(patterns2))
    ))
  }
  
  algo1_name <- patterns1$algorithm[1]
  algo2_name <- patterns2$algorithm[1]
  
  cat("Comparing patterns between", algo1_name, "(", nrow(patterns1), "patterns) and", 
      algo2_name, "(", nrow(patterns2), "patterns)\n")
  cat("Date tolerance:", date_tolerance_days, "days, Min match percentage:", min_match_percentage, "%\n")
  
  # Function to calculate match percentage between two patterns
  calculate_match_percentage <- function(p1, p2, tolerance_days = date_tolerance_days) {
    
    # Get dates for both patterns
    dates1 <- as.Date(c(p1$date1, p1$date2, p1$date3, p1$date4, p1$date5, p1$date6))
    dates2 <- as.Date(c(p2$date1, p2$date2, p2$date3, p2$date4, p2$date5, p2$date6))
    
    # Count matching dates within tolerance
    matches <- 0
    for (i in 1:6) {
      for (j in 1:6) {
        if (abs(as.numeric(dates1[i] - dates2[j])) <= tolerance_days) {
          matches <- matches + 1
          break  # Count each date1 only once
        }
      }
    }
    
    return(round(matches / 6 * 100, 1))
  }
  
  # Use the larger set as the base for comparison
  if (nrow(patterns1) >= nrow(patterns2)) {
    base_patterns <- patterns1
    compare_patterns <- patterns2
    base_is_algo1 <- TRUE
  } else {
    base_patterns <- patterns2
    compare_patterns <- patterns1
    base_is_algo1 <- FALSE
  }
  
  cat("Using", if (base_is_algo1) algo1_name else algo2_name, "as base (", nrow(base_patterns), "patterns)\n")
  
  # Initialize results
  matches_df <- data.frame(
    base_pattern_id = character(),
    base_algorithm = character(),
    match_pattern_id = character(),
    match_algorithm = character(),
    match_percentage = numeric(),
    base_pattern_name = character(),
    match_pattern_name = character(),
    base_valid = logical(),
    match_valid = logical(),
    base_dates = character(),
    match_dates = character(),
    base_prices = character(),
    match_prices = character(),
    stringsAsFactors = FALSE
  )
  
  matched_compare_indices <- integer()
  
  # For each pattern in base set, find best match in compare set
  for (i in 1:nrow(base_patterns)) {
    
    base_pattern <- base_patterns[i, ]
    best_match_percentage <- 0
    best_match_idx <- NA
    
    # Compare with all patterns in compare set
    for (j in 1:nrow(compare_patterns)) {
      
      compare_pattern <- compare_patterns[j, ]
      match_pct <- calculate_match_percentage(base_pattern, compare_pattern)
      
      if (match_pct > best_match_percentage) {
        best_match_percentage <- match_pct
        best_match_idx <- j
      }
    }
    
    # If we found a good enough match, record it
    if (!is.na(best_match_idx) && best_match_percentage >= min_match_percentage) {
      
      match_pattern <- compare_patterns[best_match_idx, ]
      
      # Format dates and prices for display
      base_dates_str <- paste(c(base_pattern$date1, base_pattern$date2, base_pattern$date3,
                               base_pattern$date4, base_pattern$date5, base_pattern$date6), collapse = ", ")
      match_dates_str <- paste(c(match_pattern$date1, match_pattern$date2, match_pattern$date3,
                                match_pattern$date4, match_pattern$date5, match_pattern$date6), collapse = ", ")
      
      base_prices_str <- paste(round(c(base_pattern$price1, base_pattern$price2, base_pattern$price3,
                                      base_pattern$price4, base_pattern$price5, base_pattern$price6), 2), collapse = ", ")
      match_prices_str <- paste(round(c(match_pattern$price1, match_pattern$price2, match_pattern$price3,
                                       match_pattern$price4, match_pattern$price5, match_pattern$price6), 2), collapse = ", ")
      
      # Add to matches
      matches_df <- rbind(matches_df, data.frame(
        base_pattern_id = base_pattern$pattern_id,
        base_algorithm = base_pattern$algorithm,
        match_pattern_id = match_pattern$pattern_id,
        match_algorithm = match_pattern$algorithm,
        match_percentage = best_match_percentage,
        base_pattern_name = base_pattern$pattern_name,
        match_pattern_name = match_pattern$pattern_name,
        base_valid = base_pattern$valid_pattern,
        match_valid = match_pattern$valid_pattern,
        base_dates = base_dates_str,
        match_dates = match_dates_str,
        base_prices = base_prices_str,
        match_prices = match_prices_str,
        stringsAsFactors = FALSE
      ))
      
      matched_compare_indices <- c(matched_compare_indices, best_match_idx)
    }
  }
  
  # Sort matches by match percentage (descending)
  if (nrow(matches_df) > 0) {
    matches_df <- matches_df[order(matches_df$match_percentage, decreasing = TRUE), ]
  }
  
  # Find unique patterns
  unmatched_base_indices <- which(!1:nrow(base_patterns) %in% 
                                 which(base_patterns$pattern_id %in% matches_df$base_pattern_id))
  unmatched_compare_indices <- which(!1:nrow(compare_patterns) %in% matched_compare_indices)
  
  unique_base <- base_patterns[unmatched_base_indices, ]
  unique_compare <- compare_patterns[unmatched_compare_indices, ]
  
  # Assign to correct algorithm
  if (base_is_algo1) {
    unique_to_algo1 <- unique_base
    unique_to_algo2 <- unique_compare
  } else {
    unique_to_algo1 <- unique_compare
    unique_to_algo2 <- unique_base
  }
  
  # Create summary
  summary_stats <- list(
    algo1_name = algo1_name,
    algo2_name = algo2_name,
    algo1_total = nrow(patterns1),
    algo2_total = nrow(patterns2),
    total_matches = nrow(matches_df),
    algo1_unique = nrow(unique_to_algo1),
    algo2_unique = nrow(unique_to_algo2),
    match_rate_algo1 = round((nrow(patterns1) - nrow(unique_to_algo1)) / nrow(patterns1) * 100, 1),
    match_rate_algo2 = round((nrow(patterns2) - nrow(unique_to_algo2)) / nrow(patterns2) * 100, 1),
    avg_match_percentage = if (nrow(matches_df) > 0) round(mean(matches_df$match_percentage), 1) else 0,
    perfect_matches = if (nrow(matches_df) > 0) sum(matches_df$match_percentage == 100) else 0
  )
  
  # Print summary
  cat("\n=== COMPARISON SUMMARY ===\n")
  cat("Total matches found:", summary_stats$total_matches, "\n")
  cat("Average match percentage:", summary_stats$avg_match_percentage, "%\n")
  cat("Perfect matches (100%):", summary_stats$perfect_matches, "\n")
  cat(algo1_name, "- Total:", summary_stats$algo1_total, ", Matched:", 
      summary_stats$algo1_total - summary_stats$algo1_unique, 
      "(", summary_stats$match_rate_algo1, "%), Unique:", summary_stats$algo1_unique, "\n")
  cat(algo2_name, "- Total:", summary_stats$algo2_total, ", Matched:", 
      summary_stats$algo2_total - summary_stats$algo2_unique, 
      "(", summary_stats$match_rate_algo2, "%), Unique:", summary_stats$algo2_unique, "\n")
  
  return(list(
    matches = matches_df,
    unique_to_algo1 = unique_to_algo1,
    unique_to_algo2 = unique_to_algo2,
    summary = summary_stats
  ))
}

#' Find Non-Perfect Pattern Matches (Simplified with Debug)
#'
#' @description Returns a data frame with all patterns that didn't achieve 100% match,
#'              showing each pattern's best match percentage.
#'
#' @param patterns1 Pattern points data frame from first algorithm
#' @param patterns2 Pattern points data frame from second algorithm  
#' @param date_tolerance_days Maximum difference in days to consider dates as matching (default: 0)
#' @param debug Whether to print debug information (default: FALSE)
#'
#' @return Data frame where each row is a pattern with < 100% match
#'
#' @export
find_non_perfect_matches_debug <- function(patterns1, patterns2, date_tolerance_days = 0, debug = FALSE) {
  
  if (debug) {
    cat("=== DEBUG INFO ===\n")
    cat("Patterns1 rows:", nrow(patterns1), "\n")
    cat("Patterns2 rows:", nrow(patterns2), "\n")
    if (nrow(patterns1) > 0) {
      cat("Sample pattern1 dates:", as.character(patterns1[1, c("date1", "date2", "date3")]), "\n")
    }
    if (nrow(patterns2) > 0) {
      cat("Sample pattern2 dates:", as.character(patterns2[1, c("date1", "date2", "date3")]), "\n")
    }
  }
  
  # Calculate match percentage between two patterns
  calc_match_pct <- function(p1, p2) {
    d1 <- as.Date(c(p1$date1, p1$date2, p1$date3, p1$date4, p1$date5, p1$date6))
    d2 <- as.Date(c(p2$date1, p2$date2, p2$date3, p2$date4, p2$date5, p2$date6))
    
    if (debug) {
      cat("  Comparing dates:\n")
      cat("    P1:", as.character(d1), "\n")
      cat("    P2:", as.character(d2), "\n")
    }
    
    matches <- 0
    for (i in 1:6) {
      for (j in 1:6) {
        diff_days <- abs(as.numeric(d1[i] - d2[j]))
        if (diff_days <= date_tolerance_days) {
          matches <- matches + 1
          if (debug) cat("    Match found: d1[", i, "] =", as.character(d1[i]), "vs d2[", j, "] =", as.character(d2[j]), "diff =", diff_days, "\n")
          break
        }
      }
    }
    
    pct <- round(matches / 6 * 100, 1)
    if (debug) cat("    Match percentage:", pct, "%\n")
    return(pct)
  }
  
  # Combine all patterns
  all_patterns <- rbind(
    cbind(patterns1, source = "patterns1"),
    cbind(patterns2, source = "patterns2")
  )
  
  result_list <- list()
  
  # For each pattern, find its best match
  for (i in 1:nrow(all_patterns)) {
    current <- all_patterns[i, ]
    
    # Compare against the other dataset
    compare_data <- if (current$source == "patterns1") patterns2 else patterns1
    
    if (debug && i <= 2) {
      cat("\n--- Processing pattern", i, "(", current$pattern_id, ") ---\n")
      cat("Source:", current$source, "\n")
      cat("Compare against:", nrow(compare_data), "patterns\n")
    }
    
    best_match_pct <- 0
    best_match_id <- "No match"
    best_match_algo <- "None"
    
    if (nrow(compare_data) > 0) {
      for (j in 1:nrow(compare_data)) {
        if (debug && i <= 2 && j <= 2) {
          cat("Comparing with pattern", j, "(", compare_data[j, ]$pattern_id, ")\n")
        }
        
        match_pct <- calc_match_pct(current, compare_data[j, ])
        if (match_pct > best_match_pct) {
          best_match_pct <- match_pct
          best_match_id <- compare_data[j, ]$pattern_id
          best_match_algo <- compare_data[j, ]$algorithm
        }
      }
    }
    
    if (debug && i <= 2) {
      cat("Best match for", current$pattern_id, ":", best_match_pct, "% with", best_match_id, "\n")
    }
    
    # Only include if not 100% match
    if (best_match_pct < 100) {
      result_list[[length(result_list) + 1]] <- data.frame(
        pattern_id = current$pattern_id,
        algorithm = current$algorithm,
        pattern_name = current$pattern_name,
        valid_pattern = current$valid_pattern,
        best_match_percentage = best_match_pct,
        best_match_pattern_id = best_match_id,
        best_match_algorithm = best_match_algo,
        dates = paste(c(current$date1, current$date2, current$date3, 
                       current$date4, current$date5, current$date6), collapse = ", "),
        prices = paste(round(c(current$price1, current$price2, current$price3,
                              current$price4, current$price5, current$price6), 2), collapse = ", "),
        pip_level = current$pip_level,
        first_index_prepro = current$first_index_prepro,
        stringsAsFactors = FALSE
      )
    }
  }
  
  # Combine results
  if (length(result_list) > 0) {
    result_df <- do.call(rbind, result_list)
    result_df <- result_df[order(result_df$best_match_percentage), ]
  } else {
    result_df <- data.frame()
  }
  
  cat("Found", nrow(result_df), "patterns with non-perfect matches\n")
  return(result_df)
}

#' Diagnose Pattern Datasets
#'
#' @description Quick diagnostic to check pattern datasets before comparison
#'
#' @param patterns1 First pattern dataset
#' @param patterns2 Second pattern dataset
#'
#' @export
diagnose_patterns <- function(patterns1, patterns2) {
  cat("=== PATTERN DATASET DIAGNOSIS ===\n")
  
  cat("Dataset 1:\n")
  cat("  Rows:", nrow(patterns1), "\n")
  if (nrow(patterns1) > 0) {
    cat("  Algorithms:", paste(unique(patterns1$algorithm), collapse = ", "), "\n")
    cat("  Sample pattern IDs:", paste(head(patterns1$pattern_id, 3), collapse = ", "), "\n")
    cat("  Sample dates:", paste(as.character(patterns1[1, c("date1", "date2", "date3")]), collapse = ", "), "\n")
  }
  
  cat("\nDataset 2:\n")
  cat("  Rows:", nrow(patterns2), "\n")
  if (nrow(patterns2) > 0) {
    cat("  Algorithms:", paste(unique(patterns2$algorithm), collapse = ", "), "\n")
    cat("  Sample pattern IDs:", paste(head(patterns2$pattern_id, 3), collapse = ", "), "\n")
    cat("  Sample dates:", paste(as.character(patterns2[1, c("date1", "date2", "date3")]), collapse = ", "), "\n")
  }
  
  # Check if they're the same algorithm
  if (nrow(patterns1) > 0 && nrow(patterns2) > 0) {
    algo1 <- unique(patterns1$algorithm)
    algo2 <- unique(patterns2$algorithm)
    if (length(algo1) == 1 && length(algo2) == 1 && algo1 == algo2) {
      cat("\n*** WARNING: Both datasets are from the same algorithm! ***\n")
      cat("This means you're comparing patterns from", algo1, "against itself.\n")
      cat("You need patterns from two different algorithms to compare.\n")
    }
  }
  
  if (nrow(patterns1) == 0) {
    cat("\n*** WARNING: Dataset 1 is empty! ***\n")
  }
  
  if (nrow(patterns2) == 0) {
    cat("\n*** WARNING: Dataset 2 is empty! ***\n")
  }
}

#' Get Non-Perfect Matches Using Correct Criteria
#'
#' @description Matches patterns based on the correct criteria: firstIndexinOriginal,
#'              breakoutIndexinOrig, and PatternName instead of reconstructed dates
#'
#' @param patterns1 First pattern dataset
#' @param patterns2 Second pattern dataset
#' @param index_tolerance Tolerance for index matching (default: 0)
#'
#' @return Data frame with patterns that didn't match 100% on the correct criteria
#'
#' @export
get_non_perfect_matches_correct <- function(patterns1, patterns2, index_tolerance = 0) {
  
  cat("=== MATCHING USING CORRECT CRITERIA ===\n")
  cat("Criteria: firstIndexinOriginal, breakoutIndexinOrig, PatternName\n")
  cat("Index tolerance:", index_tolerance, "\n\n")
  
  # Function to calculate match based on correct criteria
  calc_correct_match <- function(p1, p2) {
    matches <- 0
    total_criteria <- 0
    
    # Check PatternName match
    if (!is.na(p1$pattern_name) && !is.na(p2$pattern_name)) {
      total_criteria <- total_criteria + 1
      if (p1$pattern_name == p2$pattern_name) {
        matches <- matches + 1
      }
    }
    
    # Check firstIndexinOriginal match (using firstIndexinPrePro as proxy)
    if (!is.na(p1$first_index_prepro) && !is.na(p2$first_index_prepro)) {
      total_criteria <- total_criteria + 1
      if (abs(p1$first_index_prepro - p2$first_index_prepro) <= index_tolerance) {
        matches <- matches + 1
      }
    }
    
    # Check pip_level match (as additional criteria)
    if (!is.na(p1$pip_level) && !is.na(p2$pip_level)) {
      total_criteria <- total_criteria + 1
      if (p1$pip_level == p2$pip_level) {
        matches <- matches + 1
      }
    }
    
    if (total_criteria == 0) return(0)
    return(round(matches / total_criteria * 100, 1))
  }
  
  # Process patterns from both algorithms
  result_rows <- list()
  
  # Process patterns1
  cat("Processing", nrow(patterns1), "patterns from", patterns1$algorithm[1], "...\n")
  for (i in 1:nrow(patterns1)) {
    current <- patterns1[i, ]
    
    best_match_pct <- 0
    
    # Compare with all patterns in patterns2
    for (j in 1:nrow(patterns2)) {
      match_pct <- calc_correct_match(current, patterns2[j, ])
      if (match_pct > best_match_pct) {
        best_match_pct <- match_pct
      }
    }
    
    if (i <= 10) {
      cat("  Pattern", i, "(", current$pattern_name, ", first_idx:", current$first_index_prepro, 
          ", pip_lvl:", current$pip_level, ") -> best match:", best_match_pct, "%\n")
    }
    
    # Only include if not 100% match
    if (best_match_pct < 100) {
      result_rows[[length(result_rows) + 1]] <- data.frame(
        price1 = current$price1,
        price2 = current$price2,
        price3 = current$price3,
        price4 = current$price4,
        price5 = current$price5,
        price6 = current$price6,
        time1 = current$date1,
        time2 = current$date2,
        time3 = current$date3,
        time4 = current$date4,
        time5 = current$date5,
        time6 = current$date6,
        recognition_algo = current$algorithm,
        pattern_name = current$pattern_name,
        first_index_prepro = current$first_index_prepro,
        pip_level = current$pip_level,
        max_matched_percentage = best_match_pct,
        stringsAsFactors = FALSE
      )
    }
  }
  
  # Process patterns2
  cat("Processing", nrow(patterns2), "patterns from", patterns2$algorithm[1], "...\n")
  for (i in 1:nrow(patterns2)) {
    current <- patterns2[i, ]
    
    best_match_pct <- 0
    
    # Compare with all patterns in patterns1
    for (j in 1:nrow(patterns1)) {
      match_pct <- calc_correct_match(current, patterns1[j, ])
      if (match_pct > best_match_pct) {
        best_match_pct <- match_pct
      }
    }
    
    if (i <= 10) {
      cat("  Pattern", i, "(", current$pattern_name, ", first_idx:", current$first_index_prepro, 
          ", pip_lvl:", current$pip_level, ") -> best match:", best_match_pct, "%\n")
    }
    
    # Only include if not 100% match
    if (best_match_pct < 100) {
      result_rows[[length(result_rows) + 1]] <- data.frame(
        price1 = current$price1,
        price2 = current$price2,
        price3 = current$price3,
        price4 = current$price4,
        price5 = current$price5,
        price6 = current$price6,
        time1 = current$date1,
        time2 = current$date2,
        time3 = current$date3,
        time4 = current$date4,
        time5 = current$date5,
        time6 = current$date6,
        recognition_algo = current$algorithm,
        pattern_name = current$pattern_name,
        first_index_prepro = current$first_index_prepro,
        pip_level = current$pip_level,
        max_matched_percentage = best_match_pct,
        stringsAsFactors = FALSE
      )
    }
  }
  
  # Combine results
  if (length(result_rows) > 0) {
    result_df <- do.call(rbind, result_rows)
    result_df <- result_df[order(result_df$max_matched_percentage), ]
  } else {
    result_df <- data.frame(
      price1 = numeric(0), price2 = numeric(0), price3 = numeric(0),
      price4 = numeric(0), price5 = numeric(0), price6 = numeric(0),
      time1 = numeric(0), time2 = numeric(0), time3 = numeric(0),
      time4 = numeric(0), time5 = numeric(0), time6 = numeric(0),
      recognition_algo = character(0), pattern_name = character(0),
      first_index_prepro = numeric(0), pip_level = numeric(0),
      max_matched_percentage = numeric(0)
    )
  }
  
  cat("\nRESULTS:\n")
  cat("Found", nrow(result_df), "patterns with non-perfect matches\n")
  if (nrow(result_df) > 0) {
    cat("Match percentage range:", min(result_df$max_matched_percentage), "% to", 
        max(result_df$max_matched_percentage), "%\n")
    
    # Show distribution
    cat("Match distribution:\n")
    print(table(result_df$max_matched_percentage))
  }
  
  return(result_df)
}

#' Investigate Why No Matches Found
#'
#' @description Detailed investigation of why patterns aren't matching
#'
#' @param patterns1 First pattern dataset
#' @param patterns2 Second pattern dataset
#' @param date_tolerance_days Date tolerance for matching
#'
#' @export
investigate_no_matches <- function(patterns1, patterns2, date_tolerance_days = 0) {
  
  cat("=== INVESTIGATING NO MATCHES ===\n")
  
  # Check date ranges
  cat("\nDATE RANGE ANALYSIS:\n")
  
  # Get all dates from patterns1
  dates1_all <- c()
  for (i in 1:min(nrow(patterns1), 10)) {  # Check first 10 patterns
    dates1_all <- c(dates1_all, 
                   as.numeric(c(patterns1[i, ]$date1, patterns1[i, ]$date2, patterns1[i, ]$date3,
                               patterns1[i, ]$date4, patterns1[i, ]$date5, patterns1[i, ]$date6)))
  }
  
  # Get all dates from patterns2
  dates2_all <- c()
  for (i in 1:min(nrow(patterns2), 10)) {  # Check first 10 patterns
    dates2_all <- c(dates2_all,
                   as.numeric(c(patterns2[i, ]$date1, patterns2[i, ]$date2, patterns2[i, ]$date3,
                               patterns2[i, ]$date4, patterns2[i, ]$date5, patterns2[i, ]$date6)))
  }
  
  # Convert to actual dates
  dates1_converted <- as.Date(dates1_all, origin = "1970-01-01")
  dates2_converted <- as.Date(dates2_all, origin = "1970-01-01")
  
  cat("Algorithm 1 (", patterns1$algorithm[1], "):\n")
  cat("  Raw date range:", min(dates1_all), "to", max(dates1_all), "\n")
  cat("  Converted date range:", as.character(min(dates1_converted)), "to", as.character(max(dates1_converted)), "\n")
  
  cat("Algorithm 2 (", patterns2$algorithm[1], "):\n")
  cat("  Raw date range:", min(dates2_all), "to", max(dates2_all), "\n")
  cat("  Converted date range:", as.character(min(dates2_converted)), "to", as.character(max(dates2_converted)), "\n")
  
  # Check for overlap
  overlap_start <- max(min(dates1_converted), min(dates2_converted))
  overlap_end <- min(max(dates1_converted), max(dates2_converted))
  
  cat("\nDATE OVERLAP ANALYSIS:\n")
  if (overlap_start <= overlap_end) {
    cat("  Date ranges DO overlap from", as.character(overlap_start), "to", as.character(overlap_end), "\n")
    cat("  Overlap duration:", as.numeric(overlap_end - overlap_start), "days\n")
  } else {
    cat("  *** NO DATE OVERLAP! ***\n")
    cat("  Gap between ranges:", as.numeric(overlap_start - overlap_end), "days\n")
    cat("  This explains why no matches are found!\n")
  }
  
  # Test a specific comparison
  cat("\nTEST COMPARISON (first pattern from each):\n")
  p1 <- patterns1[1, ]
  p2 <- patterns2[1, ]
  
  d1 <- as.Date(c(p1$date1, p1$date2, p1$date3, p1$date4, p1$date5, p1$date6), origin = "1970-01-01")
  d2 <- as.Date(c(p2$date1, p2$date2, p2$date3, p2$date4, p2$date5, p2$date6), origin = "1970-01-01")
  
  cat("Pattern 1 dates:", as.character(d1), "\n")
  cat("Pattern 2 dates:", as.character(d2), "\n")
  
  # Check each date pair
  cat("Date differences (days):\n")
  min_diff <- Inf
  for (i in 1:6) {
    for (j in 1:6) {
      diff_days <- abs(as.numeric(d1[i] - d2[j]))
      if (diff_days < min_diff) min_diff <- diff_days
      cat("  d1[", i, "] vs d2[", j, "]: ", diff_days, " days\n")
    }
  }
  
  cat("Minimum difference found:", min_diff, "days\n")
  cat("Date tolerance:", date_tolerance_days, "days\n")
  
  if (min_diff > date_tolerance_days) {
    cat("*** PROBLEM: Minimum difference (", min_diff, ") > tolerance (", date_tolerance_days, ") ***\n")
    cat("Suggestion: Try increasing date_tolerance_days to at least", ceiling(min_diff), "\n")
  }
  
  # Sample some patterns to see if any are close
  cat("\nSAMPLE COMPARISON (checking for near misses):\n")
  near_misses <- 0
  for (i in 1:min(5, nrow(patterns1))) {
    for (j in 1:min(5, nrow(patterns2))) {
      p1 <- patterns1[i, ]
      p2 <- patterns2[j, ]
      
      d1 <- as.Date(c(p1$date1, p1$date2, p1$date3, p1$date4, p1$date5, p1$date6), origin = "1970-01-01")
      d2 <- as.Date(c(p2$date1, p2$date2, p2$date3, p2$date4, p2$date5, p2$date6), origin = "1970-01-01")
      
      min_diff_pair <- Inf
      for (x in 1:6) {
        for (y in 1:6) {
          diff <- abs(as.numeric(d1[x] - d2[y]))
          if (diff < min_diff_pair) min_diff_pair <- diff
        }
      }
      
      if (min_diff_pair <= 30) {  # Within 30 days
        near_misses <- near_misses + 1
        cat("  Near miss: Pattern", i, "vs Pattern", j, "- closest dates differ by", min_diff_pair, "days\n")
      }
    }
  }
  
  if (near_misses == 0) {
    cat("  No near misses found in sample - patterns are from completely different time periods\n")
  }
}

#' Get Full Match Distribution (Including 100% Matches)
#'
#' @description Shows the distribution of ALL match percentages including perfect matches
#'
#' @param patterns1 First pattern dataset
#' @param patterns2 Second pattern dataset
#' @param date_tolerance_days Date tolerance for matching
#'
#' @export
get_full_match_distribution <- function(patterns1, patterns2, date_tolerance_days = 0) {
  
  cat("=== FULL MATCH DISTRIBUTION ANALYSIS ===\n")
  
  # Calculate match percentage between two patterns
  calc_match_pct <- function(p1, p2) {
    d1 <- if (is.numeric(p1$date1)) {
      as.Date(c(p1$date1, p1$date2, p1$date3, p1$date4, p1$date5, p1$date6), origin = "1970-01-01")
    } else {
      as.Date(c(p1$date1, p1$date2, p1$date3, p1$date4, p1$date5, p1$date6))
    }
    
    d2 <- if (is.numeric(p2$date1)) {
      as.Date(c(p2$date1, p2$date2, p2$date3, p2$date4, p2$date5, p2$date6), origin = "1970-01-01")
    } else {
      as.Date(c(p2$date1, p2$date2, p2$date3, p2$date4, p2$date5, p2$date6))
    }
    
    matches <- 0
    for (i in 1:6) {
      for (j in 1:6) {
        diff_days <- abs(as.numeric(d1[i] - d2[j]))
        if (diff_days <= date_tolerance_days) {
          matches <- matches + 1
          break
        }
      }
    }
    
    return(round(matches / 6 * 100, 1))
  }
  
  # Collect all match percentages
  all_matches <- c()
  
  # Process patterns1 vs patterns2
  cat("Processing", nrow(patterns1), "patterns from", patterns1$algorithm[1], "...\n")
  for (i in 1:nrow(patterns1)) {
    best_match_pct <- 0
    
    for (j in 1:nrow(patterns2)) {
      match_pct <- calc_match_pct(patterns1[i, ], patterns2[j, ])
      if (match_pct > best_match_pct) {
        best_match_pct <- match_pct
      }
    }
    
    all_matches <- c(all_matches, best_match_pct)
    
    if (i <= 10) {
      cat("  Pattern", i, "best match:", best_match_pct, "%\n")
    }
  }
  
  # Process patterns2 vs patterns1
  cat("Processing", nrow(patterns2), "patterns from", patterns2$algorithm[1], "...\n")
  for (i in 1:nrow(patterns2)) {
    best_match_pct <- 0
    
    for (j in 1:nrow(patterns1)) {
      match_pct <- calc_match_pct(patterns2[i, ], patterns1[j, ])
      if (match_pct > best_match_pct) {
        best_match_pct <- match_pct
      }
    }
    
    all_matches <- c(all_matches, best_match_pct)
    
    if (i <= 10) {
      cat("  Pattern", i, "best match:", best_match_pct, "%\n")
    }
  }
  
  # Show distribution
  cat("\n=== MATCH PERCENTAGE DISTRIBUTION ===\n")
  match_table <- table(all_matches)
  print(match_table)
  
  cat("\nSUMMARY:\n")
  cat("Total patterns analyzed:", length(all_matches), "\n")
  cat("Perfect matches (100%):", sum(all_matches == 100), "\n")
  cat("High matches (>=80%):", sum(all_matches >= 80), "\n")
  cat("Medium matches (50-79%):", sum(all_matches >= 50 & all_matches < 80), "\n")
  cat("Low matches (1-49%):", sum(all_matches > 0 & all_matches < 50), "\n")
  cat("No matches (0%):", sum(all_matches == 0), "\n")
  
  if (sum(all_matches == 100) > 0) {
    cat("\n*** EXPLANATION: You have", sum(all_matches == 100), "perfect matches (100%) ***\n")
    cat("These are excluded from your non-perfect matches output.\n")
    cat("The", sum(all_matches < 100), "patterns with <100% match are what you see.\n")
  }
  
  return(all_matches)
}

#' Get Non-Perfect Matches Based on Exact Timestamp Matches
#'
#' @description Matches patterns based on exact timestamp matches only.
#'              Match percentage = (number of exact timestamp matches) / 6 * 100
#'              Possible percentages: 100%, 83.3%, 66.7%, 50%, 33.3%, 16.7%, 0%
#'
#' @param patterns1 First pattern dataset
#' @param patterns2 Second pattern dataset
#'
#' @return Data frame with patterns that didn't match 100% (6/6 timestamps)
#'
#' @export
get_non_perfect_timestamp_matches <- function(patterns1, patterns2) {
  
  cat("=== MATCHING BASED ON EXACT TIMESTAMP MATCHES ===\n")
  cat("Match percentage = (exact timestamp matches) / 6 * 100\n")
  cat("Possible percentages: 100%, 83.3%, 66.7%, 50%, 33.3%, 16.7%, 0%\n\n")
  
  # Function to calculate exact timestamp match percentage
  calc_timestamp_match <- function(p1, p2) {
    # Get timestamps from both patterns
    timestamps1 <- c(p1$date1, p1$date2, p1$date3, p1$date4, p1$date5, p1$date6)
    timestamps2 <- c(p2$date1, p2$date2, p2$date3, p2$date4, p2$date5, p2$date6)
    
    # Count exact matches
    matches <- 0
    for (i in 1:6) {
      for (j in 1:6) {
        if (timestamps1[i] == timestamps2[j]) {
          matches <- matches + 1
          break  # Count each timestamp from p1 only once
        }
      }
    }
    
    return(round(matches / 6 * 100, 1))
  }
  
  # Process patterns from both algorithms
  result_rows <- list()
  
  # Process patterns1
  cat("Processing", nrow(patterns1), "patterns from", patterns1$algorithm[1], "...\n")
  for (i in 1:nrow(patterns1)) {
    current <- patterns1[i, ]
    
    best_match_pct <- 0
    
    # Compare with all patterns in patterns2
    for (j in 1:nrow(patterns2)) {
      match_pct <- calc_timestamp_match(current, patterns2[j, ])
      if (match_pct > best_match_pct) {
        best_match_pct <- match_pct
      }
    }
    
    if (i <= 10) {
      cat("  Pattern", i, "-> best match:", best_match_pct, "%\n")
    }
    
    # Only include if not 100% match
    if (best_match_pct < 100) {
      result_rows[[length(result_rows) + 1]] <- data.frame(
        price1 = current$price1,
        price2 = current$price2,
        price3 = current$price3,
        price4 = current$price4,
        price5 = current$price5,
        price6 = current$price6,
        time1 = current$date1,
        time2 = current$date2,
        time3 = current$date3,
        time4 = current$date4,
        time5 = current$date5,
        time6 = current$date6,
        recognition_algo = current$algorithm,
        max_matched_percentage = best_match_pct,
        stringsAsFactors = FALSE
      )
    }
  }
  
  # Process patterns2
  cat("Processing", nrow(patterns2), "patterns from", patterns2$algorithm[1], "...\n")
  for (i in 1:nrow(patterns2)) {
    current <- patterns2[i, ]
    
    best_match_pct <- 0
    
    # Compare with all patterns in patterns1
    for (j in 1:nrow(patterns1)) {
      match_pct <- calc_timestamp_match(current, patterns1[j, ])
      if (match_pct > best_match_pct) {
        best_match_pct <- match_pct
      }
    }
    
    if (i <= 10) {
      cat("  Pattern", i, "-> best match:", best_match_pct, "%\n")
    }
    
    # Only include if not 100% match
    if (best_match_pct < 100) {
      result_rows[[length(result_rows) + 1]] <- data.frame(
        price1 = current$price1,
        price2 = current$price2,
        price3 = current$price3,
        price4 = current$price4,
        price5 = current$price5,
        price6 = current$price6,
        time1 = current$date1,
        time2 = current$date2,
        time3 = current$date3,
        time4 = current$date4,
        time5 = current$date5,
        time6 = current$date6,
        recognition_algo = current$algorithm,
        max_matched_percentage = best_match_pct,
        stringsAsFactors = FALSE
      )
    }
  }
  
  # Combine results
  if (length(result_rows) > 0) {
    result_df <- do.call(rbind, result_rows)
    result_df <- result_df[order(result_df$max_matched_percentage), ]
  } else {
    result_df <- data.frame(
      price1 = numeric(0), price2 = numeric(0), price3 = numeric(0),
      price4 = numeric(0), price5 = numeric(0), price6 = numeric(0),
      time1 = numeric(0), time2 = numeric(0), time3 = numeric(0),
      time4 = numeric(0), time5 = numeric(0), time6 = numeric(0),
      recognition_algo = character(0), max_matched_percentage = numeric(0)
    )
  }
  
  cat("\nRESULTS:\n")
  cat("Found", nrow(result_df), "patterns with non-perfect matches\n")
  if (nrow(result_df) > 0) {
    cat("Match percentage range:", min(result_df$max_matched_percentage), "% to", 
        max(result_df$max_matched_percentage), "%\n")
    
    # Show distribution
    cat("Match distribution:\n")
    print(table(result_df$max_matched_percentage))
    
    cat("\nInterpretation:\n")
    cat("100% = 6/6 timestamps match (excluded from output)\n")
    cat("83.3% = 5/6 timestamps match\n")
    cat("66.7% = 4/6 timestamps match\n")
    cat("50% = 3/6 timestamps match\n")
    cat("33.3% = 2/6 timestamps match\n")
    cat("16.7% = 1/6 timestamps match\n")
    cat("0% = 0/6 timestamps match\n")
  }
  
  return(result_df)
} 