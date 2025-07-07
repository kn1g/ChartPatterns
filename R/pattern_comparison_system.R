#' Comprehensive Pattern Comparison System
#'
#' This file contains functions to:
#' 1. Remove redundant patterns from both algorithms
#' 2. Compare cleaned pattern subsets
#' 3. Identify and analyze deviations
#' 4. Generate comparison reports and visualizations

#' Remove Redundant Patterns (Improved Version)
#'
#' @description Removes redundant patterns using intersection approach:
#'              A pattern must survive BOTH first-index and breakout-index deduplication
#'              Prefers valid patterns over invalid, then lowest PIP level
#'
#' @param patterns Pattern data frame 
#' @param algorithm_name Name of the algorithm for logging
#'
#' @return Cleaned pattern data frame with redundants removed
#'
#' @export
remove_redundant_patterns <- function(patterns, algorithm_name = "unknown") {
  
  cat("=== REMOVING REDUNDANT PATTERNS (IMPROVED) ===\n")
  cat("Algorithm:", algorithm_name, "\n")
  cat("Original patterns:", nrow(patterns), "\n")
  
  # Convert to data frame if it's a tibble
  patterns <- as.data.frame(patterns)
  
  # Check for required columns and standardize names if needed
  required_mappings <- list(
    "PatternName" = c("patternInfo.PatternName", "PatternName"),
    "firstIndexinOriginal" = c("patternInfo.firstIndexinOriginal", "firstIndexinOriginal", "patternInfo.firstIndexinPrePro", "firstIndexinPrePro"),
    "breakoutIndexinOrig" = c("patternInfo.breakoutIndexinOrig", "breakoutIndexinOrig"),
    "validPattern" = c("patternInfo.validPattern", "validPattern"),
    "PIPlvl" = c("PIPlvl")
  )
  
  # Map columns to standard names
  for (std_name in names(required_mappings)) {
    found_col <- NULL
    for (possible_name in required_mappings[[std_name]]) {
      if (possible_name %in% names(patterns)) {
        found_col <- possible_name
        break
      }
    }
    if (!is.null(found_col)) {
      if (std_name != found_col) {
        patterns[[std_name]] <- patterns[[found_col]]
      }
    } else if (std_name == "PIPlvl") {
      # Create dummy PIPlvl if not found
      patterns$PIPlvl <- 1
      cat("Note: No PIPlvl column found, using default value of 1\n")
    } else {
      cat("Warning: Column", std_name, "not found\n")
    }
  }
  
  # Check we have minimum required columns
  if (!all(c("PatternName", "validPattern") %in% names(patterns))) {
    cat("ERROR: Missing essential columns\n")
    return(patterns)
  }
  
  cat("Columns mapped successfully\n")
  cat("  Valid patterns:", sum(patterns$validPattern, na.rm = TRUE), "\n")
  cat("  Invalid patterns:", sum(!patterns$validPattern, na.rm = TRUE), "\n")
  
  # Helper function to pick best row from a group
  pick_best <- function(d) {
    # If any are valid, drop the invalids
    if (any(d$validPattern, na.rm = TRUE)) {
      d <- d[d$validPattern, , drop = FALSE]
    }
    # Then keep the row(s) with minimal PIPlvl, break ties by taking the first
    min_pip <- min(d$PIPlvl, na.rm = TRUE)
    d <- d[d$PIPlvl == min_pip, , drop = FALSE]
    return(d[1, , drop = FALSE])
  }
  
  # Add row IDs for tracking
  patterns$.row_id <- 1:nrow(patterns)
  
  # Winners by the first-index rule
  cat("\nStep 1: Applying first-index deduplication rule\n")
  if ("firstIndexinOriginal" %in% names(patterns)) {
    first_groups <- split(patterns, list(patterns$PatternName, patterns$firstIndexinOriginal), drop = TRUE)
  } else {
    cat("Warning: Using firstIndexinPrePro instead of firstIndexinOriginal\n")
    first_groups <- split(patterns, list(patterns$PatternName, patterns$firstIndexinPrePro), drop = TRUE)
  }
  
  keep1 <- c()
  for (group in first_groups) {
    if (nrow(group) > 0) {
      best <- pick_best(group)
      keep1 <- c(keep1, best$.row_id)
    }
  }
  
  cat("Patterns surviving first-index rule:", length(keep1), "\n")
  
  # Winners by the breakout-index rule
  cat("\nStep 2: Applying breakout-index deduplication rule\n")
  if ("breakoutIndexinOrig" %in% names(patterns)) {
    breakout_groups <- split(patterns, list(patterns$PatternName, patterns$breakoutIndexinOrig), drop = TRUE)
  } else {
    cat("Warning: No breakout index found, skipping breakout-index deduplication\n")
    keep2 <- patterns$.row_id  # Keep all
  }
  
  if ("breakoutIndexinOrig" %in% names(patterns)) {
    keep2 <- c()
    for (group in breakout_groups) {
      if (nrow(group) > 0) {
        best <- pick_best(group)
        keep2 <- c(keep2, best$.row_id)
      }
    }
    cat("Patterns surviving breakout-index rule:", length(keep2), "\n")
  }
  
  # Only rows that won BOTH pass-1 and pass-2 survive
  final_keep <- intersect(keep1, keep2)
  final_patterns <- patterns[patterns$.row_id %in% final_keep, ]
  final_patterns$.row_id <- NULL
  
  cat("\nFINAL RESULTS:\n")
  cat("Original patterns:", nrow(patterns), "\n")
  cat("Survived first-index rule:", length(keep1), "\n")
  cat("Survived breakout-index rule:", length(keep2), "\n")
  cat("Survived BOTH rules (final):", nrow(final_patterns), "\n")
  cat("Reduction:", round((1 - nrow(final_patterns)/nrow(patterns)) * 100, 1), "%\n")
  
  # Show pattern type distribution
  if (nrow(final_patterns) > 0) {
    cat("\nFinal pattern type distribution:\n")
    print(table(final_patterns$PatternName, final_patterns$validPattern))
  }
  
  return(final_patterns)
}


#' Compare Cleaned Pattern Sets
#'
#' @description Compares two cleaned pattern sets to identify:
#'              - Perfect matches (same name, start, end)
#'              - Partial matches (same name, different start/end)
#'              - Unique patterns (found in only one algorithm)
#'
#' @param patterns1 First cleaned pattern set
#' @param patterns2 Second cleaned pattern set
#' @param algo1_name Name of first algorithm
#' @param algo2_name Name of second algorithm
#' @param index_tolerance Tolerance for index matching (default: 0)
#'
#' @return List with comparison results
#'
#' @export
compare_cleaned_patterns <- function(patterns1, patterns2, 
                                   algo1_name = "algo1", algo2_name = "algo2",
                                   index_tolerance = 0) {
  
  cat("=== COMPARING CLEANED PATTERN SETS ===\n")
  cat(algo1_name, ":", nrow(patterns1), "patterns\n")
  cat(algo2_name, ":", nrow(patterns2), "patterns\n")
  cat("Index tolerance:", index_tolerance, "\n\n")
  
  # Standardize column names for both datasets
  standardize_columns <- function(df) {
    # Convert to data frame if it's a tibble
    df <- as.data.frame(df)
    
    # Handle dotted column names
    if ("patternInfo.PatternName" %in% names(df)) {
      df$pattern_name <- df$`patternInfo.PatternName`
    } else if ("PatternName" %in% names(df)) {
      df$pattern_name <- df$PatternName
    }
    
    if ("patternInfo.firstIndexinPrePro" %in% names(df)) {
      df$first_index_prepro <- df$`patternInfo.firstIndexinPrePro`
    } else if ("firstIndexinPrePro" %in% names(df)) {
      df$first_index_prepro <- df$firstIndexinPrePro
    }
    
    if ("patternInfo.breakoutIndexinOrig" %in% names(df)) {
      df$breakout_index <- df$`patternInfo.breakoutIndexinOrig`
    } else if ("breakoutIndexinOrig" %in% names(df)) {
      df$breakout_index <- df$breakoutIndexinOrig
    }
    
    if ("PIPlvl" %in% names(df)) {
      df$pip_level <- df$PIPlvl
    } else {
      df$pip_level <- 1
    }
    
    if ("patternInfo.validPattern" %in% names(df)) {
      df$valid_pattern <- df$`patternInfo.validPattern`
    } else if ("validPattern" %in% names(df)) {
      df$valid_pattern <- df$validPattern
    }
    
    # Handle missing breakout_index (for invalid patterns)
    if (!"breakout_index" %in% names(df)) {
      df$breakout_index <- NA
    }
    df$breakout_index[is.na(df$breakout_index)] <- -999
    
    return(df)
  }
  
  patterns1 <- standardize_columns(patterns1)
  patterns2 <- standardize_columns(patterns2)
  
  # Add algorithm identifiers
  patterns1$algorithm <- algo1_name
  patterns2$algorithm <- algo2_name
  patterns1$pattern_id <- paste0(algo1_name, "_", 1:nrow(patterns1))
  patterns2$pattern_id <- paste0(algo2_name, "_", 1:nrow(patterns2))
  
  # Initialize result lists
  perfect_matches <- list()
  partial_matches <- list()
  unique_to_algo1 <- list()
  unique_to_algo2 <- list()
  
  matched_indices_2 <- c()
  
  # Compare each pattern from algo1 with all patterns from algo2
  for (i in 1:nrow(patterns1)) {
    p1 <- patterns1[i, ]
    
    best_match_type <- "none"
    best_match_index <- NA
    best_match_score <- 0
    
    for (j in 1:nrow(patterns2)) {
      p2 <- patterns2[j, ]
      
      # Check if same pattern name
      if (p1$pattern_name == p2$pattern_name) {
        
        # Check for perfect match (same name, start, end within tolerance)
        start_match <- abs(p1$first_index_prepro - p2$first_index_prepro) <= index_tolerance
        end_match <- abs(p1$breakout_index - p2$breakout_index) <= index_tolerance
        
        if (start_match && end_match) {
          # Perfect match
          if (best_match_score < 3) {
            best_match_type <- "perfect"
            best_match_index <- j
            best_match_score <- 3
          }
        } else if (start_match || end_match) {
          # Partial match (same name, one index matches)
          if (best_match_score < 2) {
            best_match_type <- "partial"
            best_match_index <- j
            best_match_score <- 2
          }
        } else {
          # Name-only match
          if (best_match_score < 1) {
            best_match_type <- "name_only"
            best_match_index <- j
            best_match_score <- 1
          }
        }
      }
    }
    
    # Record the best match found
    if (best_match_type == "perfect") {
      perfect_matches[[length(perfect_matches) + 1]] <- list(
        algo1_pattern = p1,
        algo2_pattern = patterns2[best_match_index, ],
        match_type = "perfect"
      )
      matched_indices_2 <- c(matched_indices_2, best_match_index)
      
    } else if (best_match_type %in% c("partial", "name_only")) {
      partial_matches[[length(partial_matches) + 1]] <- list(
        algo1_pattern = p1,
        algo2_pattern = patterns2[best_match_index, ],
        match_type = best_match_type
      )
      matched_indices_2 <- c(matched_indices_2, best_match_index)
      
    } else {
      # No match found
      unique_to_algo1[[length(unique_to_algo1) + 1]] <- p1
    }
  }
  
  # Find patterns unique to algo2
  for (j in 1:nrow(patterns2)) {
    if (!j %in% matched_indices_2) {
      unique_to_algo2[[length(unique_to_algo2) + 1]] <- patterns2[j, ]
    }
  }
  
  # Convert lists to data frames
  perfect_df <- if (length(perfect_matches) > 0) {
    do.call(rbind, lapply(perfect_matches, function(x) {
      data.frame(
        algo1_id = x$algo1_pattern$pattern_id,
        algo1_name = x$algo1_pattern$pattern_name,
        algo1_start = x$algo1_pattern$first_index_prepro,
        algo1_end = x$algo1_pattern$breakout_index,
        algo1_valid = x$algo1_pattern$valid_pattern,
        algo2_id = x$algo2_pattern$pattern_id,
        algo2_name = x$algo2_pattern$pattern_name,
        algo2_start = x$algo2_pattern$first_index_prepro,
        algo2_end = x$algo2_pattern$breakout_index,
        algo2_valid = x$algo2_pattern$valid_pattern,
        match_type = x$match_type,
        stringsAsFactors = FALSE
      )
    }))
  } else {
    data.frame()
  }
  
  partial_df <- if (length(partial_matches) > 0) {
    do.call(rbind, lapply(partial_matches, function(x) {
      data.frame(
        algo1_id = x$algo1_pattern$pattern_id,
        algo1_name = x$algo1_pattern$pattern_name,
        algo1_start = x$algo1_pattern$first_index_prepro,
        algo1_end = x$algo1_pattern$breakout_index,
        algo1_valid = x$algo1_pattern$valid_pattern,
        algo2_id = x$algo2_pattern$pattern_id,
        algo2_name = x$algo2_pattern$pattern_name,
        algo2_start = x$algo2_pattern$first_index_prepro,
        algo2_end = x$algo2_pattern$breakout_index,
        algo2_valid = x$algo2_pattern$valid_pattern,
        match_type = x$match_type,
        start_diff = x$algo1_pattern$first_index_prepro - x$algo2_pattern$first_index_prepro,
        end_diff = x$algo1_pattern$breakout_index - x$algo2_pattern$breakout_index,
        stringsAsFactors = FALSE
      )
    }))
  } else {
    data.frame()
  }
  
  unique1_df <- if (length(unique_to_algo1) > 0) {
    do.call(rbind, unique_to_algo1)
  } else {
    data.frame()
  }
  
  unique2_df <- if (length(unique_to_algo2) > 0) {
    do.call(rbind, unique_to_algo2)
  } else {
    data.frame()
  }
  
  # Print summary
  cat("COMPARISON RESULTS:\n")
  cat("Perfect matches:", nrow(perfect_df), "\n")
  cat("Partial matches:", nrow(partial_df), "\n")
  cat("Unique to", algo1_name, ":", nrow(unique1_df), "\n")
  cat("Unique to", algo2_name, ":", nrow(unique2_df), "\n")
  cat("Total patterns compared:", nrow(patterns1) + nrow(patterns2), "\n")
  cat("Match rate:", round((nrow(perfect_df) + nrow(partial_df)) / nrow(patterns1) * 100, 1), "%\n")
  
  return(list(
    perfect_matches = perfect_df,
    partial_matches = partial_df,
    unique_to_algo1 = unique1_df,
    unique_to_algo2 = unique2_df,
    summary = list(
      perfect_count = nrow(perfect_df),
      partial_count = nrow(partial_df),
      unique1_count = nrow(unique1_df),
      unique2_count = nrow(unique2_df),
      total_patterns = nrow(patterns1) + nrow(patterns2),
      match_rate = round((nrow(perfect_df) + nrow(partial_df)) / nrow(patterns1) * 100, 1)
    )
  ))
}


#' Generate Comparison Report
#'
#' @description Generates a comprehensive comparison report
#'
#' @param comparison_result Result from compare_cleaned_patterns
#' @param algo1_name Name of first algorithm
#' @param algo2_name Name of second algorithm
#'
#' @export
generate_comparison_report <- function(comparison_result, algo1_name = "algo1", algo2_name = "algo2") {
  
  cat("=== PATTERN COMPARISON REPORT ===\n")
  cat("Algorithms:", algo1_name, "vs", algo2_name, "\n")
  cat("Generated:", Sys.time(), "\n\n")
  
  # Overall summary
  cat("OVERALL SUMMARY:\n")
  cat("Perfect matches:", comparison_result$summary$perfect_count, "\n")
  cat("Partial matches:", comparison_result$summary$partial_count, "\n")
  cat("Unique to", algo1_name, ":", comparison_result$summary$unique1_count, "\n")
  cat("Unique to", algo2_name, ":", comparison_result$summary$unique2_count, "\n")
  cat("Match rate:", comparison_result$summary$match_rate, "%\n\n")
  
  # Perfect matches analysis
  if (nrow(comparison_result$perfect_matches) > 0) {
    cat("PERFECT MATCHES ANALYSIS:\n")
    cat("These patterns have identical name, start, and end indices:\n")
    print(comparison_result$perfect_matches[1:min(5, nrow(comparison_result$perfect_matches)), 
                                           c("algo1_id", "algo1_name", "algo1_start", "algo1_end")])
    cat("... (showing first 5)\n\n")
  }
  
  # Partial matches analysis
  if (nrow(comparison_result$partial_matches) > 0) {
    cat("PARTIAL MATCHES ANALYSIS:\n")
    cat("These patterns have same name but different start/end indices:\n")
    
    # Show index differences
    start_diffs <- comparison_result$partial_matches$start_diff
    end_diffs <- comparison_result$partial_matches$end_diff
    
    cat("Start index differences: range", min(start_diffs), "to", max(start_diffs), "\n")
    cat("End index differences: range", min(end_diffs), "to", max(end_diffs), "\n")
    
    print(comparison_result$partial_matches[1:min(5, nrow(comparison_result$partial_matches)), 
                                           c("algo1_id", "algo1_name", "start_diff", "end_diff", "match_type")])
    cat("... (showing first 5)\n\n")
  }
  
  # Unique patterns analysis
  if (nrow(comparison_result$unique_to_algo1) > 0) {
    cat("PATTERNS UNIQUE TO", toupper(algo1_name), ":\n")
    unique1_summary <- table(comparison_result$unique_to_algo1$pattern_name, 
                            comparison_result$unique_to_algo1$valid_pattern)
    print(unique1_summary)
    cat("\n")
  }
  
  if (nrow(comparison_result$unique_to_algo2) > 0) {
    cat("PATTERNS UNIQUE TO", toupper(algo2_name), ":\n")
    unique2_summary <- table(comparison_result$unique_to_algo2$pattern_name, 
                            comparison_result$unique_to_algo2$valid_pattern)
    print(unique2_summary)
    cat("\n")
  }
  
  # Recommendations
  cat("RECOMMENDATIONS:\n")
  if (comparison_result$summary$match_rate > 90) {
    cat("✓ Excellent match rate! Both algorithms are highly consistent.\n")
  } else if (comparison_result$summary$match_rate > 70) {
    cat("⚠ Good match rate but investigate partial matches and unique patterns.\n")
  } else {
    cat("⚠ Low match rate - significant differences between algorithms detected.\n")
  }
  
  if (nrow(comparison_result$partial_matches) > 0) {
    cat("• Investigate partial matches - they may indicate systematic differences.\n")
  }
  
  if (nrow(comparison_result$unique_to_algo1) > 0 || nrow(comparison_result$unique_to_algo2) > 0) {
    cat("• Analyze unique patterns to ensure no systematic pattern types are missed.\n")
  }
} 