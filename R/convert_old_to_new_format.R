#' Convert Old Algorithm Results to New Algorithm Format
#'
#' @description Converts pattern detection results from old algorithm (helpPatternRex)
#'              to new algorithm format (twoRuns) by adjusting PIPlvl and firstIndexinPrePro
#'              to account for the difference in turning points filtering.
#'
#' @param old_results Results from old algorithm (helpPatternRex output)
#' @param sample_data Original sample data with TSData and PIPData
#'
#' @return Data frame with converted results matching new algorithm format
#'
#' @details
#' The old algorithm uses:
#' 1. PIPlvl + 1 PIPs from original data
#' 2. Sort chronologically
#' 3. Apply FindTurningPoints filtering
#' 4. Use firstIndexinPrePro as index into filtered array
#'
#' The new algorithm uses:
#' 1. PIPlvl PIPs from original data
#' 2. Sort chronologically
#' 3. Use firstIndexinPrePro as direct index (no filtering)
#'
#' This function reverse-engineers the new algorithm's PIPlvl and firstIndexinPrePro
#' values that would produce the same pattern points.
#'
#' @examples
#' \dontrun{
#' library(ChartPatterns)
#' data(sample_data)
#' 
#' # Get old algorithm results
#' old_results <- helpPatternRex(sample_data, fastFind)
#' 
#' # Convert to new format
#' converted_results <- convert_old_to_new_format(old_results, sample_data)
#' 
#' # Now can use with new algorithm plotting
#' plot_single_pattern(sample_data, converted_results, pattern_index = 1, 
#'                    reconstruction_method = "new")
#' }
#'
#' @export
convert_old_to_new_format <- function(old_results, sample_data) {
  
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("Package 'dplyr' is required for conversion")
  }
  
  library(dplyr)
  
  # Extract original data
  pip_indices <- sample_data$PIPData
  prices <- sample_data$TSData$PRICE
  
  # Handle different input formats
  if (is.list(old_results) && !is.data.frame(old_results)) {
    # Convert list format to data frame
    if (length(old_results) == 0) {
      return(data.frame())
    }
    
    # Assume old_results is a list of data frames (one per pattern)
    old_df <- bind_rows(old_results)
  } else if (is.data.frame(old_results)) {
    old_df <- old_results
  } else {
    stop("old_results must be a data frame or list of data frames")
  }
  
  if (nrow(old_df) == 0) {
    return(data.frame())
  }
  
  # Initialize output vectors
  new_PIPlvl <- numeric(nrow(old_df))
  new_firstIndexinPrePro <- numeric(nrow(old_df))
  
  cat("Converting", nrow(old_df), "patterns from old to new format...\n")
  
  # Process each pattern
  for (i in 1:nrow(old_df)) {
    
    tryCatch({
      # Extract old algorithm values
      old_pip_level <- old_df$PIPlvl[i]
      old_first_idx <- old_df$firstIndexinPrePro[i]
      
      if (is.na(old_pip_level) || is.na(old_first_idx)) {
        cat("Pattern", i, ": Missing PIPlvl or firstIndexinPrePro, skipping\n")
        new_PIPlvl[i] <- NA
        new_firstIndexinPrePro[i] <- NA
        next
      }
      
      # Step 1: Reconstruct the old algorithm's process
      # Get PIPlvl + 1 PIPs from original data
      temp_pips <- pip_indices[1:(old_pip_level + 1)]
      
      # Sort them chronologically
      temp_pips_sorted <- sort(temp_pips)
      
      # Apply FindTurningPoints filtering
      if (exists("FindTurningPoints")) {
        turning_points <- FindTurningPoints(prices[temp_pips_sorted])
        filtered_pips <- temp_pips_sorted[turning_points]
      } else {
        # Fallback: simple turning point detection
        pip_prices <- prices[temp_pips_sorted]
        turning_indices <- c(1)  # Always include first point
        
        for (j in 2:(length(pip_prices) - 1)) {
          prev_price <- pip_prices[j - 1]
          curr_price <- pip_prices[j]
          next_price <- pip_prices[j + 1]
          
          # Check if it's a local maximum or minimum
          if ((curr_price > prev_price && curr_price > next_price) ||
              (curr_price < prev_price && curr_price < next_price)) {
            turning_indices <- c(turning_indices, j)
          }
        }
        
        turning_indices <- c(turning_indices, length(pip_prices))  # Always include last point
        filtered_pips <- temp_pips_sorted[turning_indices]
      }
      
      # Get the 6 pattern points from old algorithm
      if (old_first_idx + 5 > length(filtered_pips)) {
        cat("Pattern", i, ": Not enough turning points, skipping\n")
        new_PIPlvl[i] <- NA
        new_firstIndexinPrePro[i] <- NA
        next
      }
      
      pattern_points <- filtered_pips[old_first_idx:(old_first_idx + 5)]
      
      # Step 2: Find new algorithm parameters that produce same pattern points
      # We need to find new_PIPlvl and new_first_idx such that:
      # sort(pip_indices[1:new_PIPlvl])[new_first_idx:(new_first_idx + 5)] == pattern_points
      
      # Find minimum PIPlvl needed to include all pattern points
      max_pattern_point <- max(pattern_points)
      min_new_pip_level <- which(pip_indices == max_pattern_point)[1]
      
      if (is.na(min_new_pip_level)) {
        cat("Pattern", i, ": Cannot find pattern points in PIP data, skipping\n")
        new_PIPlvl[i] <- NA
        new_firstIndexinPrePro[i] <- NA
        next
      }
      
      # Try different PIPlvl values starting from minimum needed
      found_solution <- FALSE
      
      for (test_pip_level in min_new_pip_level:length(pip_indices)) {
        # Get sorted PIPs for this level
        test_pips <- sort(pip_indices[1:test_pip_level])
        
        # Find where our pattern points start in this sorted array
        first_pattern_point <- pattern_points[1]
        possible_starts <- which(test_pips == first_pattern_point)
        
        for (start_idx in possible_starts) {
          # Check if we can get all 6 pattern points
          if (start_idx + 5 <= length(test_pips)) {
            test_pattern <- test_pips[start_idx:(start_idx + 5)]
            
            if (identical(test_pattern, pattern_points)) {
              # Found solution!
              new_PIPlvl[i] <- test_pip_level
              new_firstIndexinPrePro[i] <- start_idx
              found_solution <- TRUE
              break
            }
          }
        }
        
        if (found_solution) break
      }
      
      if (!found_solution) {
        cat("Pattern", i, ": Could not find equivalent new algorithm parameters\n")
        new_PIPlvl[i] <- NA
        new_firstIndexinPrePro[i] <- NA
      } else {
        cat("Pattern", i, ": Converted PIPlvl", old_pip_level, "->", new_PIPlvl[i], 
            ", firstIdx", old_first_idx, "->", new_firstIndexinPrePro[i], "\n")
      }
      
    }, error = function(e) {
      cat("Pattern", i, ": Error during conversion:", e$message, "\n")
      new_PIPlvl[i] <- NA
      new_firstIndexinPrePro[i] <- NA
    })
  }
  
  # Create converted data frame
  converted_df <- old_df
  converted_df$PIPlvl <- new_PIPlvl
  converted_df$firstIndexinPrePro <- new_firstIndexinPrePro
  
  # Add conversion metadata
  converted_df$conversion_method <- "old_to_new"
  converted_df$original_PIPlvl <- old_df$PIPlvl
  converted_df$original_firstIndexinPrePro <- old_df$firstIndexinPrePro
  
  # Summary statistics
  successful_conversions <- sum(!is.na(new_PIPlvl))
  cat("\nConversion Summary:\n")
  cat("Total patterns:", nrow(old_df), "\n")
  cat("Successful conversions:", successful_conversions, "\n")
  cat("Failed conversions:", nrow(old_df) - successful_conversions, "\n")
  
  if (successful_conversions > 0) {
    cat("PIPlvl changes: mean =", round(mean(new_PIPlvl - old_df$PIPlvl, na.rm = TRUE), 2), "\n")
    cat("firstIndexinPrePro changes: mean =", round(mean(new_firstIndexinPrePro - old_df$firstIndexinPrePro, na.rm = TRUE), 2), "\n")
  }
  
  return(converted_df)
}


#' Convert New Algorithm Results to Old Algorithm Format
#'
#' @description Converts pattern detection results from new algorithm (twoRuns)
#'              to old algorithm format by simulating turning points filtering.
#'
#' @param new_results Results from new algorithm (twoRuns output)
#' @param sample_data Original sample data with TSData and PIPData
#'
#' @return Data frame with converted results matching old algorithm format
#'
#' @export
convert_new_to_old_format <- function(new_results, sample_data) {
  
  # Extract original data
  pip_indices <- sample_data$PIPData
  prices <- sample_data$TSData$PRICE
  
  # Handle different input formats
  if (is.list(new_results) && !is.data.frame(new_results)) {
    # Convert list format to data frame
    new_df <- data.frame(
      PatternName = new_results$patternInfo.PatternName,
      validPattern = new_results$patternInfo.validPattern,
      firstIndexinPrePro = new_results$patternInfo.firstIndexinPrePro,
      firstIndexinOriginal = new_results$patternInfo.firstIndexinOriginal,
      breakoutIndexinOrig = new_results$patternInfo.breakoutIndexinOrig,
      PIPlvl = new_results$PIPlvl
    )
  } else {
    new_df <- new_results
  }
  
  if (nrow(new_df) == 0) {
    return(data.frame())
  }
  
  # Initialize output vectors
  old_PIPlvl <- numeric(nrow(new_df))
  old_firstIndexinPrePro <- numeric(nrow(new_df))
  
  cat("Converting", nrow(new_df), "patterns from new to old format...\n")
  
  # Process each pattern
  for (i in 1:nrow(new_df)) {
    
    tryCatch({
      # Extract new algorithm values
      new_pip_level <- new_df$PIPlvl[i]
      new_first_idx <- new_df$firstIndexinPrePro[i]
      
      if (is.na(new_pip_level) || is.na(new_first_idx)) {
        old_PIPlvl[i] <- NA
        old_firstIndexinPrePro[i] <- NA
        next
      }
      
      # Get the pattern points from new algorithm
      new_pips <- sort(pip_indices[1:new_pip_level])
      pattern_points <- new_pips[new_first_idx:(new_first_idx + 5)]
      
      # Find old algorithm parameters that would produce same pattern points
      # We need PIPlvl + 1 PIPs that, after turning point filtering, 
      # contain our pattern points at the right positions
      
      # Start with a reasonable estimate
      test_old_pip_level <- new_pip_level
      found_solution <- FALSE
      
      # Try different old PIPlvl values
      for (test_level in (test_old_pip_level - 10):(test_old_pip_level + 50)) {
        if (test_level < 6 || test_level >= length(pip_indices)) next
        
        # Simulate old algorithm process
        temp_pips <- pip_indices[1:(test_level + 1)]
        temp_pips_sorted <- sort(temp_pips)
        
        # Apply turning points filtering
        if (exists("FindTurningPoints")) {
          turning_points <- FindTurningPoints(prices[temp_pips_sorted])
          filtered_pips <- temp_pips_sorted[turning_points]
        } else {
          # Simple turning point detection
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
        
        # Find where our pattern points would be in filtered array
        first_pattern_point <- pattern_points[1]
        possible_starts <- which(filtered_pips == first_pattern_point)
        
        for (start_idx in possible_starts) {
          if (start_idx + 5 <= length(filtered_pips)) {
            test_pattern <- filtered_pips[start_idx:(start_idx + 5)]
            
            if (identical(test_pattern, pattern_points)) {
              old_PIPlvl[i] <- test_level
              old_firstIndexinPrePro[i] <- start_idx
              found_solution <- TRUE
              break
            }
          }
        }
        
        if (found_solution) break
      }
      
      if (!found_solution) {
        old_PIPlvl[i] <- NA
        old_firstIndexinPrePro[i] <- NA
      }
      
    }, error = function(e) {
      old_PIPlvl[i] <- NA
      old_firstIndexinPrePro[i] <- NA
    })
  }
  
  # Create converted data frame
  converted_df <- new_df
  converted_df$PIPlvl <- old_PIPlvl
  converted_df$firstIndexinPrePro <- old_firstIndexinPrePro
  
  # Add conversion metadata
  converted_df$conversion_method <- "new_to_old"
  converted_df$original_PIPlvl <- new_df$PIPlvl
  converted_df$original_firstIndexinPrePro <- new_df$firstIndexinPrePro
  
  return(converted_df)
} 