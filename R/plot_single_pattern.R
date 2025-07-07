#' Plot Single Pattern
#'
#' @description Plots a single Head & Shoulders pattern showing the time series,
#'              pattern points, neckline, and breakout (if valid).
#'
#' @param sample_data List containing TSData (DATE, PRICE) and PIPData
#' @param pattern_results Results from pattern detection (data frame format)
#' @param pattern_index Index of pattern to plot (1-based). If NULL, picks random pattern.
#' @param window_size Number of points to show before/after pattern (default: 20)
#' @param reconstruction_method Method for PIP reconstruction: "auto", "old", or "new".
#'        "auto" tries to detect based on data characteristics.
#'        "old" uses FindTurningPoints filtering (for helpPatternRex results).
#'        "new" uses direct PIP indexing (for twoRuns results).
#'
#' @return ggplot2 object
#'
#' @examples
#' \dontrun{
#' library(ChartPatterns)
#' data(sample_data)
#' 
#' # New algorithm
#' new_results <- twoRuns(sample_data)
#' plot_single_pattern(sample_data, new_results, pattern_index = 1)
#' 
#' # Old algorithm
#' old_results <- helpPatternRex(sample_data, fastFind)
#' plot_single_pattern(sample_data, old_results, pattern_index = 1, reconstruction_method = "old")
#' 
#' # Random pattern
#' plot_single_pattern(sample_data, results)
#' }
#'
#' @export
plot_single_pattern <- function(sample_data, 
                               pattern_results, 
                               pattern_index = NULL,
                               window_size = 20,
                               reconstruction_method = "auto") {
  
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required for plotting")
  }
  
  library(ggplot2)
  
  # Extract time series data
  ts_data <- sample_data$TSData
  dates <- ts_data$DATE
  prices <- ts_data$PRICE
  pip_indices <- sample_data$PIPData
  
  # Handle different result formats and column names
  if (is.data.frame(pattern_results)) {
    # Direct data frame format - handle different column naming conventions
    df_results <- pattern_results
    
    # Map column names to standard names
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
        # Create missing column with appropriate default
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
  
  # Check if we have patterns
  if (nrow(df_results) == 0) {
    stop("No patterns found in results")
  }
  
  # Select pattern index
  if (is.null(pattern_index)) {
    pattern_index <- sample(1:nrow(df_results), 1)
    cat("Randomly selected pattern index:", pattern_index, "\n")
  } else {
    if (pattern_index < 1 || pattern_index > nrow(df_results)) {
      stop("pattern_index out of range (1 to ", nrow(df_results), ")")
    }
  }
  
  # Extract pattern information with safe handling of missing values
  pattern <- df_results[pattern_index, ]
  pattern_name <- if (is.na(pattern$PatternName)) "Unknown" else pattern$PatternName
  is_valid <- if (is.na(pattern$validPattern)) FALSE else pattern$validPattern
  pip_level <- pattern$PIPlvl
  first_pip_idx <- pattern$firstIndexinPrePro
  breakout_idx <- pattern$breakoutIndexinOrig
  
  cat("\n=== PLOTTING PATTERN #", pattern_index, " ===\n")
  cat("Pattern Type:", pattern_name, "\n")
  cat("Valid:", is_valid, "\n")
  cat("PIP Level:", pip_level, "\n")
  cat("First PIP Index:", first_pip_idx, "\n")
  if (!is.na(breakout_idx) && breakout_idx > 0) {
    cat("Breakout Index:", breakout_idx, "\n")
  } else {
    cat("No breakout (invalid pattern)\n")
  }
  
  # Reconstruct pattern points using PIPlvl and firstIndexinPrePro
  if (is.na(pip_level) || is.na(first_pip_idx)) {
    stop("Missing PIPlvl or firstIndexinPrePro information")
  }
  
  # Determine which reconstruction method to use
  # Old algorithm: uses FindTurningPoints filtering
  # New algorithm: uses direct PIP indexing
  
  if (reconstruction_method == "old") {
    use_turning_points <- TRUE
    cat("Using old algorithm reconstruction (forced by parameter)\n")
  } else if (reconstruction_method == "new") {
    use_turning_points <- FALSE
    cat("Using new algorithm reconstruction (forced by parameter)\n")
  } else {
    # Auto-detection
    use_turning_points <- FALSE
    
    # Check if we have access to FindTurningPoints function (indicates old algorithm)
    if (exists("FindTurningPoints", envir = .GlobalEnv) || 
        exists("FindTurningPoints", envir = parent.frame()) ||
        "FindTurningPoints" %in% ls(envir = globalenv())) {
      
      # Additional heuristic: old algorithm often has higher PIPlvl values
      # and firstIndexinPrePro values that seem to reference filtered arrays
      if (pip_level > 100 || first_pip_idx < 10) {
        use_turning_points <- TRUE
        cat("Auto-detected old algorithm - using turning points reconstruction\n")
      }
    }
    
    if (!use_turning_points) {
      cat("Auto-detected new algorithm - using direct PIP indexing\n")
    }
  }
  
  if (use_turning_points) {
    # OLD ALGORITHM RECONSTRUCTION
    cat("Using old algorithm reconstruction (with turning points filtering)\n")
    
    # Step 1: Get PIPlvl + 1 PIPs from original data
    temp_pips <- pip_indices[1:(pip_level + 1)]
    
    # Step 2: Sort them chronologically
    temp_pips_sorted <- sort(temp_pips)
    
    # Step 3: Apply FindTurningPoints to filter out non-turning points
    if (exists("FindTurningPoints")) {
      turning_points <- FindTurningPoints(prices[temp_pips_sorted])
      filtered_pips <- temp_pips_sorted[turning_points]
    } else {
      # Fallback: implement simple turning point detection
      cat("FindTurningPoints not available, using simple turning point detection\n")
      pip_prices <- prices[temp_pips_sorted]
      turning_indices <- c(1)  # Always include first point
      
      for (i in 2:(length(pip_prices) - 1)) {
        prev_price <- pip_prices[i - 1]
        curr_price <- pip_prices[i]
        next_price <- pip_prices[i + 1]
        
        # Check if it's a local maximum or minimum
        if ((curr_price > prev_price && curr_price > next_price) ||
            (curr_price < prev_price && curr_price < next_price)) {
          turning_indices <- c(turning_indices, i)
        }
      }
      
      turning_indices <- c(turning_indices, length(pip_prices))  # Always include last point
      filtered_pips <- temp_pips_sorted[turning_indices]
    }
    
    # Step 4: Use firstIndexinPrePro as index into filtered turning points
    if (first_pip_idx + 5 > length(filtered_pips)) {
      stop("Not enough turning points for pattern reconstruction (need ", first_pip_idx + 5, 
           " but only have ", length(filtered_pips), ")")
    }
    
    pattern_pip_indices <- filtered_pips[first_pip_idx:(first_pip_idx + 5)]
    
  } else {
    # NEW ALGORITHM RECONSTRUCTION
    cat("Using new algorithm reconstruction (direct PIP indexing)\n")
    
    # Step 1: Get PIPlvl PIPs from original data
    pip_subset <- pip_indices[1:pip_level]
    
    # Step 2: Sort them chronologically
    pip_subset_sorted <- sort(pip_subset)
    
    # Step 3: Use firstIndexinPrePro as direct index into sorted PIPs
    if (first_pip_idx + 5 > length(pip_subset_sorted)) {
      stop("Not enough PIPs for pattern reconstruction (need ", first_pip_idx + 5, 
           " but only have ", length(pip_subset_sorted), ")")
    }
    
    pattern_pip_indices <- pip_subset_sorted[first_pip_idx:(first_pip_idx + 5)]
  }
  
  # Create pattern points data frame
  pattern_points <- data.frame(
    Index = pattern_pip_indices,
    Date = dates[pattern_pip_indices],
    Price = prices[pattern_pip_indices],
    Point = c("Pre-point", "L.Shoulder", "L.Trough", "Head", "R.Trough", "R.Shoulder"),
    PointNum = 1:6
  )
  
  cat("Pattern Points:\n")
  for (i in 1:6) {
    cat(sprintf("  %d. %s: Index %d, Price %.2f\n", 
                i, pattern_points$Point[i], 
                pattern_points$Index[i], pattern_points$Price[i]))
  }
  
  # Determine plot window
  start_idx <- max(1, min(pattern_pip_indices) - window_size)
  
  # For invalid patterns without breakout, plot until last pattern PIP + window
  if (is.na(breakout_idx) || breakout_idx <= 0 || !is_valid) {
    end_idx <- min(length(dates), max(pattern_pip_indices) + window_size)
    cat("No breakout - plotting until last pattern PIP + window\n")
  } else {
    # For valid patterns, extend to breakout + window
    end_idx <- min(length(dates), breakout_idx + window_size)
  }
  
  # Create plot data
  plot_data <- data.frame(
    Index = start_idx:end_idx,
    Date = dates[start_idx:end_idx],
    Price = prices[start_idx:end_idx]
  )
  
  # Create base plot
  status_text <- if (is_valid) "VALID" else "INVALID"
  p <- ggplot(plot_data, aes(x = Index, y = Price)) +
    geom_line(color = "black", size = 0.6, alpha = 0.7) +
    theme_minimal() +
    labs(
      title = paste("Pattern", pattern_index, ":", pattern_name, "-", status_text),
      subtitle = paste("PIP Level:", pip_level, "| First PIP Index:", first_pip_idx),
      x = "Index",
      y = "Price"
    ) +
    theme(
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 12)
    )
  
  # Add pattern points with different colors for valid/invalid
  point_color <- if (is_valid) "red" else "orange"
  line_color <- if (is_valid) "red" else "orange"
  
  p <- p + 
    geom_point(data = pattern_points, aes(x = Index, y = Price), 
               color = point_color, size = 4, alpha = 0.8) +
    geom_line(data = pattern_points, aes(x = Index, y = Price), 
              color = line_color, size = 1.2, alpha = 0.8) +
    geom_text(data = pattern_points, aes(x = Index, y = Price, label = PointNum), 
              vjust = -1.2, hjust = 0.5, color = point_color, size = 3, fontface = "bold")
  
  # Calculate and add neckline (connects L.Trough and R.Trough - points 3 and 5)
  l_trough <- pattern_points[3, ]  # L.Trough
  r_trough <- pattern_points[5, ]  # R.Trough
  
  # Calculate neckline slope and intercept
  slope <- (r_trough$Price - l_trough$Price) / (r_trough$Index - l_trough$Index)
  intercept <- l_trough$Price - slope * l_trough$Index
  
  # Extend neckline across the plot window
  neckline_start <- max(start_idx, l_trough$Index - 10)
  neckline_end <- min(end_idx, r_trough$Index + 20)
  
  neckline_data <- data.frame(
    Index = c(neckline_start, neckline_end),
    Price = c(slope * neckline_start + intercept, slope * neckline_end + intercept)
  )
  
  # Add neckline
  neckline_color <- if (is_valid) "blue" else "lightblue"
  p <- p + 
    geom_line(data = neckline_data, aes(x = Index, y = Price), 
              color = neckline_color, size = 1.2, linetype = "dashed", alpha = 0.8) +
    annotate("text", x = mean(neckline_data$Index), y = mean(neckline_data$Price), 
             label = "Neckline", color = neckline_color, size = 3, fontface = "bold", vjust = -0.5)
  
  # Add breakout point only if valid and breakout exists
  if (!is.na(breakout_idx) && breakout_idx > 0 && is_valid) {
    breakout_data <- data.frame(
      Index = breakout_idx,
      Price = prices[breakout_idx]
    )
    
    p <- p + 
      geom_point(data = breakout_data, aes(x = Index, y = Price), 
                 color = "green", size = 6, shape = 17, alpha = 0.9) +
      geom_text(data = breakout_data, aes(x = Index, y = Price), 
                label = "BREAKOUT", vjust = -1.5, hjust = 0.5,
                color = "green", size = 3, fontface = "bold")
    
    cat("Breakout at Index:", breakout_idx, "Price:", prices[breakout_idx], "\n")
  }
  
  # Add pattern validation info
  if (pattern_name %in% c("SHS", "iSHS")) {
    # Extract pattern point prices for validation
    y0 <- pattern_points$Price[1]  # Pre-point
    y1 <- pattern_points$Price[2]  # L.Shoulder
    y2 <- pattern_points$Price[3]  # L.Trough
    y3 <- pattern_points$Price[4]  # Head
    y4 <- pattern_points$Price[5]  # R.Trough
    y5 <- pattern_points$Price[6]  # R.Shoulder
    
    # Calculate neckline values at pattern points
    neck0 <- slope * pattern_points$Index[1] + intercept
    neck1 <- slope * pattern_points$Index[2] + intercept
    neck5 <- slope * pattern_points$Index[6] + intercept
    
    # Add validation annotation
    validation_text <- if (pattern_name == "SHS") {
      paste0("SHS Validation:\n",
             "Pre < L.Shoulder: ", round(y0, 2), " < ", round(y1, 2), " = ", (y0 < y1), "\n",
             "L.Shoulder < Head: ", round(y1, 2), " < ", round(y3, 2), " = ", (y1 < y3), "\n",
             "R.Shoulder < Head: ", round(y5, 2), " < ", round(y3, 2), " = ", (y5 < y3), "\n",
             "Shoulders > Neckline: ", round(y1, 2), " > ", round(neck1, 2), " & ", 
             round(y5, 2), " > ", round(neck5, 2))
    } else {
      paste0("iSHS Validation:\n",
             "Pre > L.Shoulder: ", round(y0, 2), " > ", round(y1, 2), " = ", (y0 > y1), "\n",
             "L.Shoulder > Head: ", round(y1, 2), " > ", round(y3, 2), " = ", (y1 > y3), "\n",
             "R.Shoulder > Head: ", round(y5, 2), " > ", round(y3, 2), " = ", (y5 > y3), "\n",
             "Shoulders < Neckline: ", round(y1, 2), " < ", round(neck1, 2), " & ", 
             round(y5, 2), " < ", round(neck5, 2))
    }
    
    validation_color <- if (is_valid) "darkgray" else "red"
    p <- p + 
      annotate("text", x = Inf, y = Inf, label = validation_text,
               hjust = 1, vjust = 1, size = 2.5, color = validation_color,
               fontface = "plain")
  }
  
  cat("=== PLOT COMPLETE ===\n")
  
  return(p)
}


#' Quick Pattern Plot
#'
#' @description Convenience function to quickly plot a pattern using sample data
#'
#' @param pattern_index Index of pattern to plot (NULL for random)
#' @param algorithm Algorithm to use ("new" for twoRuns, "old" for helpPatternRex)
#' @param reconstruction_method Method for PIP reconstruction ("auto", "old", or "new")
#'
#' @return ggplot2 object
#'
#' @examples
#' \dontrun{
#' quick_plot(1)                    # Plot pattern 1 with new algorithm
#' quick_plot()                     # Plot random pattern
#' quick_plot(5, "old", "old")      # Plot pattern 5 with old algorithm and old reconstruction
#' }
#'
#' @export
quick_plot <- function(pattern_index = NULL, algorithm = "new", reconstruction_method = "auto") {
  
  # Load sample data
  data(sample_data, envir = environment())
  
  # Generate results
  if (algorithm == "new") {
    cat("Running twoRuns algorithm...\n")
    results <- twoRuns(sample_data)
    # Auto-set reconstruction method if not specified
    if (reconstruction_method == "auto") {
      reconstruction_method <- "new"
    }
  } else if (algorithm == "old") {
    cat("Running helpPatternRex algorithm...\n")
    results <- helpPatternRex(sample_data, fastFind)
    # Auto-set reconstruction method if not specified
    if (reconstruction_method == "auto") {
      reconstruction_method <- "old"
    }
    # Convert to data frame format if needed
    if (is.list(results) && !is.data.frame(results)) {
      # Handle old format conversion here if needed
      stop("Old algorithm format conversion not implemented yet")
    }
  } else {
    stop("Algorithm must be 'new' or 'old'")
  }
  
  # Create plot
  plot_single_pattern(sample_data, results, pattern_index, reconstruction_method = reconstruction_method)
} 