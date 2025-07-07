#' @name plotPatterns
#' @title Plot Detected SHS and iSHS Patterns
#' @description Creates comprehensive visualizations of detected Head and Shoulders patterns,
#'              showing the original time series, PIPs, pattern structure, neckline, and breakouts.
#' @param dataList List containing TSData (DATE, PRICE) and PIPData (pivot indices)
#' @param patternResults Results from pattern detection functions (e.g., twoRuns, FastFindII)
#' @param pattern_index Index of specific pattern to plot (optional, plots all if NULL)
#' @param show_all_pips Logical, whether to show all PIPs or only pattern-related ones
#' @param title_prefix Character string to prefix plot titles
#' @return ggplot2 object or list of ggplot2 objects
#' @examples
#' # Assuming you have dataList and results from twoRuns()
#' # plotPatterns(dataList, results)
#' # plotPatterns(dataList, results, pattern_index = 1)
#' @export
plotPatterns <- function(dataList, patternResults, pattern_index = NULL, 
                        show_all_pips = TRUE, title_prefix = "") {
  
  # Load required packages
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("ggplot2 package is required for plotting")
  }
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("dplyr package is required for plotting")
  }
  
  library(ggplot2)
  library(dplyr)
  
  # Extract data
  ts_data <- dataList$TSData
  dates <- ts_data$DATE
  prices <- ts_data$PRICE
  pip_indices <- dataList$PIPData  # 1-based R indices
  
  # Convert to data frame for ggplot
  df <- data.frame(
    Index = 1:length(dates),
    Date = dates,
    Price = prices
  )
  
  # Extract pattern information
  pattern_names <- patternResults$patternInfo.PatternName
  valid_patterns <- patternResults$patternInfo.validPattern
  first_indices <- patternResults$patternInfo.firstIndexinOriginal
  breakout_indices <- patternResults$patternInfo.breakoutIndexinOrig
  pip_levels <- patternResults$PIPlvl
  first_pip_indices <- patternResults$patternInfo.firstIndexinPrePro  # Position in PIP array
  
  # Debug: Check if firstIndexinPrePro field exists
  cat("DEBUG: Available fields in patternResults:\n")
  cat(paste(names(patternResults), collapse = ", "), "\n")
  cat("DEBUG: first_pip_indices type:", class(first_pip_indices), "\n")
  cat("DEBUG: first_pip_indices length:", length(first_pip_indices), "\n")
  if (length(first_pip_indices) > 0) {
    cat("DEBUG: first_pip_indices[1:5]:", first_pip_indices[1:min(5, length(first_pip_indices))], "\n")
  }
  
  # If no patterns found, just plot the time series
  if (length(pattern_names) == 0) {
    p <- ggplot(df, aes(x = Index, y = Price)) +
      geom_line(color = "black", size = 0.5) +
      labs(title = paste0(title_prefix, "Time Series (No Patterns Detected)"),
           x = "Time Index", y = "Price") +
      theme_minimal()
    
    if (show_all_pips) {
      pip_df <- data.frame(
        Index = pip_indices,
        Price = prices[pip_indices]
      )
      p <- p + geom_point(data = pip_df, aes(x = Index, y = Price), 
                         color = "blue", size = 2, alpha = 0.7)
    }
    
    return(p)
  }
  
  # Determine which patterns to plot
  if (is.null(pattern_index)) {
    patterns_to_plot <- 1:length(pattern_names)
  } else {
    if (pattern_index < 1 || pattern_index > length(pattern_names)) {
      stop("pattern_index out of range")
    }
    patterns_to_plot <- pattern_index
  }
  
  # Function to create a single pattern plot
  create_pattern_plot <- function(idx) {
    pattern_name <- pattern_names[idx]
    is_valid <- valid_patterns[idx]
    first_idx <- first_indices[idx]
    breakout_idx <- breakout_indices[idx]
    pip_level <- pip_levels[idx]
    first_pip_idx <- first_pip_indices[idx]  # Position in PIP array where pattern starts
    
    # =================================================================
    # DEBUG OUTPUT: PATTERN PLOTTING DETAILS
    # =================================================================
    
    cat("\n=== PLOTTING PATTERN #", idx, " ===\n")
    cat("Pattern Type:", pattern_name, "\n")
    cat("Validity:", if (is_valid) "VALID" else "INVALID", "\n")
    cat("PIP Level:", pip_level, "\n")
    cat("First Index in Original:", first_idx, "\n")
    cat("First Index in PIP Array:", first_pip_idx, "\n")
    cat("DEBUG: first_pip_idx value:", first_pip_idx, "\n")
    cat("DEBUG: is.na(first_pip_idx):", is.na(first_pip_idx), "\n")
    cat("DEBUG: length(pip_indices):", length(pip_indices), "\n")
    if (!is.na(first_pip_idx)) {
      cat("DEBUG: first_pip_idx + 5 =", first_pip_idx + 5, "\n")
      cat("DEBUG: Condition check: first_pip_idx >= 1 =", first_pip_idx >= 1, "\n")
      cat("DEBUG: Condition check: first_pip_idx + 5 <= length(pip_indices) =", first_pip_idx + 5 <= length(pip_indices), "\n")
    }
    if (!is.na(breakout_idx) && breakout_idx > 0) {
      cat("Breakout Index:", breakout_idx, "\n")
    } else {
      cat("Breakout Index: None\n")
    }
    
    # Base plot
    p <- ggplot(df, aes(x = Index, y = Price)) +
      geom_line(color = "gray60", size = 0.5, alpha = 0.7) +
      theme_minimal() +
      labs(x = "Time Index", y = "Price")
    
    # Add all PIPs if requested
    if (show_all_pips) {
      pip_df <- data.frame(
        Index = pip_indices,
        Price = prices[pip_indices]
      )
      p <- p + geom_point(data = pip_df, aes(x = Index, y = Price), 
                         color = "lightblue", size = 1.5, alpha = 0.5)
    }
    
    # Reconstruct pattern points using the correct PIP array position
    if (first_pip_idx >= 1 && first_pip_idx + 5 <= length(pip_indices)) {
      # Get 6 consecutive PIPs starting from first_pip_idx position in PIP array
      pattern_pip_positions <- first_pip_idx:(first_pip_idx + 5)
      pattern_indices <- pip_indices[pattern_pip_positions]
      pattern_prices <- prices[pattern_indices]
      
      cat("\nPattern Points (Index, Time, Price):\n")
      point_names <- c("Pre-point", "L.Shoulder", "L.Trough", "Head", "R.Trough", "R.Shoulder")
      for (i in 1:6) {
        cat("  ", i, ". ", point_names[i], ": [", pattern_indices[i], ", ", 
            dates[pattern_indices[i]], ", ", pattern_prices[i], "]\n", sep = "")
      }
    } else {
      cat("WARNING: Cannot reconstruct pattern - first_pip_idx out of range\n")
      cat("first_pip_idx:", first_pip_idx, ", PIP array length:", length(pip_indices), "\n")
      # Fallback: just highlight the first index
      pattern_indices <- first_idx
      pattern_prices <- prices[first_idx]
    }
    
    # Create pattern data frame
    if (length(pattern_indices) == 6) {
      pattern_df <- data.frame(
        Index = pattern_indices,
        Price = pattern_prices,
        Point = c("Pre-point", "L.Shoulder", "L.Trough", "Head", "R.Trough", "R.Shoulder"),
        PointNum = 1:6
      )
      
      # Add pattern structure
      p <- p + 
        geom_point(data = pattern_df, aes(x = Index, y = Price), 
                   color = "red", size = 3) +
        geom_line(data = pattern_df, aes(x = Index, y = Price), 
                  color = "red", size = 1, alpha = 0.8) +
        geom_text(data = pattern_df, aes(x = Index, y = Price, label = PointNum), 
                  vjust = -0.8, hjust = 0.5, color = "red", size = 3, fontface = "bold")
      
      # Calculate and add neckline (connects troughs: points 3 and 5)
      trough1_idx <- pattern_indices[3]  # L.Trough
      trough2_idx <- pattern_indices[5]  # R.Trough
      trough1_price <- pattern_prices[3]
      trough2_price <- pattern_prices[5]
      
      cat("\nNeckline Details:\n")
      cat("  Connects points 3 and 5 (troughs/peaks)\n")
      cat("  Point 3: [", dates[trough1_idx], ", ", trough1_price, "]\n", sep = "")
      cat("  Point 5: [", dates[trough2_idx], ", ", trough2_price, "]\n", sep = "")
      
      # Calculate neckline equation
      if (trough2_idx != trough1_idx) {
        slope <- (trough2_price - trough1_price) / (trough2_idx - trough1_idx)
        intercept <- trough1_price - slope * trough1_idx
        
        cat("  Slope:", slope, "\n")
        cat("  Y-Intercept:", intercept, "\n")
        cat("  Equation: Price = ", slope, " * Index + ", intercept, "\n", sep = "")
        
        # Calculate neckline values at key points for pattern validation
        neck0 <- slope * pattern_indices[1] + intercept  # neckline at pre-point
        neck1 <- slope * pattern_indices[2] + intercept  # neckline at left shoulder
        neck5 <- slope * pattern_indices[6] + intercept  # neckline at right shoulder
        
        cat("\nNeckline Values at Pattern Points:\n")
        cat("  At Pre-point (idx=", pattern_indices[1], "): ", neck0, "\n", sep = "")
        cat("  At L.Shoulder (idx=", pattern_indices[2], "): ", neck1, "\n", sep = "")
        cat("  At R.Shoulder (idx=", pattern_indices[6], "): ", neck5, "\n", sep = "")
        
        # Extract price values for validation output
        y0 <- pattern_prices[1]; y1 <- pattern_prices[2]; y2 <- pattern_prices[3]
        y3 <- pattern_prices[4]; y4 <- pattern_prices[5]; y5 <- pattern_prices[6]
        
        # Pattern validation output (same as C++ code)
        if (pattern_name == "SHS") {
          cat("\nSHS Pattern Validation:\n")
          cat("  Pre-point < L.Shoulder: ", y0, " < ", y1, " = ", (y0 < y1), "\n", sep = "")
          cat("  Pre-point < L.Trough: ", y0, " < ", y2, " = ", (y0 < y2), "\n", sep = "")
          cat("  L.Shoulder < Head: ", y1, " < ", y3, " = ", (y1 < y3), "\n", sep = "")
          cat("  R.Shoulder < Head: ", y5, " < ", y3, " = ", (y5 < y3), "\n", sep = "")
          cat("  R.Shoulder > Neckline: ", y5, " > ", neck5, " = ", (y5 > neck5), "\n", sep = "")
          cat("  L.Shoulder > Neckline: ", y1, " > ", neck1, " = ", (y1 > neck1), "\n", sep = "")
          cat("  Pre-point < Neckline: ", y0, " < ", neck0, " = ", (y0 < neck0), "\n", sep = "")
        } else if (pattern_name == "iSHS") {
          cat("\niSHS Pattern Validation:\n")
          cat("  Pre-point > L.Shoulder: ", y0, " > ", y1, " = ", (y0 > y1), "\n", sep = "")
          cat("  Pre-point > L.Peak: ", y0, " > ", y2, " = ", (y0 > y2), "\n", sep = "")
          cat("  L.Shoulder > Head: ", y1, " > ", y3, " = ", (y1 > y3), "\n", sep = "")
          cat("  R.Shoulder > Head: ", y5, " > ", y3, " = ", (y5 > y3), "\n", sep = "")
          cat("  R.Shoulder < Neckline: ", y5, " < ", neck5, " = ", (y5 < neck5), "\n", sep = "")
          cat("  L.Shoulder < Neckline: ", y1, " < ", neck1, " = ", (y1 < neck1), "\n", sep = "")
          cat("  Pre-point > Neckline: ", y0, " > ", neck0, " = ", (y0 > neck0), "\n", sep = "")
        }
        
        # Extend neckline beyond pattern
        neckline_start <- max(1, trough1_idx - 10)
        neckline_end <- min(length(prices), trough2_idx + 20)
        
        neckline_df <- data.frame(
          Index = neckline_start:neckline_end
        )
        neckline_df$Price <- slope * neckline_df$Index + intercept
        
        p <- p + geom_line(data = neckline_df, aes(x = Index, y = Price), 
                          color = "blue", size = 1, linetype = "dashed", alpha = 0.8)
        
        cat("  Neckline extended from index ", neckline_start, " to ", neckline_end, "\n", sep = "")
      } else {
        cat("  WARNING: Trough indices are identical, cannot calculate slope\n")
      }
    } else {
      # Fallback for incomplete pattern data
      pattern_df <- data.frame(
        Index = pattern_indices,
        Price = pattern_prices
      )
      p <- p + geom_point(data = pattern_df, aes(x = Index, y = Price), 
                         color = "red", size = 3)
      cat("  Incomplete pattern - using fallback visualization\n")
    }
    
    # Add breakout point if valid
    if (is_valid && !is.na(breakout_idx) && breakout_idx > 0 && breakout_idx <= length(prices)) {
      breakout_df <- data.frame(
        Index = breakout_idx,
        Price = prices[breakout_idx]
      )
      p <- p + 
        geom_point(data = breakout_df, aes(x = Index, y = Price), 
                   color = "green", size = 4, shape = 17) +
        geom_text(data = breakout_df, aes(x = Index, y = Price), 
                  label = "BREAKOUT", vjust = -1.2, hjust = 0.5, 
                  color = "green", size = 3, fontface = "bold")
      
      cat("\nBreakout Details:\n")
      cat("  Breakout Index: ", breakout_idx, "\n", sep = "")
      cat("  Breakout Time: ", dates[breakout_idx], "\n", sep = "")
      cat("  Breakout Price: ", prices[breakout_idx], "\n", sep = "")
    } else {
      cat("\nBreakout Details: No valid breakout detected\n")
    }
    
    # Create title
    validity_text <- if (is_valid) "VALID" else "INVALID"
    breakout_text <- if (is_valid && !is.na(breakout_idx)) paste0(" (Breakout at ", breakout_idx, ")") else ""
    
    title <- paste0(title_prefix, pattern_name, " Pattern #", idx, " - ", validity_text, breakout_text)
    subtitle <- paste0("PIP Level: ", pip_level, " | First Index: ", first_idx)
    
    p <- p + labs(title = title, subtitle = subtitle)
    
    cat("\nPlot Title:", title, "\n")
    cat("Plot Subtitle:", subtitle, "\n")
    cat("=== END PATTERN #", idx, " PLOTTING ===\n")
    
    # Add legend
    legend_data <- data.frame(
      x = rep(Inf, 4),
      y = rep(Inf, 4),
      label = c("Time Series", "Pattern Points", "Neckline", "Breakout"),
      color = c("gray60", "red", "blue", "green")
    )
    
    return(p)
  }
  
  # Create plots
  if (length(patterns_to_plot) == 1) {
    return(create_pattern_plot(patterns_to_plot[1]))
  } else {
    plots <- lapply(patterns_to_plot, create_pattern_plot)
    names(plots) <- paste0("Pattern_", patterns_to_plot)
    return(plots)
  }
}

#' @name plotPatternsGrid
#' @title Plot Multiple Patterns in Grid Layout
#' @description Creates a grid layout of multiple pattern plots for easy comparison
#' @param dataList List containing TSData (DATE, PRICE) and PIPData (pivot indices)
#' @param patternResults Results from pattern detection functions
#' @param ncol Number of columns in the grid
#' @param max_patterns Maximum number of patterns to plot
#' @return Combined ggplot2 object
#' @export
plotPatternsGrid <- function(dataList, patternResults, ncol = 2, max_patterns = 6) {
  
  if (!requireNamespace("gridExtra", quietly = TRUE)) {
    stop("gridExtra package is required for grid plotting")
  }
  
  library(gridExtra)
  
  # Get individual plots
  n_patterns <- min(length(patternResults$patternInfo.PatternName), max_patterns)
  if (n_patterns == 0) {
    return(plotPatterns(dataList, patternResults))
  }
  
  plots <- plotPatterns(dataList, patternResults, pattern_index = 1:n_patterns, 
                       show_all_pips = FALSE, title_prefix = "")
  
  if (is.list(plots)) {
    do.call(grid.arrange, c(plots, ncol = ncol))
  } else {
    return(plots)
  }
}

#' @name plotPatternSummary
#' @title Create Summary Plot of All Patterns
#' @description Creates a single plot showing all detected patterns on the same time series
#' @param dataList List containing TSData (DATE, PRICE) and PIPData (pivot indices)
#' @param patternResults Results from pattern detection functions
#' @param show_invalid Logical, whether to show invalid patterns
#' @return ggplot2 object
#' @export
plotPatternSummary <- function(dataList, patternResults, show_invalid = TRUE) {
  
  library(ggplot2)
  library(dplyr)
  
  # Extract data
  ts_data <- dataList$TSData
  dates <- ts_data$DATE
  prices <- ts_data$PRICE
  pip_indices <- dataList$PIPData
  
  df <- data.frame(
    Index = 1:length(dates),
    Date = dates,
    Price = prices
  )
  
  # Base plot
  p <- ggplot(df, aes(x = Index, y = Price)) +
    geom_line(color = "black", size = 0.5) +
    theme_minimal() +
    labs(title = "Pattern Detection Summary", x = "Time Index", y = "Price")
  
  # Add PIPs
  pip_df <- data.frame(
    Index = pip_indices,
    Price = prices[pip_indices]
  )
  p <- p + geom_point(data = pip_df, aes(x = Index, y = Price), 
                     color = "lightblue", size = 1.5, alpha = 0.6)
  
  # Extract pattern information
  if (length(patternResults$patternInfo.PatternName) > 0) {
    pattern_names <- patternResults$patternInfo.PatternName
    valid_patterns <- patternResults$patternInfo.validPattern
    first_indices <- patternResults$patternInfo.firstIndexinOriginal
    breakout_indices <- patternResults$patternInfo.breakoutIndexinOrig
    
    # Add pattern regions and breakouts
    for (i in 1:length(pattern_names)) {
      if (!show_invalid && !valid_patterns[i]) next
      
      color <- if (valid_patterns[i]) "green" else "red"
      alpha <- if (valid_patterns[i]) 0.8 else 0.5
      
      # Mark pattern start
      pattern_df <- data.frame(
        Index = first_indices[i],
        Price = prices[first_indices[i]]
      )
      
      p <- p + geom_point(data = pattern_df, aes(x = Index, y = Price), 
                         color = color, size = 3, alpha = alpha)
      
      # Add breakout if valid
      if (valid_patterns[i] && !is.na(breakout_indices[i]) && breakout_indices[i] > 0) {
        breakout_df <- data.frame(
          Index = breakout_indices[i],
          Price = prices[breakout_indices[i]]
        )
        p <- p + geom_point(data = breakout_df, aes(x = Index, y = Price), 
                           color = "orange", size = 4, shape = 17)
      }
    }
    
    # Add summary statistics
    n_total <- length(pattern_names)
    n_valid <- sum(valid_patterns)
    n_shs <- sum(pattern_names == "SHS")
    n_ishs <- sum(pattern_names == "iSHS")
    
    subtitle <- paste0("Total: ", n_total, " | Valid: ", n_valid, 
                      " | SHS: ", n_shs, " | iSHS: ", n_ishs)
    p <- p + labs(subtitle = subtitle)
  }
  
  return(p)
} 