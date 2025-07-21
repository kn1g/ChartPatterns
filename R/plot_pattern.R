#' Plot Head and Shoulders Pattern
#' 
#' @param pattern_row A single row from FastFindII_chaosRegin output OR TwoRuns output
#' @param original_times Vector of original timestamps
#' @param original_prices Vector of original prices
#' @param title_prefix Optional title prefix
#' @export
plot_hs_pattern <- function(pattern_row, original_times, original_prices, title_prefix = "") {
  
  # Handle both List structure (FastFindII_chaosRegin) and DataFrame structure (TwoRuns)
  if ("patternInfo" %in% names(pattern_row)) {
    # List structure: extract from patternInfo sub-DataFrame
    pattern_info <- pattern_row$patternInfo
    pattern_name <- pattern_info$PatternName
    is_valid <- pattern_info$validPattern
    
    # Extract pattern points
    times <- c(pattern_info$timeStamp0,
               pattern_info$timeStamp1,
               pattern_info$timeStamp2,
               pattern_info$timeStamp3,
               pattern_info$timeStamp4,
               pattern_info$timeStamp5)
    
    prices <- c(pattern_info$priceStamp0,
                pattern_info$priceStamp1,
                pattern_info$priceStamp2,
                pattern_info$priceStamp3,
                pattern_info$priceStamp4,
                pattern_info$priceStamp5)
    
    # Get indices and other fields
    start_idx <- pattern_info$index0
    end_idx <- pattern_info$index5
    breakout_idx <- pattern_info$breakoutIndexinOrig
    breakout_time <- pattern_info$timeStampBreakOut
    breakout_price <- pattern_info$priceStampBreakOut
    neckline_slope <- pattern_info$necklineSlope
    neckline_intercept <- pattern_info$necklineIntercept
    
  } else {
    # Flattened DataFrame structure: use patternInfo. prefix
    pattern_name <- pattern_row$patternInfo.PatternName
    is_valid <- pattern_row$patternInfo.validPattern
    
    # Extract pattern points
    times <- c(pattern_row$patternInfo.timeStamp0,
               pattern_row$patternInfo.timeStamp1,
               pattern_row$patternInfo.timeStamp2,
               pattern_row$patternInfo.timeStamp3,
               pattern_row$patternInfo.timeStamp4,
               pattern_row$patternInfo.timeStamp5)
    
    prices <- c(pattern_row$patternInfo.priceStamp0,
                pattern_row$patternInfo.priceStamp1,
                pattern_row$patternInfo.priceStamp2,
                pattern_row$patternInfo.priceStamp3,
                pattern_row$patternInfo.priceStamp4,
                pattern_row$patternInfo.priceStamp5)
    
    # Get indices and other fields
    start_idx <- pattern_row$patternInfo.index0
    end_idx <- pattern_row$patternInfo.index5
    breakout_idx <- pattern_row$patternInfo.breakoutIndexinOrig
    breakout_time <- pattern_row$patternInfo.timeStampBreakOut
    breakout_price <- pattern_row$patternInfo.priceStampBreakOut
    neckline_slope <- pattern_row$patternInfo.necklineSlope
    neckline_intercept <- pattern_row$patternInfo.necklineIntercept
  }
  
  # Get indices for original data subset (from pattern start to end + some buffer)
  buffer <- 50
  plot_start <- max(1, start_idx - buffer)
  plot_end <- min(length(original_times), end_idx + buffer)
  
  # If we have a breakout, extend to include it
  if (!is.na(breakout_idx)) {
    plot_end <- min(length(original_times), breakout_idx + buffer)
  }
  
  # Create the plot
  plot(original_times[plot_start:plot_end], 
       original_prices[plot_start:plot_end],
       type = "l", 
       col = "lightgray",
       main = paste0(title_prefix, pattern_name, 
                    ifelse(is_valid, " (Valid)", " (Invalid)")),
       xlab = "Time", 
       ylab = "Price",
       lwd = 1)
  
  # Plot the pattern points (PIPs) connected with lines
  lines(times, prices, col = "red", lwd = 2, type = "b", pch = 16, cex = 1.2)
  
  # Label the pattern points
  point_labels <- c("0", "LS", "LT", "H", "RT", "RS")  # Left Shoulder, Left Trough, Head, Right Trough, Right Shoulder
  text(times, prices, labels = point_labels, pos = 3, col = "red", font = 2)
  
  # Draw neckline (between points 2 and 4: left trough/peak and right trough/peak)
  neckline_times <- c(times[3], times[5])  # timeStamp2 and timeStamp4
  neckline_prices <- c(prices[3], prices[5])  # priceStamp2 and priceStamp4
  lines(neckline_times, neckline_prices, col = "blue", lwd = 2, lty = 2)
  
  # Extend neckline beyond pattern if there's a breakout
  if (!is.na(breakout_time)) {
    # Use pre-calculated neckline parameters if available
    if (!is.na(neckline_slope) && !is.na(neckline_intercept)) {
      slope <- neckline_slope
      intercept <- neckline_intercept
    } else {
      # Fallback: Calculate neckline equation manually
      x1 <- neckline_times[1]
      x2 <- neckline_times[2] 
      y1 <- neckline_prices[1]
      y2 <- neckline_prices[2]
      
      if (abs(x2 - x1) > 1e-10) {  # Avoid division by zero
        slope <- (y2 - y1) / (x2 - x1)
        intercept <- y1 - slope * x1
      } else {
        slope <- 0
        intercept <- y1
      }
    }
    
    # Extend neckline to breakout time
    extended_times <- c(neckline_times[1], breakout_time)
    extended_prices <- c(neckline_prices[1], slope * breakout_time + intercept)
    lines(extended_times, extended_prices, col = "blue", lwd = 2, lty = 2)
  }
  
  # Plot breakout point if valid
  if (is_valid && !is.na(breakout_time)) {
    breakout_time <- breakout_time
    breakout_price <- breakout_price
    points(breakout_time, breakout_price, col = "green", pch = 17, cex = 1.5)
    text(breakout_time, breakout_price, labels = "BO", pos = 3, col = "green", font = 2)
  }
  
  # Add legend
  legend("topright", 
         legend = c("Price", "Pattern Points", "Neckline", if(is_valid) "Breakout"),
         col = c("lightgray", "red", "blue", if(is_valid) "green"),
         lty = c(1, 1, 2, if(is_valid) NA),
         pch = c(NA, 16, NA, if(is_valid) 17),
         lwd = c(1, 2, 2, if(is_valid) NA),
         cex = 0.8)
  
  # Add pattern validity status
  status_text <- ifelse(is_valid, "VALID PATTERN", "INVALID PATTERN")
  status_color <- ifelse(is_valid, "green", "red")
  mtext(status_text, side = 3, col = status_color, font = 2, cex = 0.9)
}

#' Plot Multiple Head and Shoulders Patterns
#' 
#' @param pattern_results DataFrame from TwoRuns output OR List from FastFindII_chaosRegin output
#' @param original_times Vector of original timestamps
#' @param original_prices Vector of original prices
#' @param max_plots Maximum number of patterns to plot (default: 6)
#' @param valid_only Whether to plot only valid patterns (default: FALSE)
#' @export
plot_multiple_patterns <- function(pattern_results, original_times, original_prices, 
                                 max_plots = 6, valid_only = FALSE) {
  
  # Handle both List structure (FastFindII_chaosRegin) and DataFrame structure (TwoRuns)
  if ("patternInfo" %in% names(pattern_results)) {
    # List structure: pattern_results$patternInfo is a DataFrame
    pattern_df <- pattern_results$patternInfo
    
    if (nrow(pattern_df) == 0) {
      cat("No patterns found to plot.\n")
      return()
    }
    
    # Filter for valid patterns if requested
    if (valid_only) {
      pattern_df <- pattern_df[pattern_df$validPattern == TRUE, ]
      if (nrow(pattern_df) == 0) {
        cat("No valid patterns found to plot.\n")
        return()
      }
    }
    
    # Limit number of plots
    n_plots <- min(nrow(pattern_df), max_plots)
    
    # Set up plotting grid
    if (n_plots <= 2) {
      par(mfrow = c(1, n_plots))
    } else if (n_plots <= 4) {
      par(mfrow = c(2, 2))
    } else {
      par(mfrow = c(2, 3))
    }
    
    # Plot each pattern
    for (i in 1:n_plots) {
      # For List structure, we need to reconstruct the pattern_row
      pattern_row <- list(patternInfo = pattern_df[i, ])
      plot_hs_pattern(pattern_row, original_times, original_prices, 
                     title_prefix = paste0("Pattern ", i, ": "))
    }
    
  } else {
    # DataFrame structure: pattern_results is already a DataFrame
    if (nrow(pattern_results) == 0) {
      cat("No patterns found to plot.\n")
      return()
    }
    
    # Filter for valid patterns if requested
    if (valid_only) {
      pattern_results <- pattern_results[pattern_results$patternInfo.validPattern == TRUE, ]
      if (nrow(pattern_results) == 0) {
        cat("No valid patterns found to plot.\n")
        return()
      }
    }
    
    # Limit number of plots
    n_plots <- min(nrow(pattern_results), max_plots)
    pattern_subset <- pattern_results[1:n_plots, ]
    
    # Set up plotting grid
    if (n_plots <= 2) {
      par(mfrow = c(1, n_plots))
    } else if (n_plots <= 4) {
      par(mfrow = c(2, 2))
    } else {
      par(mfrow = c(2, 3))
    }
    
    # Plot each pattern
    for (i in 1:n_plots) {
      plot_hs_pattern(pattern_subset[i, ], original_times, original_prices, 
                     title_prefix = paste0("Pattern ", i, ": "))
    }
  }
  
  # Reset plotting parameters
  par(mfrow = c(1, 1))
}

#' Demo function showing how to use the plotting functions
#' 
#' @export
demo_pattern_plotting <- function() {
  cat("Demo: How to use the Head and Shoulders pattern plotting functions\n\n")
  
  cat("1. Run pattern detection:\n")
  cat("   pip_indices <- findPIPS(your_times, your_prices)\n\n")
  
  cat("   # TwoRuns algorithm (returns DataFrame):\n")
  cat("   patterns_tworuns <- twoRuns(list(TSData = list(DATE = your_times, PRICE = your_prices), PIPData = pip_indices))\n\n")
  
  cat("   # FastFindII_chaosRegin algorithm (returns List):\n")
  cat("   patterns_fastfind <- FastFindII_chaosRegin(pip_indices, your_times, your_prices)\n\n")
  
  cat("2. Plot a single pattern:\n")
  cat("   # For TwoRuns output (DataFrame):\n")
  cat("   if (nrow(patterns_tworuns) > 0) {\n")
  cat("     plot_hs_pattern(patterns_tworuns[1, ], your_times, your_prices)\n")
  cat("   }\n\n")
  
  cat("   # For FastFindII_chaosRegin output (List):\n")
  cat("   if (nrow(patterns_fastfind$patternInfo) > 0) {\n")
  cat("     plot_hs_pattern(patterns_fastfind, your_times, your_prices)\n")
  cat("   }\n\n")
  
  cat("3. Plot multiple patterns:\n")
  cat("   # Works with both output formats:\n")
  cat("   plot_multiple_patterns(patterns_tworuns, your_times, your_prices)\n")
  cat("   plot_multiple_patterns(patterns_fastfind, your_times, your_prices)\n\n")
  
  cat("4. Plot only valid patterns:\n")
  cat("   plot_multiple_patterns(patterns_tworuns, your_times, your_prices, valid_only = TRUE)\n")
  cat("   plot_multiple_patterns(patterns_fastfind, your_times, your_prices, valid_only = TRUE)\n\n")
  
  cat("The plots will show:\n")
  cat("  - Gray line: Original price data\n")
  cat("  - Red line with points: Pattern points (PIPs) connected\n")
  cat("  - Blue dashed line: Neckline\n")
  cat("  - Green triangle: Breakout point (for valid patterns)\n")
  cat("  - Labels: 0, LS, LT, H, RT, RS, BO (for pattern points and breakout)\n\n")
  
  cat("Output format differences:\n")
  cat("  - TwoRuns: Returns DataFrame with patternInfo.* columns\n")
  cat("  - FastFindII_chaosRegin: Returns List with $patternInfo DataFrame\n")
  cat("  - Both formats work seamlessly with the plotting functions!\n\n")
} 