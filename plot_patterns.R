# Minimal function to plot Head and Shoulders patterns from data frames

plot_patterns <- function(result_df, pattern_indices = NULL, main_title = "Head and Shoulders Patterns") {
  
  # If no specific patterns specified, plot first few
  if (is.null(pattern_indices)) {
    pattern_indices <- 1:min(4, nrow(result_df))
  }
  
  # Determine data frame structure (chaos vs twoRuns)
  is_chaos_format <- "Features2.timeStamp0" %in% colnames(result_df)
  
  # Set up plot layout
  n_patterns <- length(pattern_indices)
  par(mfrow = c(ceiling(n_patterns/2), 2), mar = c(4, 4, 3, 2))
  
  for (i in pattern_indices) {
    if (i > nrow(result_df)) break
    
    pattern <- result_df[i,]
    
    # Extract data based on format
    if (is_chaos_format) {
      # Flattened FastFindII_chaosRegin format
      times <- c(pattern$Features2.timeStamp0, pattern$Features2.timeStamp1,
                 pattern$Features2.timeStamp2, pattern$Features2.timeStamp3,
                 pattern$Features2.timeStamp4, pattern$Features2.timeStamp5)
      prices <- c(pattern$Features2.priceStamp0, pattern$Features2.priceStamp1,
                  pattern$Features2.priceStamp2, pattern$Features2.priceStamp3,
                  pattern$Features2.priceStamp4, pattern$Features2.priceStamp5)
      pattern_type <- pattern$patternInfo.PatternName
      is_valid <- pattern$patternInfo.validPattern
      # In flattened format, neckline data is also under patternInfo prefix
      slope <- pattern$patternInfo.necklineSlope
      intercept <- pattern$patternInfo.necklineIntercept
    } else {
      # TwoRuns format
      times <- c(pattern$patternInfo.timeStamp0, pattern$patternInfo.timeStamp1,
                 pattern$patternInfo.timeStamp2, pattern$patternInfo.timeStamp3,
                 pattern$patternInfo.timeStamp4, pattern$patternInfo.timeStamp5)
      prices <- c(pattern$patternInfo.priceStamp0, pattern$patternInfo.priceStamp1,
                  pattern$patternInfo.priceStamp2, pattern$patternInfo.priceStamp3,
                  pattern$patternInfo.priceStamp4, pattern$patternInfo.priceStamp5)
      pattern_type <- pattern$patternInfo.PatternName
      is_valid <- pattern$patternInfo.validPattern
      slope <- pattern$patternInfo.necklineSlope
      intercept <- pattern$patternInfo.necklineIntercept
    }
    
    # Remove any NA values from times and prices
    valid_points <- !is.na(times) & !is.na(prices)
    times <- times[valid_points]
    prices <- prices[valid_points]
    
    if (length(times) < 6) next  # Skip if insufficient data
    
    # Handle potential NULL/NA values for slope and intercept
    if (is.null(slope)) slope <- NA
    if (is.null(intercept)) intercept <- NA
    
    # Calculate neckline slope and intercept if missing
    # Neckline connects points 3 and 5 (troughs/peaks at indices 3 and 5)
    if (is.na(slope) || is.na(intercept) || !is.finite(slope) || !is.finite(intercept)) {
      if (length(times) >= 6 && length(prices) >= 6) {
        # Use points 3 and 5 (troughs/peaks) to define neckline
        t1 <- times[3]  # Left trough/peak
        t2 <- times[5]  # Right trough/peak
        p1 <- prices[3] # Left trough/peak price
        p2 <- prices[5] # Right trough/peak price
        
        if (!is.na(t1) && !is.na(t2) && !is.na(p1) && !is.na(p2) && t2 != t1) {
          slope <- (p2 - p1) / (t2 - t1)
          intercept <- p1 - slope * t1
        }
      }
    }
    
    # Set colors
    pattern_color <- if (pattern_type == "SHS") "red" else "blue"
    line_style <- if (is_valid) 1 else 2  # solid for valid, dashed for invalid
    
    # Create plot
    plot(times, prices, type = "l", 
         col = pattern_color, lwd = 2, lty = line_style,
         main = paste0("Pattern ", i, ": ", pattern_type, 
                      if (is_valid) " (Valid)" else " (Invalid)"),
         xlab = "Time", ylab = "Price",
         ylim = range(prices, na.rm = TRUE) * c(0.98, 1.02))
    
    # Add pattern points
    points(times, prices, pch = 19, col = pattern_color, cex = 1.2)
    
    # Label points
    labels <- c("Start", "L.Shoulder", "L.Trough/Peak", "Head", "R.Trough/Peak", "R.Shoulder")
    text(times, prices, labels = 1:6, pos = 3, cex = 0.8, col = "black")
    
    # Add neckline if slope and intercept are available (check for NULL and NA)
    if (!is.na(slope) && !is.na(intercept) && is.finite(slope) && is.finite(intercept)) {
      # Calculate neckline for the time range
      time_range <- range(times, na.rm = TRUE)
      neckline_times <- seq(time_range[1], time_range[2], length.out = 100)
      neckline_prices <- slope * neckline_times + intercept
      
      # Only plot neckline within reasonable price range
      price_range <- range(prices, na.rm = TRUE)
      valid_neckline <- neckline_prices >= price_range[1] * 0.9 & 
                       neckline_prices <= price_range[2] * 1.1
      
      if (any(valid_neckline)) {
        lines(neckline_times[valid_neckline], neckline_prices[valid_neckline], 
              col = "darkgreen", lwd = 2, lty = 3)
      }
    }
    
    # Add grid
    grid(col = "lightgray", lty = 3)
  }
  
  # Reset plot parameters
  par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
}

# Simplified function to plot a single pattern with more detail
plot_single_pattern <- function(result_df, pattern_index, 
                               original_times = NULL, original_prices = NULL) {
  
  if (pattern_index > nrow(result_df)) {
    stop("Pattern index exceeds number of patterns")
  }
  
  pattern <- result_df[pattern_index,]
  
  # Determine format and extract data
  is_chaos_format <- "Features2.timeStamp0" %in% colnames(result_df)
  
  if (is_chaos_format) {
    times <- c(pattern$Features2.timeStamp0, pattern$Features2.timeStamp1,
               pattern$Features2.timeStamp2, pattern$Features2.timeStamp3,
               pattern$Features2.timeStamp4, pattern$Features2.timeStamp5)
    prices <- c(pattern$Features2.priceStamp0, pattern$Features2.priceStamp1,
                pattern$Features2.priceStamp2, pattern$Features2.priceStamp3,
                pattern$Features2.priceStamp4, pattern$Features2.priceStamp5)
    pattern_type <- pattern$patternInfo.PatternName
    is_valid <- pattern$patternInfo.validPattern
    slope <- pattern$patternInfo.necklineSlope
    intercept <- pattern$patternInfo.necklineIntercept
    first_index <- pattern$patternInfo.firstIndexinOriginal
  } else {
    times <- c(pattern$patternInfo.timeStamp0, pattern$patternInfo.timeStamp1,
               pattern$patternInfo.timeStamp2, pattern$patternInfo.timeStamp3,
               pattern$patternInfo.timeStamp4, pattern$patternInfo.timeStamp5)
    prices <- c(pattern$patternInfo.priceStamp0, pattern$patternInfo.priceStamp1,
                pattern$patternInfo.priceStamp2, pattern$patternInfo.priceStamp3,
                pattern$patternInfo.priceStamp4, pattern$patternInfo.priceStamp5)
    pattern_type <- pattern$patternInfo.PatternName
    is_valid <- pattern$patternInfo.validPattern
    slope <- pattern$patternInfo.necklineSlope
    intercept <- pattern$patternInfo.necklineIntercept
    first_index <- pattern$patternInfo.firstIndexinOriginal
  }
  
  # Handle potential NULL values
  if (is.null(slope)) slope <- NA
  if (is.null(intercept)) intercept <- NA
  
  # Calculate neckline slope and intercept if missing
  # Neckline connects points 3 and 5 (troughs/peaks at indices 3 and 5)
  if (is.na(slope) || is.na(intercept) || !is.finite(slope) || !is.finite(intercept)) {
    # Remove any NA values from times and prices first
    valid_points <- !is.na(times) & !is.na(prices)
    if (sum(valid_points) >= 6) {
      valid_times <- times[valid_points]
      valid_prices <- prices[valid_points]
      
      # Use points 3 and 5 (troughs/peaks) to define neckline
      t1 <- valid_times[3]  # Left trough/peak
      t2 <- valid_times[5]  # Right trough/peak
      p1 <- valid_prices[3] # Left trough/peak price
      p2 <- valid_prices[5] # Right trough/peak price
      
      if (!is.na(t1) && !is.na(t2) && !is.na(p1) && !is.na(p2) && t2 != t1) {
        slope <- (p2 - p1) / (t2 - t1)
        intercept <- p1 - slope * t1
      }
    }
  }

  # Plot with context if original data provided
  if (!is.null(original_times) && !is.null(original_prices)) {
    # Find context window around pattern
    time_range <- range(times, na.rm = TRUE)
    time_buffer <- (time_range[2] - time_range[1]) * 0.5
    
    context_mask <- original_times >= (time_range[1] - time_buffer) & 
                   original_times <= (time_range[2] + time_buffer)
    
    context_times <- original_times[context_mask]
    context_prices <- original_prices[context_mask]
    
    # Plot context
    plot(context_times, context_prices, type = "l", col = "lightgray", 
         main = paste0("Pattern ", pattern_index, ": ", pattern_type,
                      if (is_valid) " (Valid)" else " (Invalid)"),
         xlab = "Time", ylab = "Price")
  } else {
    # Plot without context
    plot(times, prices, type = "n",
         main = paste0("Pattern ", pattern_index, ": ", pattern_type,
                      if (is_valid) " (Valid)" else " (Invalid)"),
         xlab = "Time", ylab = "Price")
  }
  
  # Set colors
  pattern_color <- if (pattern_type == "SHS") "red" else "blue"
  
  # Add pattern line
  lines(times, prices, col = pattern_color, lwd = 3)
  
  # Add pattern points
  points(times, prices, pch = 19, col = pattern_color, cex = 1.5)
  
  # Label points with names
  labels <- c("Start", "L.Shoulder", "L.Trough/Peak", "Head", "R.Trough/Peak", "R.Shoulder")
  text(times, prices, labels = labels, pos = 3, cex = 0.9, col = "black", font = 2)
  
  # Add neckline (check for NULL and NA with finite check)
  if (!is.na(slope) && !is.na(intercept) && is.finite(slope) && is.finite(intercept)) {
    time_range <- range(times, na.rm = TRUE)
    extended_times <- seq(time_range[1] - (time_range[2] - time_range[1]) * 0.2,
                         time_range[2] + (time_range[2] - time_range[1]) * 0.2,
                         length.out = 100)
    neckline_prices <- slope * extended_times + intercept
    
    lines(extended_times, neckline_prices, col = "darkgreen", lwd = 2, lty = 2)
    legend("topright", legend = c(paste(pattern_type, "Pattern"), "Neckline"),
           col = c(pattern_color, "darkgreen"), lwd = c(3, 2), lty = c(1, 2))
  }
  
  # Add grid
  grid(col = "lightgray", lty = 3)
}

# Example usage:
# plot_patterns(result_chaos_2, 1:4)  # Plot first 4 patterns
# plot_patterns(result_twoResults, c(1,3,5))  # Plot specific patterns
# plot_single_pattern(result_chaos_2, 1, Original_times, Original_prices)  # Single pattern with context 