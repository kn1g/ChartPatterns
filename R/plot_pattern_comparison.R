#' Plot Pattern Comparison Between Old and New Detection Algorithms
#'
#' @description Visualizes patterns detected by both old and new algorithms,
#'              showing the price time series, highlighted PIPs, pattern connections,
#'              necklines, and breakout points.
#'
#' @param sample_data List containing TSData (DATE, PRICE) and PIPData
#' @param old_results Results from old algorithm (e.g., helpPatternRex output)
#' @param new_results Results from new algorithm (e.g., twoRuns output)
#' @param pattern_index Index of pattern to plot (1-based)
#' @param show_all_pips Logical, whether to show all PIPs or just pattern PIPs
#' @param title_suffix Additional text for plot title
#'
#' @return ggplot2 object
#'
#' @examples
#' \dontrun{
#' library(ChartPatterns)
#' data(sample_data)
#' old_res <- helpPatternRex(sample_data, patternRecognitionFunction)
#' new_res <- twoRuns(sample_data)
#' plot_pattern_comparison(sample_data, old_res, new_res, pattern_index = 1)
#' }
#'
#' @export
plot_pattern_comparison <- function(sample_data, 
                                  old_results = NULL, 
                                  new_results = NULL,
                                  pattern_index = 1,
                                  show_all_pips = TRUE,
                                  title_suffix = "") {
  
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required for plotting")
  }
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("Package 'dplyr' is required for plotting")
  }
  
  library(ggplot2)
  library(dplyr)
  
  # Extract time series data
  ts_data <- sample_data$TSData
  dates <- ts_data$DATE
  prices <- ts_data$PRICE
  pip_indices <- sample_data$PIPData
  
  # Create main price data frame
  price_df <- data.frame(
    Index = seq_along(dates),
    Date = dates,
    Price = prices
  )
  
  # Create PIP data frame
  pip_df <- data.frame(
    Index = pip_indices,
    Date = dates[pip_indices],
    Price = prices[pip_indices],
    Type = "PIP"
  )
  
  # Start building the plot
  p <- ggplot(price_df, aes(x = Index, y = Price)) +
    geom_line(color = "black", alpha = 0.7, size = 0.5) +
    theme_minimal() +
    labs(
      title = paste("Pattern Comparison:", title_suffix),
      subtitle = paste("Pattern", pattern_index),
      x = "Index",
      y = "Price"
    ) +
    theme(
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 12),
      legend.position = "bottom"
    )
  
  # Add all PIPs if requested
  if (show_all_pips) {
    p <- p + geom_point(data = pip_df, aes(x = Index, y = Price), 
                       color = "blue", size = 1.5, alpha = 0.6)
  }
  
  # Function to extract pattern points and create visualization
  add_pattern_to_plot <- function(plot, results, algorithm_name, color_scheme) {
    
    if (is.null(results) || pattern_index > length(results)) {
      return(plot)
    }
    
    # Handle different result structures
    if (algorithm_name == "Old") {
      # Old algorithm results are typically a list of data frames
      if (is.list(results) && pattern_index <= length(results)) {
        pattern_data <- results[[pattern_index]]
        if (is.null(pattern_data) || nrow(pattern_data) == 0) return(plot)
        
        # Extract pattern information
        pattern_name <- if ("PatternName" %in% names(pattern_data)) {
          pattern_data$PatternName[1]
        } else "Unknown"
        
        pip_level <- if ("PIPlvl" %in% names(pattern_data)) {
          pattern_data$PIPlvl[1]
        } else NA
        
        first_index <- if ("firstIndexinPrePro" %in% names(pattern_data)) {
          pattern_data$firstIndexinPrePro[1]
        } else NA
        
        # Reconstruct pattern points using PIPlvl and firstIndexinPrePro
        if (!is.na(pip_level) && !is.na(first_index)) {
          # Get subset of PIPs used for this pattern
          pip_subset <- pip_indices[1:pip_level]
          pip_subset_sorted <- sort(pip_subset)
          
          # Extract 6 consecutive pattern points
          if (first_index + 5 <= length(pip_subset_sorted)) {
            pattern_pip_indices <- pip_subset_sorted[first_index:(first_index + 5)]
            
            pattern_points <- data.frame(
              Index = pattern_pip_indices,
              Date = dates[pattern_pip_indices],
              Price = prices[pattern_pip_indices],
              Point = c("Pre-point", "L.Shoulder", "L.Trough", "Head", "R.Trough", "R.Shoulder"),
              PointNum = 1:6,
              Algorithm = algorithm_name
            )
          } else {
            return(plot)  # Not enough points
          }
        } else {
          return(plot)  # Missing required information
        }
        
        # Check for breakout information
        breakout_index <- if ("breakoutIndexinOrig" %in% names(pattern_data)) {
          pattern_data$breakoutIndexinOrig[1]
        } else NA
        
        valid_pattern <- if ("validPattern" %in% names(pattern_data)) {
          pattern_data$validPattern[1]
        } else FALSE
        
      } else {
        return(plot)
      }
      
    } else {
      # New algorithm results
      if (pattern_index > length(results$patternInfo.PatternName)) {
        return(plot)
      }
      
      pattern_name <- results$patternInfo.PatternName[pattern_index]
      pip_level <- results$PIPlvl[pattern_index]
      first_index <- results$patternInfo.firstIndexinPrePro[pattern_index]
      breakout_index <- results$patternInfo.breakoutIndexinOrig[pattern_index]
      valid_pattern <- results$patternInfo.validPattern[pattern_index]
      
      # Reconstruct pattern points using PIPlvl and firstIndexinPrePro
      if (!is.na(pip_level) && !is.na(first_index)) {
        # Get subset of PIPs used for this pattern
        pip_subset <- pip_indices[1:pip_level]
        pip_subset_sorted <- sort(pip_subset)
        
        # Extract 6 consecutive pattern points
        if (first_index + 5 <= length(pip_subset_sorted)) {
          pattern_pip_indices <- pip_subset_sorted[first_index:(first_index + 5)]
          
          pattern_points <- data.frame(
            Index = pattern_pip_indices,
            Date = dates[pattern_pip_indices],
            Price = prices[pattern_pip_indices],
            Point = c("Pre-point", "L.Shoulder", "L.Trough", "Head", "R.Trough", "R.Shoulder"),
            PointNum = 1:6,
            Algorithm = algorithm_name
          )
        } else {
          return(plot)  # Not enough points
        }
      } else {
        return(plot)  # Missing required information
      }
    }
    
    # Add pattern points to plot
    plot <- plot + 
      geom_point(data = pattern_points, 
                aes(x = Index, y = Price, shape = Algorithm), 
                color = color_scheme$points, size = 4, stroke = 1.5) +
      geom_line(data = pattern_points, 
               aes(x = Index, y = Price, linetype = Algorithm), 
               color = color_scheme$line, size = 1.2, alpha = 0.8)
    
    # Add point labels
    plot <- plot + 
      geom_text(data = pattern_points, 
               aes(x = Index, y = Price, label = PointNum), 
               vjust = -1.2, hjust = 0.5, 
               color = color_scheme$text, size = 3, fontface = "bold")
    
    # Calculate and add neckline (connects L.Trough and R.Trough - points 3 and 5)
    l_trough <- pattern_points[3, ]  # L.Trough
    r_trough <- pattern_points[5, ]  # R.Trough
    
    # Create neckline data
    neckline_df <- data.frame(
      Index = c(l_trough$Index, r_trough$Index),
      Price = c(l_trough$Price, r_trough$Price),
      Algorithm = algorithm_name
    )
    
    # Add neckline
    plot <- plot + 
      geom_line(data = neckline_df, 
               aes(x = Index, y = Price, linetype = Algorithm), 
               color = color_scheme$neckline, size = 1.5, alpha = 0.9)
    
    # Add breakout point if valid
    if (!is.na(breakout_index) && valid_pattern) {
      breakout_df <- data.frame(
        Index = breakout_index,
        Date = dates[breakout_index],
        Price = prices[breakout_index],
        Algorithm = algorithm_name
      )
      
      plot <- plot + 
        geom_point(data = breakout_df, 
                  aes(x = Index, y = Price, shape = Algorithm), 
                  color = color_scheme$breakout, size = 6, stroke = 2) +
        geom_text(data = breakout_df, 
                 aes(x = Index, y = Price), 
                 label = "BREAKOUT", vjust = -1.5, hjust = 0.5,
                 color = color_scheme$breakout, size = 3, fontface = "bold")
    }
    
    # Add pattern information as annotation
    pattern_info <- paste0(
      algorithm_name, " Algorithm:\n",
      "Pattern: ", pattern_name, "\n",
      "PIPlvl: ", pip_level, "\n",
      "FirstIdx: ", first_index, "\n",
      "Valid: ", valid_pattern
    )
    
    # Position annotation based on algorithm
    x_pos <- if (algorithm_name == "Old") 0.02 else 0.98
    hjust_val <- if (algorithm_name == "Old") 0 else 1
    
    plot <- plot + 
      annotate("text", 
               x = x_pos, y = 0.95, 
               label = pattern_info,
               hjust = hjust_val, vjust = 1,
               size = 3, 
               color = color_scheme$text,
               fontface = "bold",
               # Convert to data coordinates
               parse = FALSE) +
      coord_cartesian(clip = "off")
    
    return(plot)
  }
  
  # Define color schemes for different algorithms
  old_colors <- list(
    points = "red",
    line = "red", 
    neckline = "darkred",
    breakout = "red",
    text = "red"
  )
  
  new_colors <- list(
    points = "green",
    line = "green",
    neckline = "darkgreen", 
    breakout = "green",
    text = "green"
  )
  
  # Add old algorithm pattern if provided
  if (!is.null(old_results)) {
    p <- add_pattern_to_plot(p, old_results, "Old", old_colors)
  }
  
  # Add new algorithm pattern if provided
  if (!is.null(new_results)) {
    p <- add_pattern_to_plot(p, new_results, "New", new_colors)
  }
  
  # Customize legend
  p <- p + 
    scale_shape_manual(values = c("Old" = 16, "New" = 17), name = "Algorithm") +
    scale_linetype_manual(values = c("Old" = "dashed", "New" = "solid"), name = "Algorithm") +
    guides(
      shape = guide_legend(override.aes = list(color = c("red", "green"), size = 4)),
      linetype = guide_legend(override.aes = list(color = c("red", "green"), size = 1))
    )
  
  return(p)
}


#' Plot Multiple Pattern Comparisons
#'
#' @description Creates a grid of plots comparing multiple patterns
#'
#' @param sample_data List containing TSData and PIPData
#' @param old_results Results from old algorithm
#' @param new_results Results from new algorithm  
#' @param pattern_indices Vector of pattern indices to plot
#' @param ncol Number of columns in the grid
#'
#' @return Combined ggplot2 object
#'
#' @export
plot_multiple_patterns <- function(sample_data, 
                                 old_results = NULL, 
                                 new_results = NULL,
                                 pattern_indices = 1:4,
                                 ncol = 2) {
  
  if (!requireNamespace("gridExtra", quietly = TRUE)) {
    stop("Package 'gridExtra' is required for multiple plots")
  }
  
  library(gridExtra)
  
  # Create individual plots
  plots <- lapply(pattern_indices, function(i) {
    plot_pattern_comparison(
      sample_data = sample_data,
      old_results = old_results,
      new_results = new_results,
      pattern_index = i,
      show_all_pips = FALSE,  # Don't show all PIPs in grid view
      title_suffix = paste("Index", i)
    ) + 
      theme(
        legend.position = "none",  # Remove individual legends
        plot.title = element_text(size = 10),
        plot.subtitle = element_text(size = 8),
        axis.title = element_text(size = 8),
        axis.text = element_text(size = 6)
      )
  })
  
  # Combine plots
  do.call(grid.arrange, c(plots, ncol = ncol))
}


#' Quick Pattern Comparison
#'
#' @description Convenience function to quickly compare a single pattern
#'
#' @param pattern_index Index of pattern to compare
#' @param sample_data Optional sample data (uses default if not provided)
#'
#' @return ggplot2 object
#'
#' @examples
#' \dontrun{
#' quick_pattern_comparison(1)
#' quick_pattern_comparison(5, sample_data = my_data)
#' }
#'
#' @export
quick_pattern_comparison <- function(pattern_index = 1, sample_data = NULL) {
  
  # Use default sample data if not provided
  if (is.null(sample_data)) {
    data(sample_data, envir = environment())
  }
  
  # Generate results from both algorithms
  cat("Running old algorithm...\n")
  old_results <- tryCatch({
    helpPatternRex(sample_data, fastFind)
  }, error = function(e) {
    warning("Old algorithm failed: ", e$message)
    NULL
  })
  
  cat("Running new algorithm...\n")  
  new_results <- tryCatch({
    twoRuns(sample_data)
  }, error = function(e) {
    warning("New algorithm failed: ", e$message)
    NULL
  })
  
  # Create comparison plot
  plot_pattern_comparison(
    sample_data = sample_data,
    old_results = old_results,
    new_results = new_results,
    pattern_index = pattern_index,
    show_all_pips = TRUE,
    title_suffix = "Quick Comparison"
  )
} 