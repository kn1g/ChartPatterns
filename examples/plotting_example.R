# Example: How to use the ChartPatterns plotting functions
# This script demonstrates the pattern visualization capabilities

# Load the package
library(ChartPatterns)

# Example 1: Create sample data
set.seed(123)
n <- 200
dates <- 1:n
# Create a price series with some patterns
prices <- 100 + cumsum(rnorm(n, 0, 1)) + 
          5 * sin(seq(0, 4*pi, length.out = n)) +
          3 * cos(seq(0, 6*pi, length.out = n))

# Create the data structure expected by the functions
dataList <- list(
  TSData = list(
    DATE = dates,
    PRICE = prices
  ),
  PIPData = c(1, 15, 30, 45, 60, 75, 90, 105, 120, 135, 150, 165, 180, 195, n) # Sample PIPs
)

# Example 2: Run pattern detection
results <- twoRuns(dataList)

# Example 3: Basic pattern plotting
# Plot all detected patterns
if (length(results$patternInfo.PatternName) > 0) {
  
  # Plot individual patterns
  plots <- plotPatterns(dataList, results)
  
  # If multiple patterns, plots will be a list
  if (is.list(plots)) {
    # Display first pattern
    print(plots[[1]])
    
    # Display all patterns in a grid
    plotPatternsGrid(dataList, results, ncol = 2, max_patterns = 4)
  } else {
    # Single pattern
    print(plots)
  }
  
  # Create summary plot showing all patterns
  summary_plot <- plotPatternSummary(dataList, results)
  print(summary_plot)
  
} else {
  # No patterns detected, just show the time series with PIPs
  plot <- plotPatterns(dataList, results)
  print(plot)
}

# Example 4: Advanced plotting options
# Plot only valid patterns
valid_results <- list(
  patternInfo.PatternName = results$patternInfo.PatternName[results$patternInfo.validPattern],
  patternInfo.validPattern = results$patternInfo.validPattern[results$patternInfo.validPattern],
  patternInfo.firstIndexinPrePro = results$patternInfo.firstIndexinPrePro[results$patternInfo.validPattern],
  patternInfo.firstIndexinOriginal = results$patternInfo.firstIndexinOriginal[results$patternInfo.validPattern],
  patternInfo.breakoutIndexinOrig = results$patternInfo.breakoutIndexinOrig[results$patternInfo.validPattern],
  PIPlvl = results$PIPlvl[results$patternInfo.validPattern]
)

if (length(valid_results$patternInfo.PatternName) > 0) {
  valid_plot <- plotPatterns(dataList, valid_results, 
                            show_all_pips = FALSE, 
                            title_prefix = "VALID: ")
  print(valid_plot)
}

# Example 5: Plot specific pattern by index
if (length(results$patternInfo.PatternName) > 0) {
  first_pattern <- plotPatterns(dataList, results, pattern_index = 1)
  print(first_pattern)
}

# Example 6: Customization example
# You can further customize the plots using ggplot2
library(ggplot2)

if (length(results$patternInfo.PatternName) > 0) {
  base_plot <- plotPatterns(dataList, results, pattern_index = 1)
  
  # Add custom theme and colors
  custom_plot <- base_plot +
    theme_dark() +
    labs(caption = "Custom Chart Pattern Analysis") +
    theme(
      plot.title = element_text(size = 16, face = "bold"),
      plot.subtitle = element_text(size = 12),
      axis.title = element_text(size = 12),
      legend.position = "bottom"
    )
  
  print(custom_plot)
}

# Example 7: Save plots to files
if (length(results$patternInfo.PatternName) > 0) {
  # Save summary plot
  summary_plot <- plotPatternSummary(dataList, results)
  ggsave("pattern_summary.png", summary_plot, width = 12, height = 8, dpi = 300)
  
  # Save individual patterns
  plots <- plotPatterns(dataList, results)
  if (is.list(plots)) {
    for (i in 1:length(plots)) {
      ggsave(paste0("pattern_", i, ".png"), plots[[i]], width = 10, height = 6, dpi = 300)
    }
  }
  
  cat("Plots saved to current directory\n")
}

# Print summary
cat("Pattern Detection Summary:\n")
cat("Total patterns found:", length(results$patternInfo.PatternName), "\n")
if (length(results$patternInfo.PatternName) > 0) {
  cat("Valid patterns:", sum(results$patternInfo.validPattern), "\n")
  cat("SHS patterns:", sum(results$patternInfo.PatternName == "SHS"), "\n")
  cat("iSHS patterns:", sum(results$patternInfo.PatternName == "iSHS"), "\n")
} 