# Example: How to plot Head and Shoulders patterns
# 
# This script demonstrates how to use the plotting functions
# for visualizing detected Head and Shoulders patterns

# Load required libraries (assuming the package is already loaded)
# library(ChartPatterns)

# Example workflow:
# 1. Load your data (times and prices vectors)
# 2. Find PIPs (Perceptually Important Points)
# 3. Detect patterns using FastFindII_chaosRegin
# 4. Plot the patterns

# Example with synthetic data (replace with your actual data):
# times <- 1:1000
# prices <- cumsum(rnorm(1000, 0, 0.1)) + 100

# Example usage:
# pip_indices <- findPIPS(times, prices)
# patterns <- FastFindII_chaosRegin(pip_indices, times, prices)

# Print summary of detected patterns
# cat("Detected patterns:\n")
# cat("Total patterns:", nrow(patterns), "\n")
# if (nrow(patterns) > 0) {
#   pattern_summary <- table(patterns$patternInfo.PatternName, patterns$patternInfo.validPattern)
#   print(pattern_summary)
# }

# Plot individual patterns:
# if (nrow(patterns) > 0) {
#   # Plot first pattern
#   plot_hs_pattern(patterns[1, ], times, prices)
#   
#   # Plot first valid pattern (if any)
#   valid_patterns <- patterns[patterns$patternInfo.validPattern == TRUE, ]
#   if (nrow(valid_patterns) > 0) {
#     plot_hs_pattern(valid_patterns[1, ], times, prices, "Valid Pattern: ")
#   }
# }

# Plot multiple patterns at once:
# plot_multiple_patterns(patterns, times, prices, max_plots = 4)

# Plot only valid patterns:
# plot_multiple_patterns(patterns, times, prices, valid_only = TRUE)

# Show demo instructions:
demo_pattern_plotting()

# Example output explanation:
cat("\nPattern plotting features:\n")
cat("========================\n")
cat("• Gray line: Original price data with context around the pattern\n")
cat("• Red line with points: The 6 pattern points (PIPs) connected\n")
cat("  - Point labels: 0, LS, LT, H, RT, RS (Left Shoulder, Left Trough, Head, Right Trough, Right Shoulder)\n")
cat("• Blue dashed line: Neckline connecting the trough/peak points\n")
cat("  - Extends to breakout point if pattern is valid\n")
cat("• Green triangle: Breakout point (only for valid patterns)\n")
cat("  - Labeled as 'BO' for breakout\n")
cat("• Title indicates pattern type (SHS/iSHS) and validity\n")
cat("• Status text shows VALID/INVALID pattern classification\n\n")

cat("New features in FastFindII_chaosRegin output:\n")
cat("==========================================\n")
cat("• patternInfo.necklineSlope: Pre-calculated slope of neckline\n")
cat("• patternInfo.necklineIntercept: Pre-calculated y-intercept of neckline\n")
cat("• These make plotting more efficient and ensure consistency\n")
cat("• All pattern point times, prices, and indices are included\n")
cat("• Breakout information is provided for valid patterns\n") 