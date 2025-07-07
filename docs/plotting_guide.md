# ChartPatterns Plotting Guide

This guide explains how to visualize detected SHS (Head and Shoulders) and iSHS (inverse Head and Shoulders) patterns using the ChartPatterns package plotting functions.

## Overview

The ChartPatterns package provides three main plotting functions:

1. **`plotPatterns()`** - Detailed visualization of individual patterns
2. **`plotPatternsGrid()`** - Grid layout for comparing multiple patterns  
3. **`plotPatternSummary()`** - Overview of all patterns on a single chart

## Installation Requirements

The plotting functions require additional R packages:

```r
install.packages(c("ggplot2", "dplyr", "gridExtra"))
```

## Basic Usage

### 1. Pattern Detection and Plotting

```r
library(ChartPatterns)

# Your data structure
dataList <- list(
  TSData = list(DATE = your_dates, PRICE = your_prices),
  PIPData = your_pip_indices
)

# Run pattern detection
results <- twoRuns(dataList)

# Plot all patterns
plots <- plotPatterns(dataList, results)
```

### 2. Individual Pattern Visualization

```r
# Plot specific pattern by index
single_pattern <- plotPatterns(dataList, results, pattern_index = 1)
print(single_pattern)
```

### 3. Grid Layout for Multiple Patterns

```r
# Display multiple patterns in a grid
plotPatternsGrid(dataList, results, ncol = 2, max_patterns = 4)
```

### 4. Summary Overview

```r
# Single plot showing all patterns
summary_plot <- plotPatternSummary(dataList, results)
print(summary_plot)
```

## Plot Elements

Each pattern plot includes:

### Visual Components

- **Time Series**: Gray line showing the original price data
- **PIPs**: Light blue dots showing all Perceptually Important Points
- **Pattern Points**: Red dots (numbered 1-6) showing the 6-point pattern structure:
  1. Pre-point
  2. Left Shoulder  
  3. Left Trough
  4. Head (peak for SHS, trough for iSHS)
  5. Right Trough
  6. Right Shoulder
- **Pattern Line**: Red line connecting the 6 pattern points
- **Neckline**: Blue dashed line connecting the two troughs (points 3 and 5)
- **Breakout**: Green triangle marking the breakout point (if pattern is valid)

### Pattern Information

- **Title**: Pattern type (SHS/iSHS), index, and validity status
- **Subtitle**: PIP level and first index information
- **Breakout Label**: "BREAKOUT" text near the breakout point

## Function Parameters

### `plotPatterns()`

```r
plotPatterns(dataList, patternResults, pattern_index = NULL, 
             show_all_pips = TRUE, title_prefix = "")
```

- `dataList`: Your time series and PIP data
- `patternResults`: Output from pattern detection functions
- `pattern_index`: Index of specific pattern to plot (NULL = all patterns)
- `show_all_pips`: Whether to show all PIPs or only pattern-related ones
- `title_prefix`: Text to add before plot titles

### `plotPatternsGrid()`

```r
plotPatternsGrid(dataList, patternResults, ncol = 2, max_patterns = 6)
```

- `ncol`: Number of columns in the grid layout
- `max_patterns`: Maximum number of patterns to include

### `plotPatternSummary()`

```r
plotPatternSummary(dataList, patternResults, show_invalid = TRUE)
```

- `show_invalid`: Whether to include invalid patterns in the summary

## Advanced Usage

### Filtering Valid Patterns Only

```r
# Create filtered results for valid patterns only
valid_mask <- results$patternInfo.validPattern
valid_results <- list(
  patternInfo.PatternName = results$patternInfo.PatternName[valid_mask],
  patternInfo.validPattern = results$patternInfo.validPattern[valid_mask],
  patternInfo.firstIndexinPrePro = results$patternInfo.firstIndexinPrePro[valid_mask],
  patternInfo.firstIndexinOriginal = results$patternInfo.firstIndexinOriginal[valid_mask],
  patternInfo.breakoutIndexinOrig = results$patternInfo.breakoutIndexinOrig[valid_mask],
  PIPlvl = results$PIPlvl[valid_mask]
)

# Plot only valid patterns
valid_plots <- plotPatterns(dataList, valid_results, title_prefix = "VALID: ")
```

### Custom Styling with ggplot2

```r
library(ggplot2)

# Get base plot
base_plot <- plotPatterns(dataList, results, pattern_index = 1)

# Add custom styling
custom_plot <- base_plot +
  theme_dark() +
  labs(caption = "Custom Analysis") +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12),
    axis.title = element_text(size = 12)
  )
```

### Saving Plots

```r
# Save individual plot
ggsave("pattern_analysis.png", summary_plot, width = 12, height = 8, dpi = 300)

# Save all patterns
plots <- plotPatterns(dataList, results)
if (is.list(plots)) {
  for (i in 1:length(plots)) {
    ggsave(paste0("pattern_", i, ".png"), plots[[i]], 
           width = 10, height = 6, dpi = 300)
  }
}
```

## Pattern Recognition Logic

### SHS (Head and Shoulders) - Bearish Pattern

Structure: Pre-point → Left Shoulder → Left Trough → Head → Right Trough → Right Shoulder

- **Head**: Highest point (peak)
- **Shoulders**: Lower peaks on either side of head
- **Neckline**: Connects the two troughs (support level)
- **Breakout**: Price breaks below neckline (bearish signal)

### iSHS (inverse Head and Shoulders) - Bullish Pattern

Structure: Pre-point → Left Shoulder → Left Peak → Head → Right Peak → Right Shoulder

- **Head**: Lowest point (trough)  
- **Shoulders**: Higher troughs on either side of head
- **Neckline**: Connects the two peaks (resistance level)
- **Breakout**: Price breaks above neckline (bullish signal)

## Troubleshooting

### Common Issues

1. **No patterns detected**: Check that your PIP data contains enough points and that the time series has sufficient volatility

2. **Missing pattern points**: The plotting function reconstructs pattern structure from the results. If pattern points seem incorrect, verify the pattern detection results

3. **Neckline not showing**: Neckline calculation requires valid trough/peak points. Check that the pattern structure is complete

4. **Package dependencies**: Ensure ggplot2, dplyr, and gridExtra are installed

### Data Format Requirements

Your `dataList` should follow this structure:

```r
dataList <- list(
  TSData = list(
    DATE = numeric_vector_of_dates_or_indices,
    PRICE = numeric_vector_of_prices
  ),
  PIPData = integer_vector_of_pip_indices  # 1-based R indices
)
```

## Examples

See `examples/plotting_example.R` for complete working examples demonstrating all plotting functionality.

## Integration with Pattern Detection Functions

The plotting functions work with results from:

- `twoRuns()`
- `FastFindII()`
- `FastFindII_chaosRegin()`
- Any function returning the standard pattern result format

Expected result format:
```r
list(
  patternInfo.PatternName = character_vector,
  patternInfo.validPattern = logical_vector,
  patternInfo.firstIndexinPrePro = integer_vector,
  patternInfo.firstIndexinOriginal = integer_vector,
  patternInfo.breakoutIndexinOrig = integer_vector,
  PIPlvl = integer_vector
)
``` 