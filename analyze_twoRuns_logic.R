# Analyze twoRuns logic step by step
# Pattern: iSHS at indices [3607, 3614, 3622, 3626, 3643, 3652]
# Prices: [19.54, 17, 17.97, 15.89, 18.33, 16.81]

library(ChartPatterns)

# Create the same synthetic data as in debug_missing_pattern.R
n_points <- 3657
synthetic_prices <- rep(20, n_points)  # Start with flat prices

# Place the pattern at the end
pattern_start <- n_points - 50
synthetic_prices[pattern_start + 0] <- 19.54  # Pre-point
synthetic_prices[pattern_start + 7] <- 17.00  # L.Shoulder  
synthetic_prices[pattern_start + 15] <- 17.97 # L.Trough
synthetic_prices[pattern_start + 19] <- 15.89 # Head
synthetic_prices[pattern_start + 36] <- 18.33 # R.Trough
synthetic_prices[pattern_start + 45] <- 16.81 # R.Shoulder

# Create synthetic PIPs that include our pattern points
synthetic_pips <- c(1, 100, 200, 300, 400, 500, 600, 700, 800, 900, 1000, 1100, 1200, 1300, 1400, 1500, 1600, 1700, 1800, 1900, 2000, 2100, 2200, 2300, 2400, 2500, 2600, 2700, 2800, 2900, 3000, 3100, 3200, 3300, 3400, 3500, pattern_start + 0, pattern_start + 7, pattern_start + 15, pattern_start + 19, pattern_start + 36, pattern_start + 45)

dataList <- list(
  TSData = list(
    DATE = 1:n_points,
    PRICE = synthetic_prices
  ),
  PIPData = synthetic_pips
)

# Pattern indices and prices
pattern_indices <- c(pattern_start + 0, pattern_start + 7, pattern_start + 15, pattern_start + 19, pattern_start + 36, pattern_start + 45)
pattern_prices <- c(19.54, 17, 17.97, 15.89, 18.33, 16.81)

cat("=== TWO RUNS LOGIC ANALYSIS ===\n")
cat("Pattern Type: iSHS\n")
cat("Indices:", paste(pattern_indices, collapse = ", "), "\n")
cat("Prices:", paste(pattern_prices, collapse = ", "), "\n")
cat("Data length:", length(dataList$TSData$PRICE), "\n")
cat("PIP count:", length(dataList$PIPData), "\n\n")

# Step 1: Check if all pattern points are in PIPs
cat("=== STEP 1: CHECKING IF PATTERN POINTS ARE IN PIPS ===\n")
for (i in 1:length(pattern_indices)) {
  in_pips <- pattern_indices[i] %in% dataList$PIPData
  cat(sprintf("Point %d (index %d, price %.2f): %s\n", 
              i, pattern_indices[i], pattern_prices[i], 
              ifelse(in_pips, "✓ IN PIPS", "✗ NOT IN PIPS")))
}
cat("\n")

# Step 2: Check if points are local extrema
cat("=== STEP 2: CHECKING LOCAL EXTREMA ===\n")
# Function to check if a point is a local extremum
isLocalExtremum <- function(prices, index) {
  if (index <= 1 || index >= length(prices)) return(TRUE)
  
  price <- prices[index]
  left_price <- prices[index - 1]
  right_price <- prices[index + 1]
  
  is_max <- price > left_price && price > right_price
  is_min <- price < left_price && price < right_price
  
  return(is_max || is_min)
}

for (i in 1:length(pattern_indices)) {
  idx <- pattern_indices[i]
  is_extremum <- isLocalExtremum(dataList$TSData$PRICE, idx)
  cat(sprintf("Point %d (index %d, price %.2f): %s\n", 
              i, idx, pattern_prices[i], 
              ifelse(is_extremum, "✓ LOCAL EXTREMUM", "✗ NOT LOCAL EXTREMUM")))
}
cat("\n")

# Step 3: Check iSHS validation criteria
cat("=== STEP 3: CHECKING iSHS VALIDATION CRITERIA ===\n")
y0 <- pattern_prices[1]  # Pre-point
y1 <- pattern_prices[2]  # L.Shoulder  
y2 <- pattern_prices[3]  # L.Trough (p2 in the formula)
y3 <- pattern_prices[4]  # Head
y4 <- pattern_prices[5]  # R.Trough (p4 in the formula)
y5 <- pattern_prices[6]  # R.Shoulder

t2 <- pattern_indices[3]  # L.Trough time
t4 <- pattern_indices[5]  # R.Trough time
p2 <- pattern_prices[3]   # L.Trough price
p4 <- pattern_prices[5]   # R.Trough price

# Calculate neckline
slope <- (p4 - p2) / (t4 - t2)
intercept <- p2 - slope * t2

t0 <- pattern_indices[1]  # Pre-point time
t1 <- pattern_indices[2]  # L.Shoulder time
t5 <- pattern_indices[6]  # R.Shoulder time

neck0 <- slope * t0 + intercept
neck1 <- slope * t1 + intercept  
neck5 <- slope * t5 + intercept

cat("Basic conditions:\n")
cat("y0 > y1: ", y0, " > ", y1, " = ", y0 > y1, "\n")
cat("y0 > p2: ", y0, " > ", y2, " = ", y0 > y2, "\n") 
cat("y1 > y3: ", y1, " > ", y3, " = ", y1 > y3, "\n")
cat("y5 > y3: ", y5, " > ", y3, " = ", y5 > y3, "\n")

cat("\nNeckline conditions:\n")
cat("y5 < neck5: ", y5, " < ", neck5, " = ", y5 < neck5, "\n")
cat("y1 < neck1: ", y1, " < ", neck1, " = ", y1 < neck1, "\n")
cat("y0 > neck0: ", y0, " > ", neck0, " = ", y0 > neck0, "\n")

all_conditions <- (y0 > y1) && (y0 > y2) && (y1 > y3) && (y5 > y3) && 
                   (y5 < neck5) && (y1 < neck1) && (y0 > neck0)

cat("\nAll iSHS conditions met: ", all_conditions, "\n\n")

# Step 4: Check twoRuns incremental processing
cat("=== STEP 4: CHECKING TWO RUNS INCREMENTAL PROCESSING ===\n")
cat("twoRuns processes PIPs incrementally. Let's check when each pattern point is added:\n")

# Sort PIPs chronologically
sorted_pips <- sort(dataList$PIPData)
pattern_pip_positions <- match(pattern_indices, sorted_pips)

for (i in 1:length(pattern_indices)) {
  pip_pos <- pattern_pip_positions[i]
  cat(sprintf("Point %d (index %d): Added at PIP position %d/%d\n", 
              i, pattern_indices[i], pip_pos, length(sorted_pips)))
}

# Check if pattern can be detected when last point is added
last_pattern_point <- pattern_indices[6]  # R.Shoulder
last_pattern_pip_pos <- pattern_pip_positions[6]

cat(sprintf("\nLast pattern point (R.Shoulder) is added at PIP position %d\n", last_pattern_pip_pos))
cat("At this point, twoRuns should have all 6 points available for pattern detection.\n\n")

# Step 5: Check sliding window constraints
cat("=== STEP 5: CHECKING SLIDING WINDOW CONSTRAINTS ===\n")
cat("twoRuns uses a ±5 extrema window around the newly added PIP.\n")

# Find the position of the last pattern point in the sorted PIPs
last_point_pip_pos <- pattern_pip_positions[6]
window_start <- max(1, last_point_pip_pos - 5)
window_end <- min(length(sorted_pips), last_point_pip_pos + 5)

cat(sprintf("When last point is added, sliding window is PIPs %d to %d\n", window_start, window_end))
cat("Pattern points in window:\n")

for (i in 1:length(pattern_indices)) {
  pip_pos <- pattern_pip_positions[i]
  in_window <- pip_pos >= window_start && pip_pos <= window_end
  cat(sprintf("  Point %d (PIP pos %d): %s\n", 
              i, pip_pos, ifelse(in_window, "✓ IN WINDOW", "✗ OUTSIDE WINDOW")))
}

# Step 6: Test with minimal dataset
cat("\n=== STEP 6: TESTING WITH MINIMAL DATASET ===\n")
# Create a minimal dataset with just the pattern points
minimal_indices <- sort(pattern_indices)
minimal_data <- list(
  TSData = list(
    DATE = 1:length(minimal_indices),
    PRICE = dataList$TSData$PRICE[minimal_indices]
  ),
  PIPData = 1:length(minimal_indices)
)

cat("Minimal dataset created with", length(minimal_indices), "points\n")
cat("Running twoRuns on minimal dataset...\n")

tryCatch({
  minimal_results <- twoRuns(minimal_data)
  cat("twoRuns found", length(minimal_results$PatternName), "patterns\n")
  
  if (length(minimal_results$PatternName) > 0) {
    cat("Patterns found:\n")
    for (i in 1:length(minimal_results$PatternName)) {
      cat(sprintf("  %d. %s\n", i, minimal_results$PatternName[i]))
    }
  }
}, error = function(e) {
  cat("Error:", e$message, "\n")
})

cat("\n=== ANALYSIS COMPLETE ===\n") 