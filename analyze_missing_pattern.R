# Simple analysis of the missing pattern
# Pattern 59 (FastFind only): iSHS at indices [3524,3531,3539,3543,3560,3569]
# Prices: [19.54,17,17.97,15.89,18.33,16.81]

cat("=== ANALYSIS OF MISSING PATTERN ===\n")
cat("Pattern Type: iSHS\n")
cat("Indices: [3524,3531,3539,3543,3560,3569]\n")
cat("Prices: [19.54,17,17.97,15.89,18.33,16.81]\n\n")

# The pattern points in order:
# 1. Pre-point (3524): 19.54
# 2. L.Shoulder (3531): 17.00  
# 3. L.Trough (3539): 17.97
# 4. Head (3543): 15.89
# 5. R.Trough (3560): 18.33
# 6. R.Shoulder (3569): 16.81

cat("Pattern Structure Analysis:\n")
cat("1. Pre-point (3524): 19.54\n")
cat("2. L.Shoulder (3531): 17.00\n") 
cat("3. L.Trough (3539): 17.97\n")
cat("4. Head (3543): 15.89\n")
cat("5. R.Trough (3560): 18.33\n")
cat("6. R.Shoulder (3569): 16.81\n\n")

# Check iSHS validation criteria from twoRuns:
# bool ish = (y0 > y1) & (y0 > p2) & (y1 > y3) & (y5 > y3)
#          & (y5 < neck5) & (y1 < neck1) & (y0 > neck0);

y0 <- 19.54  # Pre-point
y1 <- 17.00  # L.Shoulder  
y2 <- 17.97  # L.Trough (p2 in the formula)
y3 <- 15.89  # Head
y4 <- 18.33  # R.Trough (p4 in the formula)
y5 <- 16.81  # R.Shoulder

cat("iSHS Validation Check:\n")
cat("y0 > y1: ", y0, " > ", y1, " = ", y0 > y1, "\n")
cat("y0 > p2: ", y0, " > ", y2, " = ", y0 > y2, "\n") 
cat("y1 > y3: ", y1, " > ", y3, " = ", y1 > y3, "\n")
cat("y5 > y3: ", y5, " > ", y3, " = ", y5 > y3, "\n")

# Calculate neckline (connects L.Trough and R.Trough)
# Neckline: price = slope * time + intercept
# slope = (p4 - p2) / (t4 - t2)
# intercept = p2 - slope * t2

t2 <- 3539  # L.Trough time
t4 <- 3560  # R.Trough time
p2 <- 17.97 # L.Trough price
p4 <- 18.33 # R.Trough price

slope <- (p4 - p2) / (t4 - t2)
intercept <- p2 - slope * t2

cat("\nNeckline Calculation:\n")
cat("Slope: ", slope, "\n")
cat("Intercept: ", intercept, "\n")

# Calculate neckline values at pattern points
t0 <- 3524  # Pre-point time
t1 <- 3531  # L.Shoulder time
t5 <- 3569  # R.Shoulder time

neck0 <- slope * t0 + intercept
neck1 <- slope * t1 + intercept  
neck5 <- slope * t5 + intercept

cat("\nNeckline Values:\n")
cat("neck0 (at pre-point): ", neck0, "\n")
cat("neck1 (at L.Shoulder): ", neck1, "\n")
cat("neck5 (at R.Shoulder): ", neck5, "\n")

cat("\nRemaining iSHS Validation:\n")
cat("y5 < neck5: ", y5, " < ", neck5, " = ", y5 < neck5, "\n")
cat("y1 < neck1: ", y1, " < ", neck1, " = ", y1 < neck1, "\n")
cat("y0 > neck0: ", y0, " > ", neck0, " = ", y0 > neck0, "\n")

# Check if all conditions are met
condition1 <- y0 > y1
condition2 <- y0 > y2  
condition3 <- y1 > y3
condition4 <- y5 > y3
condition5 <- y5 < neck5
condition6 <- y1 < neck1
condition7 <- y0 > neck0

all_conditions <- condition1 && condition2 && condition3 && condition4 && 
                  condition5 && condition6 && condition7

cat("\n=== FINAL RESULT ===\n")
cat("All iSHS conditions met: ", all_conditions, "\n")

if (all_conditions) {
  cat("✓ Pattern should be detected by twoRuns\n")
} else {
  cat("✗ Pattern fails twoRuns validation\n")
  cat("Failed conditions:\n")
  if (!condition1) cat("  - y0 > y1\n")
  if (!condition2) cat("  - y0 > p2\n") 
  if (!condition3) cat("  - y1 > y3\n")
  if (!condition4) cat("  - y5 > y3\n")
  if (!condition5) cat("  - y5 < neck5\n")
  if (!condition6) cat("  - y1 < neck1\n")
  if (!condition7) cat("  - y0 > neck0\n")
}

cat("\n=== TWO RUNS PROCESSING ANALYSIS ===\n")
cat("twoRuns processes PIPs incrementally and requires:\n")
cat("1. Points to be local extrema (local maxima/minima)\n")
cat("2. Pattern to be detected when a new PIP is added\n")
cat("3. Sliding window around the newly added PIP\n\n")

cat("Possible reasons twoRuns missed this pattern:\n")
cat("1. One or more of the 6 points may not be local extrema\n")
cat("2. The pattern may not be detected in the sliding window when the last PIP (3569) is added\n")
cat("3. The pattern may be filtered out by twoRuns' additional criteria\n")
cat("4. The pattern may be detected but then invalidated during breakout detection\n") 