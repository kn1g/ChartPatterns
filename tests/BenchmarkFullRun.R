# Benchmark script for ChartPatterns package functions

# Load required packages
library(ChartPatterns)
library(microbenchmark)
library(ggplot2)


USAll_withPIPs <- readRDS("~/Downloads/USAll_withPIPs.rds")

# dataN <- "32818K"
dataN <- "88068M"
indices <- USAll_withPIPs[[dataN]]$PIPData
indices <- sort(indices)
PRICE <- USAll_withPIPs[[dataN]]$TSData$PRICE
DATE <- USAll_withPIPs[[dataN]]$TSData$DATE

dataList <- list(TSData = list(DATE = DATE, PRICE = PRICE), PIPData = indices)

# Benchmark the functions
benchmark_results <- microbenchmark(
  findPatterns = {
    res1 <- ChartPatterns::helpPatternRex(dataList, findPatterns)
  },
  FastFindII = {
    res2 <- ChartPatterns::helpPatternRex(dataList,FastFindII )
  },
  FastFindII_chaosRegin = {
    res3 <- ChartPatterns::helpPatternRex(dataList, FastFindII_chaosRegin)
  },
  fastFind_chaosRegin = {
    res4 <- ChartPatterns::helpPatternRex(dataList, fastFind_chaosRegin)
  },
  UltraFastFind = {
    res5 <- ChartPatterns::helpPatternRex(dataList, UltraFastFind)
  },
  fastDetectSHSiSHS = {
    res6 <- ChartPatterns::incrementalPatternRex(dataList)
  },
  times = 2  # Number of repetitions
)

# Print summary results
print(benchmark_results)

# Plot the results
autoplot(benchmark_results) + 
  ggtitle("Performance Comparison of Pattern Detection Functions") +
  theme_minimal()

# More detailed analysis
summary_stats <- summary(benchmark_results)
print(summary_stats)

# Calculate relative performance (normalized to the fastest function)
fastest <- min(summary_stats$median)
summary_stats$relative <- summary_stats$median / fastest
print(summary_stats[order(summary_stats$median), c("expr", "median", "relative")])

# Save the plot if needed
# ggsave("pattern_detection_benchmark.png", width = 10, height = 6)