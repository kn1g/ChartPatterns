library(dplyr)

dedupe_patterns_independent <- function(df) {
  # helper to pick one "best" row from a tiny df:
  pick_best <- function(d) {
    # if any are valid, drop the invalids
    if (any(d$patternInfo.validPattern, na.rm = TRUE)) {
      d <- filter(d, patternInfo.validPattern)
    }
    # then keep the row(s) with minimal PIPlvl, break ties by taking the first
    d %>%
      filter(PIPlvl == min(PIPlvl, na.rm = TRUE)) %>%
      slice(1)
  }
  
  df2 <- df %>% mutate(.row_id = row_number())
  
  # winners by the first‐index rule
  keep1 <- df2 %>%
    group_by(patternInfo.PatternName, patternInfo.firstIndexinOriginal) %>%
    group_modify(~ pick_best(.x)) %>%
    pull(.row_id)
  
  # FIXED: winners by the breakout‐index rule - ONLY for valid patterns with non-NA breakout
  # Invalid patterns (NA breakout) are kept separate and don't compete with each other
  valid_patterns <- df2 %>% 
    filter(!is.na(patternInfo.breakoutIndexinOrig))
  
  if (nrow(valid_patterns) > 0) {
    keep2_valid <- valid_patterns %>%
      group_by(patternInfo.PatternName, patternInfo.breakoutIndexinOrig) %>%
      group_modify(~ pick_best(.x)) %>%
      pull(.row_id)
  } else {
    keep2_valid <- integer(0)
  }
  
  # For invalid patterns (NA breakout), we don't apply breakout-index deduplication
  # They only need to pass the first-index rule
  invalid_patterns <- df2 %>% 
    filter(is.na(patternInfo.breakoutIndexinOrig))
  
  keep2_invalid <- invalid_patterns %>% pull(.row_id)
  
  # Combine both sets
  keep2 <- c(keep2_valid, keep2_invalid)
  
  # only rows that won *both* pass‐1 and pass‐2 survive
  df2 %>%
    filter(.row_id %in% keep1, .row_id %in% keep2) %>%
    select(-.row_id)
}

# Test the function
cat("Fixed deduplication function created.\n")
cat("Key changes:\n")
cat("1. Invalid patterns (NA breakout) don't compete with each other on breakout index\n")
cat("2. Only valid patterns with actual breakout indices are deduplicated by breakout\n")
cat("3. Invalid patterns only need to pass the start-index deduplication\n") 