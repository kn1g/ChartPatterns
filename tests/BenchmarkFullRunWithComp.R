# Benchmark & Correctness script for ChartPatterns package functions

library(ChartPatterns)
library(microbenchmark)
library(ggplot2)
library(dplyr)

# --- Load data ---
USAll_withPIPs <- readRDS("~/Downloads/USAll_withPIPs.rds")
dataN   <- sample(c(1:length(USAll_withPIPs )),1)# "88068M" "1777" <- INTERESSANTE LANGE SERIE
indices <- sort(USAll_withPIPs[[dataN]]$PIPData)
PRICE   <- USAll_withPIPs[[dataN]]$TSData$PRICE
DATE    <- USAll_withPIPs[[dataN]]$TSData$DATE
dataList <- list(
  TSData  = list(DATE = DATE, PRICE = PRICE),
  PIPData = USAll_withPIPs[[dataN]]$PIPData
)

dataList_sortedPIPs <- list(
  TSData  = list(DATE = DATE, PRICE = PRICE),
  PIPData = indices
)

dataList_ZeroBased <- list(
  TSData  = list(DATE = DATE, PRICE = PRICE),
  PIPData = indices - 1L
)
dataList_sortedPIPs_zeroBased <- list(
  TSData  = list(DATE = DATE, PRICE = PRICE),
  PIPData = indices - 1L
)

print(dataN)

compPatSetsSam <- function(y,   # dataframe
                           colPairOne,
                           colPairTwo) # columnnames to compare
                           {
  
  duplis <- which( ! duplicated(y[,colPairOne] )  ) 
  outp <- y[duplis,]
  if(length(colPairTwo) > 0){
    duplis <- which( ! duplicated(outp[,colPairTwo] )  ) 
    outp <- outp[duplis,]
  }
  outp <- outp[,c("patternInfo.firstIndexinPrePro" ,
                  "patternInfo.firstIndexinOriginal" ,
                  "patternInfo.breakoutIndexinOrig",
                  "patternInfo.validPattern",
                  "PIPlvl")]
  return(outp)
  
}

# use like
# compPatSetsSam(res1, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))

# pat11 <- bind_rows(res1)
# pat22 <- bind_rows(res2)
# pat33 <- bind_rows(res3)
# pat44 <- bind_rows(res4)
# pat55 <- bind_rows(res5)
# pat66 <- bind_rows(res6)
# pat77 <- bind_rows(res7)
# 
# pat111 <-compPatSetsSam(pat11, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), NULL)
# pat222 <-compPatSetsSam(pat22, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))
# pat333 <-compPatSetsSam(pat33, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))
# pat444 <-compPatSetsSam(pat44, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))
# pat555 <-compPatSetsSam(pat55, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))
# pat666 <-compPatSetsSam(pat66, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))
# pat777 <-compPatSetsSam(pat77, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))
# 
# 
# dim(pat111)
# dim(pat222)
# dim(pat333)
# dim(pat444)
# dim(pat555)
# dim(pat666)
# dim(pat777)
# 
# dim(pat111[which(pat111$patternInfo.validPattern),])
# dim(pat222[which(pat222$patternInfo.validPattern),])
# dim(pat333[which(pat333$patternInfo.validPattern),])
# dim(pat444[which(pat444$patternInfo.validPattern),])
# dim(pat555[which(pat555$patternInfo.validPattern),])
# dim(pat666[which(pat666$patternInfo.validPattern),])
# dim(pat777[which(pat777$patternInfo.validPattern),])

# --- 1) Benchmark performance ---
benchmark_results <- microbenchmark(

  # fastPatternRexOptimized  = { res1 <- fastPatternRexOptimized(dataList_sortedPIPs )},
  # incrementalOnePass    = { res2 <- incrementalOnePass(dataList) },
  # FastFindII_chaos    = { res3 <- helpPatternRex(dataList,    FastFindII_chaosRegin) },
  #fastFind_chaos      = { res4 <- helpPatternRex(dataList,    fastFind_chaosRegin) },
  # UltraFastFind       = { res5 <- helpPatternRex(dataList,    UltraFastFind) },
  # fastDetectSHSiSHS   = { res6 <- helpPatternRex(dataList,    fastDetectSHSiSHS) },
  # anotherShittyVersion         = { res7 <- anotherShittyVersion(dataList) },
  # detectSHSPatterns_111  = { res8 <- detectSHSPatterns_111(dataList)},
  
  # incrementalOnePass_IV  = { res9 <- incrementalOnePass_IV(dataList_sortedPIPs)},
  # debug_incrementalOnePass  = { res10 <- debug_incrementalOnePass(dataList_sortedPIPs)},
  # fastFind_chaosRegin  = { res12 <- helpPatternRex(dataList,    FastFindII_chaosRegin)},
  # FastFindII          = { res13 <- helpPatternRex(dataList,    FastFindII) }, 
  # fastFind          = { res14 <- helpPatternRex(dataList,    fastFind) }, 
  # FastFindII_chaosRegin          = { res14 <- helpPatternRex(dataList,    FastFindII_chaosRegin) },
  # fastPatternRexOptimized_bkp  = { res15 <- fastPatternRexOptimized_bkp(dataList)},
  # findPatterns        = { res16 <- helpPatternRex(dataList,    findPatterns) },
  # fastCompletePatternScan  = { res17 <- incrementalSingleApproachIII(dataList_sortedPIPs)},
  
  twoRuns  = { res18 <- twoRuns(dataList) },
  twoRunsOpt = { res19 <- twoRuns_optimized(dataList) },
  

  times = 5
)

print(benchmark_results)
autoplot(benchmark_results) +
  ggtitle("Performance Comparison of Pattern Detection Functions") +
  theme_minimal()

pat11 <- bind_rows(res1)
pat33 <- bind_rows(res3)
pat44 <- bind_rows(res4)
pat55 <- bind_rows(res5)
pat66 <- bind_rows(res6)
pat77 <- bind_rows(res7)
pat88 <- bind_rows(res8)
pat18 <- bind_rows(res18)

pat111 <-compPatSetsSam(pat11, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), NULL)
#pat222 <-compPatSetsSam(pat22, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))
pat333 <-compPatSetsSam(pat33, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))
pat444 <-compPatSetsSam(pat44, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))
pat555 <-compPatSetsSam(pat55, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))
pat666 <-compPatSetsSam(pat66, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))
pat777 <-compPatSetsSam(pat77, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))
pat888 <-compPatSetsSam(pat88, c("patternInfo.PatternName","patternInfo.firstIndexinOriginal"), c("patternInfo.PatternName", "patternInfo.breakoutIndexinOrig"))


# pat555$PIPlvl <- pat555$PIPlvl +1
# pat666$PIPlvl <- pat666$PIPlvl +1
# pat777$PIPlvl <- pat777$PIPlvl +1
# pat888$PIPlvl <- pat888$PIPlvl +1
# 
# pat777$patternInfo.breakoutIndexinOrig <- pat777$patternInfo.breakoutIndexinOrig - 1
# pat777$patternInfo.firstIndexinPrePro <- pat777$patternInfo.firstIndexinPrePro + 1
# pat888$PIPlvl <- pat888$PIPlvl -7
# 
# 
# pat888$patternInfo.firstIndexinPrePro <- pat888$patternInfo.firstIndexinPrePro + 1
# pat888$patternInfo.breakoutIndexinOrig <- pat888$patternInfo.breakoutIndexinOrig - 1
# 
# pat111$patternInfo.firstIndexinPrePro <- pat111$patternInfo.firstIndexinPrePro + 1
# pat111$patternInfo.breakoutIndexinOrig <- pat111$patternInfo.breakoutIndexinOrig - 1
# pat111$PIPlvl <- pat111$PIPlvl + 1
# 
# pat222$patternInfo.firstIndexinPrePro <- pat222$patternInfo.firstIndexinPrePro + 1
# pat222$patternInfo.breakoutIndexinOrig <- pat222$patternInfo.breakoutIndexinOrig - 1
# pat222$PIPlvl <- pat222$PIPlvl + 1

print(dim(pat111))
print(dim(pat222))
print(dim(pat333))
print(dim(pat444))
print(dim(pat555))
print(dim(pat666))
print(dim(pat777))
print(dim(pat888))

print(head(pat111))
print(head(pat222))
print(head(pat333))
print(head(pat444))
print(head(pat555))
print(head(pat666))
print(head(pat777))
print(head(pat888))


print(dim(pat111[which(pat111$patternInfo.validPattern),]))
print(dim(pat222[which(pat222$patternInfo.validPattern),]))
print(dim(pat333[which(pat333$patternInfo.validPattern),]))
print(dim(pat444[which(pat444$patternInfo.validPattern),]))
print(dim(pat555[which(pat555$patternInfo.validPattern),]))
print(dim(pat666[which(pat666$patternInfo.validPattern),]))
print(dim(pat777[which(pat777$patternInfo.validPattern),]))
print(dim(pat888[which(pat888$patternInfo.validPattern),]))

# --- 3) Check that *all* result sets are identical ---
all_sets <- list(
  incrementalSingleApproachII      = pat111,
  FastFindII      = pat222,
  FastFindII_chaos= pat333,
  fastFind_chaos  = pat444,
  UltraFastFind   = pat555,
  fastDetectSHSiSHS = pat666,
  incremental       = pat777,
  incrementalOnePass     = pat888
  
)

baseline <- all_sets[[2]]
mismatches <- lapply(names(all_sets), function(nm) {
  df <- all_sets[[nm]]
  if (!setequal(baseline, df)) {
    list(
      method  = nm,
      extra   = anti_join(df,       baseline, by = names(baseline)),
      missing = anti_join(baseline, df,       by = names(baseline))
    )
  } else NULL
})
mismatches <- Filter(Negate(is.null), mismatches)

if (length(mismatches) == 0) {
  cat("✅ All methods returned exactly the same patterns.\n")
} else {
  cat("❌ Discrepancies found:\n")
  for (x in mismatches) {
    cat(" * ", x$method, "\n")
    if (nrow(x$extra)   > 0) { cat("   – Extra in      ", x$method, ":\n"); print(x$extra) }
    if (nrow(x$missing) > 0) { cat("   – Missing from  ", x$method, ":\n"); print(x$missing) }
  }
}

