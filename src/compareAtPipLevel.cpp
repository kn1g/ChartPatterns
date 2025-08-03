#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include <iomanip>
#include <string>
using namespace Rcpp;

// Forward declarations for existing functions
List FastFindII_chaosRegin(IntegerVector PrePro_indexFilter,
                             NumericVector Original_times,
                             NumericVector Original_prices,
                             bool debug = false);
List twoRuns(const List& dataList);
IntegerVector FindTurningPoints(NumericVector data);

// [[Rcpp::export]]
List compareAtPipLevel(const List& dataList, int pipLevel) {
  // Unpack inputs
  List ts             = dataList["TSData"];
  NumericVector times = ts["DATE"];
  NumericVector prices= ts["PRICE"];
  IntegerVector rawPIPs = dataList["PIPData"];

  int M = rawPIPs.size();
  if (pipLevel < 2 || pipLevel >= M) {
    stop("pipLevel must be between 2 and number_of_PIPs-1");
  }

  // Build prefixes - FastFind expects 0-based indices into the original time series
  int prefixLen = pipLevel + 1;
  IntegerVector pipPrefixOne(prefixLen);
  IntegerVector fastFindIndices(prefixLen);
  
  for (int i = 0; i < prefixLen; ++i) {
    pipPrefixOne[i] = rawPIPs[i];         // keep 1-based for twoRuns
    fastFindIndices[i] = rawPIPs[i] - 1;  // convert to 0-based for FastFind
  }
  
  // Sort the indices for FastFind (as done in helpPatternRex)
  std::sort(fastFindIndices.begin(), fastFindIndices.end());

  // Debug output to show what we're passing to FastFind
  Rcout << "\n=== FastFind Input Debug ===" << std::endl;
  Rcout << "PIP level: " << pipLevel << std::endl;
  Rcout << "Original PIPs (1-based): ";
  for (int i = 0; i < prefixLen; ++i) {
    if (i > 0) Rcout << ", ";
    Rcout << rawPIPs[i];
  }
  Rcout << std::endl;
  Rcout << "FastFind indices (0-based, sorted): ";
  for (int i = 0; i < prefixLen; ++i) {
    if (i > 0) Rcout << ", ";
    Rcout << fastFindIndices[i];
  }
  Rcout << std::endl;
  Rcout << "Corresponding prices: ";
  for (int i = 0; i < prefixLen; ++i) {
    if (i > 0) Rcout << ", ";
    Rcout << prices[fastFindIndices[i]];
  }
  Rcout << std::endl;
  Rcout << "Times vector size: " << times.size() << ", Prices vector size: " << prices.size() << std::endl;
  Rcout << "=====================================" << std::endl;

  // Apply turning point filtering to FastFind (like helpPatternRex does)
  Rcout << "Applying turning point filtering to FastFind (like helpPatternRex)" << std::endl;
  IntegerVector turningPoints = FindTurningPoints(prices[fastFindIndices]);
  IntegerVector filteredIndices = fastFindIndices[turningPoints - 1]; // -1 because FindTurningPoints returns 1-based
  
  Rcout << "Original FastFind indices: " << fastFindIndices.size() << " points" << std::endl;
  Rcout << "After turning point filtering: " << filteredIndices.size() << " points" << std::endl;

  // FastFind on filtered indices (like helpPatternRex does)
  List chaosRes;
  DataFrame chaosInfo;
  int n1 = 0;
  
  if (filteredIndices.size() >= 7) {
    chaosRes = FastFindII_chaosRegin(filteredIndices, times, prices, false);
    
    // Check if FastFind returned valid results
    if (chaosRes.size() > 0 && chaosRes.containsElementNamed("patternInfo")) {
      chaosInfo = as<DataFrame>(chaosRes["patternInfo"]);
      n1 = chaosInfo.nrows();
      chaosInfo["pipLevel"] = IntegerVector(n1, pipLevel);
      chaosInfo["method"]   = CharacterVector(n1, "FastFind");
    } else {
      // FastFind returned empty or invalid results
      n1 = 0;
    }
  } else {
    // Not enough turning points
    n1 = 0;
  }

  // Extract twoRuns logic for single PIP level (not incremental)
  // We need to process only the same window that FastFind sees
  Rcout << "Processing twoRuns logic on single PIP level..." << std::endl;
  
  // Convert to 0-based for internal processing
  std::vector<int> rawP(prefixLen);
  for (int i = 0; i < prefixLen; ++i) {
    rawP[i] = pipPrefixOne[i] - 1; // Convert to 0-based
  }
  
  // Sort the PIPs (like twoRuns does internally)
  std::sort(rawP.begin(), rawP.end());
  
  // Build the active PIPs array (this is what twoRuns would have at this level)
  std::vector<int> activePIPs = rawP; // All PIPs up to this level
  
  // Now apply twoRuns pattern detection logic on this single window
  std::vector<std::string> twoRuns_patterns;
  std::vector<std::vector<int>> twoRuns_pivots;
  std::vector<bool> twoRuns_valid;
  std::vector<int> twoRuns_breakouts;
  
  // Extract the pattern detection logic from twoRuns
  int activeSize = activePIPs.size();
  if (activeSize >= 6) {
    const int* __restrict activePipPtr = &activePIPs[0];
    
    // Flat-skipping neighbor finder (from twoRuns)
    auto skipFlatLeftmost = [&](int pos) {
      double v = prices[activePipPtr[pos]];
      while (pos > 0 && prices[activePipPtr[pos - 1]] == v) {
        --pos;
      }
      return pos;
    };
    
    // Local-extremum test (from twoRuns)
    auto isLocalExtremum = [&](int pos) {
      int left = pos - 1;
      int right = pos + 1;
      if (left < 0 || right >= activeSize) return true;
      double price = prices[activePipPtr[pos]];
      double pleft = prices[activePipPtr[left]];
      double pright = prices[activePipPtr[right]];
      return (price > pleft && price > pright) || (price < pleft && price < pright);
    };
    
    // Find all extrema in the current window
    std::vector<int> windowExtrema;
    for (int pos = 0; pos < activeSize; ++pos) {
      int canon = skipFlatLeftmost(pos);
      if (isLocalExtremum(canon)) {
        windowExtrema.push_back(canon);
      }
    }
    
    // Remove duplicates
    std::sort(windowExtrema.begin(), windowExtrema.end());
    windowExtrema.erase(std::unique(windowExtrema.begin(), windowExtrema.end()), windowExtrema.end());
    
    int E = windowExtrema.size();
    if (E >= 6) {
      // Pattern detection on each 6-extrema block
      for (int start = 0; start <= E - 6; ++start) {
        int w0 = activePipPtr[windowExtrema[start + 0]];
        int w1 = activePipPtr[windowExtrema[start + 1]];
        int w2 = activePipPtr[windowExtrema[start + 2]];
        int w3 = activePipPtr[windowExtrema[start + 3]];
        int w4 = activePipPtr[windowExtrema[start + 4]];
        int w5 = activePipPtr[windowExtrema[start + 5]];
        
        // Safety check: ensure all indices are within bounds
        if (w0 < 0 || w0 >= (int)times.size() || w1 < 0 || w1 >= (int)times.size() ||
            w2 < 0 || w2 >= (int)times.size() || w3 < 0 || w3 >= (int)times.size() ||
            w4 < 0 || w4 >= (int)times.size() || w5 < 0 || w5 >= (int)times.size()) {
          continue;
        }
        
        // Neckline calculation
        double t2 = times[w2], p2 = prices[w2];
        double t4 = times[w4], p4 = prices[w4];
        double dt = t4 - t2, dp = p4 - p2;
        double slope, intercept;
        if (dp == 0.0) {
          slope = 0.0;
          intercept = p2;
        } else if (dt == 0.0) {
          continue; // invalid
        } else {
          slope = dp / dt;
          intercept = p2 - slope * t2;
        }
        
        // Pattern validation
        double y0 = prices[w0], y1 = prices[w1], y3 = prices[w3], y5 = prices[w5];
        double tt0 = times[w0], tt1 = times[w1], tt5 = times[w5];
        double neck0 = slope * tt0 + intercept;
        double neck1 = slope * tt1 + intercept;
        double neck5 = slope * tt5 + intercept;
        
        // SHS pattern check
        bool shs = (y0 < y1) && (y0 < p2) && (y1 < y3) && (y5 < y3) &&
                   (y5 > neck5) && (y1 > neck1) && (y0 < neck0);
        
        // iSHS pattern check  
        bool ish = (y0 > y1) && (y0 > p2) && (y1 > y3) && (y5 > y3) &&
                   (y5 < neck5) && (y1 < neck1) && (y0 > neck0);
        
        if (shs || ish) {
          twoRuns_patterns.push_back(shs ? "SHS" : "iSHS");
          twoRuns_pivots.push_back({w0+1, w1+1, w2+1, w3+1, w4+1, w5+1}); // Convert to 1-based
          twoRuns_valid.push_back(false); // Will be updated with breakout detection
          twoRuns_breakouts.push_back(NA_INTEGER);
        }
      }
    }
  }
  
  // Create DataFrame for twoRuns results (single level only)
  int n2 = twoRuns_patterns.size();
  CharacterVector names2(n2);
  LogicalVector valid2(n2);
  IntegerVector br2(n2);
  IntegerVector two_i0(n2), two_i1(n2), two_i2(n2), two_i3(n2), two_i4(n2), two_i5(n2);
  
  for (int i = 0; i < n2; ++i) {
    names2[i] = twoRuns_patterns[i];
    valid2[i] = twoRuns_valid[i];
    br2[i] = twoRuns_breakouts[i];
    two_i0[i] = twoRuns_pivots[i][0];
    two_i1[i] = twoRuns_pivots[i][1];
    two_i2[i] = twoRuns_pivots[i][2];
    two_i3[i] = twoRuns_pivots[i][3];
    two_i4[i] = twoRuns_pivots[i][4];
    two_i5[i] = twoRuns_pivots[i][5];
  }
  
  DataFrame twoInfo = DataFrame::create(
    Named("PatternName") = names2,
    Named("validPattern") = valid2,
    Named("breakoutIndexinOrig") = br2,
    Named("index0") = two_i0,
    Named("index1") = two_i1,
    Named("index2") = two_i2,
    Named("index3") = two_i3,
    Named("index4") = two_i4,
    Named("index5") = two_i5
  );

  // Add pipLevel and method columns
  twoInfo["pipLevel"] = IntegerVector(n2, pipLevel);
  twoInfo["method"]   = CharacterVector(n2, "twoRuns");

    // Disagreement check: compare pattern recognition results
  bool hasDisagreement = false;
  std::string disagreementReason = "";
  
  if (n1 != n2) {
    hasDisagreement = true;
    disagreementReason = "Different number of patterns found";
    
    // DEBUG: Run FastFind with debug to see why patterns are missed
    Rcout << "\n=== DEBUG: Running FastFind with debug output to see why patterns are missed ===" << std::endl;
    List debugRes = FastFindII_chaosRegin(filteredIndices, times, prices, true);
    Rcout << "=== END DEBUG ===" << std::endl;
  } else if (n1 > 0) {
    // Compare each pattern found - only if we have valid FastFind results
    if (chaosRes.size() > 0 && chaosRes.containsElementNamed("patternInfo") && chaosRes.containsElementNamed("Features2")) {
      CharacterVector names1 = chaosInfo["PatternName"];
      IntegerVector br1      = chaosInfo["breakoutIndexinOrig"];
      
      CharacterVector names2 = twoInfo["PatternName"];
      IntegerVector br2      = twoInfo["breakoutIndexinOrig"];
      
      // Extract pivot indices for comparison
      DataFrame features2_chaos = as<DataFrame>(chaosRes["Features2"]);
      IntegerVector chaos_i0 = features2_chaos["index0"];
      IntegerVector chaos_i1 = features2_chaos["index1"];
      IntegerVector chaos_i2 = features2_chaos["index2"];
      IntegerVector chaos_i3 = features2_chaos["index3"];
      IntegerVector chaos_i4 = features2_chaos["index4"];
      IntegerVector chaos_i5 = features2_chaos["index5"];
      
      IntegerVector two_i0 = twoInfo["index0"];
      IntegerVector two_i1 = twoInfo["index1"];
      IntegerVector two_i2 = twoInfo["index2"];
      IntegerVector two_i3 = twoInfo["index3"];
      IntegerVector two_i4 = twoInfo["index4"];
      IntegerVector two_i5 = twoInfo["index5"];
    
    for (int i = 0; i < n1; ++i) {
      // Check pattern type
      if (names1[i] != names2[i]) {
        hasDisagreement = true;
        disagreementReason = "Pattern type mismatch";
        break;
      }
      
      // Check pivot indices (the 6-point pattern)
      if (chaos_i0[i] != two_i0[i] || chaos_i1[i] != two_i1[i] || 
          chaos_i2[i] != two_i2[i] || chaos_i3[i] != two_i3[i] || 
          chaos_i4[i] != two_i4[i] || chaos_i5[i] != two_i5[i]) {
        hasDisagreement = true;
        disagreementReason = "Pivot indices mismatch";
        break;
      }
    }
    } else {
      // FastFind results are invalid or empty, but twoRuns found patterns
      hasDisagreement = true;
      disagreementReason = "FastFind returned invalid results while twoRuns found patterns";
    }
  }
  
  if (hasDisagreement) {
    Rcout << "\n" << std::string(80, '=') << std::endl;
    Rcout << "*** DISAGREEMENT DETECTED at PIP level " << pipLevel << " ***" << std::endl;
    Rcout << "Reason: " << disagreementReason << std::endl;
    Rcout << std::string(80, '=') << std::endl;
  } else {
    Rcout << "\n" << std::string(80, '=') << std::endl;
    Rcout << "*** AGREEMENT DETECTED at PIP level " << pipLevel << " ***" << std::endl;
    Rcout << "Both algorithms found " << n1 << " patterns with matching 6-point indices" << std::endl;
        Rcout << std::string(80, '=') << std::endl;
  }
  
  // Show the PIP prefix being compared (always show this)
    Rcout << "\nPIP prefix (1-based): ";
    for (int i = 0; i < prefixLen; ++i) {
      if (i > 0) Rcout << ", ";
      Rcout << pipPrefixOne[i];
    }
    Rcout << std::endl;
    
    // Show corresponding prices (using FastFind indices)
    Rcout << "Prices: ";
    for (int i = 0; i < prefixLen; ++i) {
      if (i > 0) Rcout << ", ";
      Rcout << prices[fastFindIndices[i]];
    }
    Rcout << std::endl;
    
    // Format FastFind results as table
    if (n1 > 0) {
      Rcout << "\n" << std::string(80, '-') << std::endl;
      Rcout << "FASTFIND RESULTS (" << n1 << " patterns)" << std::endl;
      Rcout << std::string(80, '-') << std::endl;
      
      // Check if columns exist before accessing
      if (chaosInfo.containsElementNamed("PatternName") && 
          chaosInfo.containsElementNamed("validPattern") && 
          chaosInfo.containsElementNamed("breakoutIndexinOrig") &&
          chaosRes.containsElementNamed("Features2")) {
        
        CharacterVector names1 = chaosInfo["PatternName"];
        LogicalVector valid1 = chaosInfo["validPattern"];
        IntegerVector br1 = chaosInfo["breakoutIndexinOrig"];
        DataFrame features2_chaos = as<DataFrame>(chaosRes["Features2"]);
        
        if (features2_chaos.containsElementNamed("index0") && 
            features2_chaos.containsElementNamed("index1") && 
            features2_chaos.containsElementNamed("index2") && 
            features2_chaos.containsElementNamed("index3") && 
            features2_chaos.containsElementNamed("index4") && 
            features2_chaos.containsElementNamed("index5")) {
          
          IntegerVector chaos_i0 = features2_chaos["index0"];
          IntegerVector chaos_i1 = features2_chaos["index1"];
          IntegerVector chaos_i2 = features2_chaos["index2"];
          IntegerVector chaos_i3 = features2_chaos["index3"];
          IntegerVector chaos_i4 = features2_chaos["index4"];
          IntegerVector chaos_i5 = features2_chaos["index5"];
          
          Rcout << std::left << std::setw(8) << "Pattern" 
                << std::setw(8) << "Valid" 
                << std::setw(12) << "Breakout" 
                << std::setw(20) << "6-Point Pivots" << std::endl;
          Rcout << std::string(80, '-') << std::endl;
          
          for (int i = 0; i < n1; ++i) {
            Rcout << std::left << std::setw(8) << std::string(names1[i])
                  << std::setw(8) << (valid1[i] ? "YES" : "NO")
                  << std::setw(12) << (br1[i] == NA_INTEGER ? "NA" : std::to_string(br1[i]))
                  << "[" << chaos_i0[i] << "," << chaos_i1[i] << "," << chaos_i2[i] 
                  << "," << chaos_i3[i] << "," << chaos_i4[i] << "," << chaos_i5[i] << "]" << std::endl;
          }
        } else {
          Rcout << "FastFind: Missing pivot index columns in Features2" << std::endl;
        }
      } else {
        Rcout << "FastFind: Missing required columns in patternInfo" << std::endl;
      }
    } else {
      Rcout << "\n" << std::string(80, '-') << std::endl;
      Rcout << "FASTFIND RESULTS (0 patterns)" << std::endl;
      Rcout << std::string(80, '-') << std::endl;
      Rcout << "No patterns found by FastFind" << std::endl;
    }
    
    // Format twoRuns results as table
    if (n2 > 0) {
      Rcout << "\n" << std::string(80, '-') << std::endl;
      Rcout << "TWORUNS RESULTS (" << n2 << " patterns)" << std::endl;
      Rcout << std::string(80, '-') << std::endl;
      
      // Check if columns exist before accessing (no prefix now)
      if (twoInfo.containsElementNamed("PatternName") && 
          twoInfo.containsElementNamed("validPattern") && 
          twoInfo.containsElementNamed("breakoutIndexinOrig") &&
          twoInfo.containsElementNamed("index0") && 
          twoInfo.containsElementNamed("index1") && 
          twoInfo.containsElementNamed("index2") && 
          twoInfo.containsElementNamed("index3") && 
          twoInfo.containsElementNamed("index4") && 
          twoInfo.containsElementNamed("index5")) {
        
        CharacterVector names2 = twoInfo["PatternName"];
        LogicalVector valid2 = twoInfo["validPattern"];
        IntegerVector br2 = twoInfo["breakoutIndexinOrig"];
        IntegerVector two_i0 = twoInfo["index0"];
        IntegerVector two_i1 = twoInfo["index1"];
        IntegerVector two_i2 = twoInfo["index2"];
        IntegerVector two_i3 = twoInfo["index3"];
        IntegerVector two_i4 = twoInfo["index4"];
        IntegerVector two_i5 = twoInfo["index5"];
        
        Rcout << std::left << std::setw(8) << "Pattern" 
              << std::setw(8) << "Valid" 
              << std::setw(12) << "Breakout" 
              << std::setw(20) << "6-Point Pivots" << std::endl;
        Rcout << std::string(80, '-') << std::endl;
        
        for (int i = 0; i < n2; ++i) {
          Rcout << std::left << std::setw(8) << std::string(names2[i])
                << std::setw(8) << (valid2[i] ? "YES" : "NO")
                << std::setw(12) << (br2[i] == NA_INTEGER ? "NA" : std::to_string(br2[i]))
                << "[" << two_i0[i] << "," << two_i1[i] << "," << two_i2[i] 
                << "," << two_i3[i] << "," << two_i4[i] << "," << two_i5[i] << "]" << std::endl;
        }
      } else {
        Rcout << "twoRuns: Missing required columns in DataFrame" << std::endl;
        // Show available column names for debugging
        CharacterVector colNames = twoInfo.names();
        Rcout << "Available columns: ";
        for (int i = 0; i < colNames.size(); ++i) {
          if (i > 0) Rcout << ", ";
          Rcout << std::string(colNames[i]);
        }
        Rcout << std::endl;
      }
    }
    
    Rcout << std::string(80, '=') << std::endl;

  // Return both sets and flag (always return, regardless of disagreement)
  return List::create(
    Named("FastFind")        = chaosInfo,
    Named("twoRuns")         = twoInfo,
    Named("hasDisagreement") = hasDisagreement
  );
}

//' @name compareAllPipLevels
//' @title Compare Pattern Recognition Algorithms Across All PIP Levels
//' @description Iterates through all PIP levels and stops at the first disagreement
//' @param dataList A list containing times and prices vectors
//' @return A list containing the first disagreement found
//' @export
// [[Rcpp::export]]
List compareAllPipLevels(const List& dataList) {
  NumericVector times = dataList["times"];
  NumericVector prices = dataList["prices"];
  
  // Find all PIPs (simple approach: every point is a PIP for testing)
  int maxPipLevel = times.size();
  
  for (int pipLevel = 7; pipLevel <= maxPipLevel; ++pipLevel) {
    Rcout << "\n=== Testing PIP level " << pipLevel << " ===" << std::endl;
    
    List result = compareAtPipLevel(dataList, pipLevel);
    bool hasDisagreement = result["hasDisagreement"];
    
    if (hasDisagreement) {
      Rcout << "\n*** FIRST DISAGREEMENT FOUND at PIP level " << pipLevel << " ***" << std::endl;
      return result;
    }
  }
  
  Rcout << "\n*** NO DISAGREEMENTS FOUND across all PIP levels ***" << std::endl;
  return List::create(Named("message") = "No disagreements found");
}
