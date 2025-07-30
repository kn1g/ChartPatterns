#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include <string>
using namespace Rcpp;

// Forward declaration for chaos regin
Rcpp::List FastFindII_chaosRegin(IntegerVector PrePro_indexFilter,
                                 NumericVector Original_times,
                                 NumericVector Original_prices,
                                 bool debug = false);

// Forward declaration for twoRuns
DataFrame twoRuns(const List& dataList);

// [[Rcpp::export]]
DataFrame checkPatternRecognitionAgreement(const List& dataList) {
    List ts             = dataList["TSData"];
    NumericVector times = ts["DATE"];
    NumericVector prices= ts["PRICE"];
    IntegerVector rawPIPs = dataList["PIPData"];
  
    int M = rawPIPs.size();
    std::vector<int> rawP(M);
    for (int i = 0; i < M; ++i) rawP[i] = rawPIPs[i] - 1; // R 1-based -> C++ 0-based
  
    const double* __restrict timesPtr  = &times[0];
    const double* __restrict pricesPtr = &prices[0];
  
    std::vector<int> activePIPs;
    activePIPs.reserve(M);
    activePIPs.push_back(rawP[0]);
    activePIPs.push_back(rawP[1]);
  
    for (int z = 2; z < M; ++z) {
      int newPipIndex = rawP[z];

      // add to active pip
      auto insertPos = std::lower_bound(activePIPs.begin(), activePIPs.end(), newPipIndex);
      int newPipPosition = insertPos - activePIPs.begin();
      activePIPs.insert(insertPos, newPipIndex);
  
      int activeSize = activePIPs.size();
      if (activeSize < 6) continue;
      const int* __restrict activePipPtr = &activePIPs[0];
  
      auto skipFlatLeftmost = [&](int pos) {
        double v = pricesPtr[ activePipPtr[pos] ];
        while (pos > 0 && pricesPtr[ activePipPtr[pos - 1] ] == v) --pos;
        return pos;
      };
  
      auto isLocalExtremum = [&](int pos) {
        int left  = pos - 1;
        int right = pos + 1;
        if (left < 0 || right >= activeSize) return true;
        double price = pricesPtr[ activePipPtr[pos] ];
        double pleft = pricesPtr[ activePipPtr[left] ];
        double pright = pricesPtr[ activePipPtr[right] ];
        return (price > pleft && price > pright) || (price < pleft && price < pright);
      };
  
      int canonicalNewPos = skipFlatLeftmost(newPipPosition);
      if (canonicalNewPos != newPipPosition) continue;
      if (!isLocalExtremum(canonicalNewPos)) continue;
  
      std::vector<int> windowExtrema;
      windowExtrema.reserve(11);
      std::vector<int> leftExtrema;
      for (int pos = canonicalNewPos - 1; pos >= 0 && (int)leftExtrema.size() < 5; --pos) {
        int canon = skipFlatLeftmost(pos);
        if (isLocalExtremum(canon)) leftExtrema.push_back(canon);
      }
      std::reverse(leftExtrema.begin(), leftExtrema.end());
      windowExtrema.insert(windowExtrema.end(), leftExtrema.begin(), leftExtrema.end());
      windowExtrema.push_back(canonicalNewPos);
      for (int pos = canonicalNewPos + 1; pos < activeSize && (int)windowExtrema.size() < 11; ++pos) {
        int canon = skipFlatLeftmost(pos);
        if (isLocalExtremum(canon)) windowExtrema.push_back(canon);
      }
  
      std::sort(windowExtrema.begin(), windowExtrema.end());
      windowExtrema.erase(std::unique(windowExtrema.begin(), windowExtrema.end()), windowExtrema.end());
  
      std::vector<int> origWindow;
      origWindow.reserve(windowExtrema.size());
      for (int w : windowExtrema) {
        if (w >= 0 && w < (int)activePIPs.size()) {
          origWindow.push_back(activePIPs[w]);
        } else {
          Rcout << "[Warning] Skipping out-of-bounds windowExtrema index: " << w << "\n";
        }
      }
  
      if (origWindow.size() < 6) continue;
  
      // Silent processing - only log disagreements
      
      // Check all indices before proceeding
      bool validWindow = true;
      for (size_t i = 0; i < origWindow.size(); ++i) {
        int idx = origWindow[i];
        if (idx < 0 || idx >= times.size() || idx >= prices.size()) {
          Rcout << "[ERROR] Invalid index at origWindow[" << i << "] = " << idx 
                << " (times.size=" << times.size() << ", prices.size=" << prices.size() << ")" << std::endl;
          validWindow = false;
        }
      }
      
      if (!validWindow) {
          continue;
      }


       
               // We can proceed like in two runs after incrementally adding the pip
        // add adopted code from twoRuns.cpp here to recognize patterns
        
        // TwoRuns-style pattern recognition on the same window  
        std::vector<std::string> twoRuns_patterns;
        std::vector<std::vector<int>> twoRuns_pivots;
        
        // Variables for FastFind call (declared at this scope level)
        std::vector<int> windowExtrema_vec;
        List chaosResult;
        
        // Apply twoRuns pattern detection logic to our current activePIPs state  
        if (activeSize >= 6) {
          
          // Flat-skipping neighbor finder (from twoRuns)
          auto skipFlatLeftmost = [&](int pos) {
            double v = pricesPtr[activePipPtr[pos]];
            while (pos > 0 && pricesPtr[activePipPtr[pos - 1]] == v) {
              --pos;
            }
            return pos;
          };
          
          // Local-extremum test (from twoRuns)
          auto isLocalExtremum = [&](int pos) {
            int left = pos - 1;
            int right = pos + 1;
            if (left < 0 || right >= activeSize) return true;
            double price = pricesPtr[activePipPtr[pos]];
            double pleft = pricesPtr[activePipPtr[left]];
            double pright = pricesPtr[activePipPtr[right]];
            return (price > pleft && price > pright) || (price < pleft && price < pright);
          };
          
          // Find the new PIP position in activePIPs
          int canonicalNewPos = -1;
          for (int i = 0; i < activeSize; ++i) {
            if (activePipPtr[i] == newPipIndex) {
              canonicalNewPos = skipFlatLeftmost(i);
              break;
            }
          }
          
          if (canonicalNewPos != -1 && isLocalExtremum(canonicalNewPos)) {
            // Build ±5-extrema window (from twoRuns)
            std::vector<int> windowExtrema;
            windowExtrema.reserve(11);
            
            // Scan 5 extrema to the left
            std::vector<int> leftExtrema;
            leftExtrema.reserve(5);
            for (int pos = canonicalNewPos - 1; pos >= 0 && (int)leftExtrema.size() < 5; --pos) {
              int canon = skipFlatLeftmost(pos);
              if (isLocalExtremum(canon)) {
                leftExtrema.push_back(canon);
              }
            }
            std::reverse(leftExtrema.begin(), leftExtrema.end());
            windowExtrema.insert(windowExtrema.end(), leftExtrema.begin(), leftExtrema.end());
            
            // Add current extremum
            windowExtrema.push_back(canonicalNewPos);
            
            // Scan 5 extrema to the right
            for (int pos = canonicalNewPos + 1; pos < activeSize && (int)windowExtrema.size() < 11; ++pos) {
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
              // Locate new pip inside window
              int newExtPos = -1;
              for (int i = 0; i < (int)windowExtrema.size(); ++i) {
                if (windowExtrema[i] == canonicalNewPos) {
                  newExtPos = i;
                  break;
                }
              }
              
              if (newExtPos != -1) {
                // Sliding window detection with new pip as center
                int minStart = std::max(0, newExtPos - 5);
                int maxStart = std::min(newExtPos, E - 6);
                
                // Call FastFind on the same 11-point window (like in updated TwoRuns.cpp)
                // Safety check: ensure we have enough extrema
                if (windowExtrema.size() < 11) {
                  continue; // Skip if not enough extrema
                }
                
                // Safety check: ensure we have exactly 11 valid extrema
                if (windowExtrema.size() != 11) {
                  continue; // Skip if not exactly 11 extrema
                }
                
                windowExtrema_vec.resize(11);
                bool validWindow = true;
                for (int i = 0; i < 11; ++i) {
                  // Safety check: ensure index is within bounds
                  if (windowExtrema[i] >= 0 && windowExtrema[i] < activeSize) {
                    windowExtrema_vec[i] = activePipPtr[windowExtrema[i]];
                  } else {
                    validWindow = false;
                    break;
                  }
                }
                
                if (!validWindow) {
                  continue; // Skip if any index is invalid
                }
                
                // Convert std::vector<int> to IntegerVector for FastFind
                IntegerVector windowExtrema_iv(windowExtrema_vec.begin(), windowExtrema_vec.end());
                try {
                  chaosResult = FastFindII_chaosRegin(windowExtrema_iv, times, prices, false);
                } catch (...) {
                  continue; // Skip on error
                }
                
                // Pattern detection on each 6-extrema block
                for (int start = minStart; start <= maxStart; ++start) {
                  // Safety check: ensure all indices are within bounds
                  if (start + 5 >= (int)windowExtrema.size()) {
                    continue; // Skip if not enough extrema
                  }
                  
                  int w0 = activePipPtr[windowExtrema[start + 0]];
                  int w1 = activePipPtr[windowExtrema[start + 1]];
                  int w2 = activePipPtr[windowExtrema[start + 2]];
                  int w3 = activePipPtr[windowExtrema[start + 3]];
                  int w4 = activePipPtr[windowExtrema[start + 4]];
                  int w5 = activePipPtr[windowExtrema[start + 5]];
                  
                  // Safety check: ensure all indices are within original data bounds
                  if (w0 < 0 || w0 >= (int)times.size() || w1 < 0 || w1 >= (int)times.size() ||
                      w2 < 0 || w2 >= (int)times.size() || w3 < 0 || w3 >= (int)times.size() ||
                      w4 < 0 || w4 >= (int)times.size() || w5 < 0 || w5 >= (int)times.size()) {
                    continue; // Skip if any index is out of bounds
                  }
                  
                  // Neckline calculation
                  double t2 = timesPtr[w2], p2 = pricesPtr[w2];
                  double t4 = timesPtr[w4], p4 = pricesPtr[w4];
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
                  double y0 = pricesPtr[w0], y1 = pricesPtr[w1], y3 = pricesPtr[w3], y5 = pricesPtr[w5];
                  double tt0 = timesPtr[w0], tt1 = timesPtr[w1], tt5 = timesPtr[w5];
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
                  }
                }
              }
            }
          }
        }
        
        // Process FastFind results and compare
        if (chaosResult.size() > 0 && chaosResult.containsElementNamed("patternInfo") && 
            chaosResult.containsElementNamed("Features2") && windowExtrema_vec.size() == 11) {
           // Extract patternInfo DataFrame first
           DataFrame patternInfo = Rcpp::as<DataFrame>(chaosResult["patternInfo"]);
           
           // Extract Features2 DataFrame for indices
           DataFrame features2 = Rcpp::as<DataFrame>(chaosResult["Features2"]);
         
         // Check if all required columns exist
         if (features2.containsElementNamed("index0") && features2.containsElementNamed("index1") &&
             features2.containsElementNamed("index2") && features2.containsElementNamed("index3") &&
             features2.containsElementNamed("index4") && features2.containsElementNamed("index5") &&
             patternInfo.containsElementNamed("PatternName") && patternInfo.containsElementNamed("validPattern")) {
           IntegerVector chaos_i0 = features2["index0"];
           IntegerVector chaos_i1 = features2["index1"];
           IntegerVector chaos_i2 = features2["index2"];
           IntegerVector chaos_i3 = features2["index3"];
           IntegerVector chaos_i4 = features2["index4"];
           IntegerVector chaos_i5 = features2["index5"];
           StringVector chaos_names = patternInfo["PatternName"];
           LogicalVector chaos_valid = patternInfo["validPattern"];
         
         // DETAILED COMPARISON: Check for disagreements and only log those
         bool foundExactMatch = false;
         bool hasDisagreement = false;
         
         // First pass: check if there are exact matches
         if (twoRuns_patterns.size() > 0 && chaos_i0.size() > 0) {
           for (int c = 0; c < chaos_i0.size(); ++c) {
             // Safety check: ensure indices are within bounds
             if (chaos_i0[c] < 1 || chaos_i0[c] > 11 || chaos_i1[c] < 1 || chaos_i1[c] > 11 ||
                 chaos_i2[c] < 1 || chaos_i2[c] > 11 || chaos_i3[c] < 1 || chaos_i3[c] > 11 ||
                 chaos_i4[c] < 1 || chaos_i4[c] > 11 || chaos_i5[c] < 1 || chaos_i5[c] > 11) {
               continue; // Skip invalid indices
             }
             
             // Convert FastFind indices to absolute indices (windowExtrema_vec contains absolute indices)
             std::vector<int> chaos_pivots = {
               windowExtrema_vec[chaos_i0[c]-1] + 1, // FastFind uses 1-based relative, convert to absolute
               windowExtrema_vec[chaos_i1[c]-1] + 1,
               windowExtrema_vec[chaos_i2[c]-1] + 1,
               windowExtrema_vec[chaos_i3[c]-1] + 1,
               windowExtrema_vec[chaos_i4[c]-1] + 1,
               windowExtrema_vec[chaos_i5[c]-1] + 1
             };
             for (size_t t = 0; t < twoRuns_patterns.size(); ++t) {
               bool pivotMatch = true;
               for (size_t j = 0; j < 6; ++j) {
                 if (chaos_pivots[j] != twoRuns_pivots[t][j]) {
                   pivotMatch = false;
                   break;
                 }
               }
               if (pivotMatch && String(chaos_names[c]) == String(twoRuns_patterns[t])) {
                 foundExactMatch = true;
                 break;
               }
             }
             if (foundExactMatch) break;
           }
         }
         
         // Determine if there's a disagreement
         if (twoRuns_patterns.size() == 0 && chaos_i0.size() == 0) {
           // Both found nothing - no disagreement
         } else if (!foundExactMatch) {
           hasDisagreement = true;
         }
         
         // Only output if there's a disagreement
         if (hasDisagreement) {
           Rcout << "\n*** ALGORITHMS DISAGREE at PIP level " << (z+1) << " ***" << std::endl;
           Rcout << "TwoRuns found: " << twoRuns_patterns.size() << " patterns" << std::endl;
           Rcout << "FastFind found: " << chaos_i0.size() << " patterns" << std::endl;
           
           // Show the window data both algorithms worked with
           Rcout << "\nWindow data (" << windowExtrema_vec.size() << " points):" << std::endl;
           for (size_t i = 0; i < windowExtrema_vec.size(); ++i) {
             Rcout << "  [" << i << "] PIP=" << (windowExtrema_vec[i]+1) << " price=" << pricesPtr[windowExtrema_vec[i]] << std::endl;
           }
           Rcout << std::endl;
           
           // Re-run FastFind with debug to see what went wrong
           Rcout << "=== FastFind Debug Analysis ===" << std::endl;
           try {
             IntegerVector windowExtrema_iv_debug(windowExtrema_vec.begin(), windowExtrema_vec.end());
             FastFindII_chaosRegin(windowExtrema_iv_debug, times, prices, true);
           } catch (...) {
             Rcout << "FastFind debug call failed" << std::endl;
           }
           Rcout << "===============================" << std::endl;
           
           if (twoRuns_patterns.size() > 0) {
             Rcout << "\nTwoRuns patterns:" << std::endl;
             for (size_t t = 0; t < twoRuns_patterns.size(); ++t) {
               Rcout << "  [" << t << "] " << twoRuns_patterns[t] << " pivots: [";
               for (size_t j = 0; j < 6; ++j) {
                 if (j > 0) Rcout << ",";
                 Rcout << twoRuns_pivots[t][j];
               }
               Rcout << "] prices: [";
               for (size_t j = 0; j < 6; ++j) {
                 if (j > 0) Rcout << ",";
                 Rcout << pricesPtr[twoRuns_pivots[t][j]-1];
               }
               Rcout << "]" << std::endl;
             }
           }
           
           if (chaos_i0.size() > 0) {
             Rcout << "\nFastFind patterns:" << std::endl;
             for (int c = 0; c < chaos_i0.size(); ++c) {
               Rcout << "  [" << c << "] " << chaos_names[c] << " pivots: [";
               // Convert FastFind indices to absolute indices (windowExtrema_vec contains absolute indices)
               std::vector<int> chaos_pivots = {
                 windowExtrema_vec[chaos_i0[c]-1] + 1, // FastFind uses 1-based relative, convert to absolute
                 windowExtrema_vec[chaos_i1[c]-1] + 1,
                 windowExtrema_vec[chaos_i2[c]-1] + 1,
                 windowExtrema_vec[chaos_i3[c]-1] + 1,
                 windowExtrema_vec[chaos_i4[c]-1] + 1,
                 windowExtrema_vec[chaos_i5[c]-1] + 1
               };
               for (size_t j = 0; j < 6; ++j) {
                 if (j > 0) Rcout << ",";
                 Rcout << chaos_pivots[j];
               }
               Rcout << "] prices: [";
               for (size_t j = 0; j < 6; ++j) {
                 if (j > 0) Rcout << ",";
                 Rcout << pricesPtr[chaos_pivots[j]-1];
               }
               Rcout << "]" << std::endl;
             }
           }
           
           // Specific disagreement reason
           if (twoRuns_patterns.size() > 0 && chaos_i0.size() == 0) {
             Rcout << "\nReason: TwoRuns found patterns but FastFind did not." << std::endl;
           } else if (twoRuns_patterns.size() == 0 && chaos_i0.size() > 0) {
             Rcout << "\nReason: FastFind found patterns but TwoRuns did not." << std::endl;
           } else {
             Rcout << "\nReason: Both found patterns but they differ in 6-point configuration." << std::endl;
           }
           
           Rcout << "================================================\n" << std::endl;
         }
           } else {
             Rcout << "Expected index fields not found in Features2. Cannot extract pattern data." << std::endl;
           }
         } else {
           Rcout << "Expected result structure not found. Cannot extract pattern data." << std::endl;
           Rcout << "FastFindII_chaosRegin may require at least 7 points for pattern detection." << std::endl;
      }
    }
  
    return DataFrame::create(Named("status") = "Comparison complete");
  }
  

  