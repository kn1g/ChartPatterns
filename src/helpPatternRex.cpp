#include <Rcpp.h>
#include <vector>
#include "cppHeader.hpp"

// Forward declaration – must match your FindTurningPoints signature
IntegerVector FindTurningPoints(NumericVector data);

//' @name helpPatternRex
//' @title helpPatternRex with Error Handling
//' @description Applies a pivot-based pattern recognition function, skipping calls where the function
//'              signals an input-validation error (e.g. too few pivots).
//' @param dataList A list with components TSData (DATE, PRICE) and PIPData (pivot indices)
//' @param patternRecognitionFunction An Rcpp::Function that takes (indices, date, price) and returns
//'        either a DataFrame of results or a List("error"=string) on invalid input.
//' @param debug Boolean flag to enable detailed debugging output
//' @return A list of DataFrames (one per pattern found), each with a PIPlvl column.
//' @export
// [[Rcpp::export]]
List helpPatternRex(const List& dataList, Function patternRecognitionFunction, bool debug = false) {
    // Unpack inputs
    List          TSData   = dataList["TSData"];
    IntegerVector PIPData  = dataList["PIPData"];
    NumericVector date     = TSData["DATE"];
    NumericVector price    = TSData["PRICE"];
    int           num_PIP  = PIPData.size();

    if (debug) {
        Rcout << "\n=== STARTING helpPatternRex PATTERN DETECTION ===" << std::endl;
        Rcout << "Algorithm: Two-step incremental approach with helper function" << std::endl;
        Rcout << "Total PIPs available: " << num_PIP << std::endl;
        Rcout << "Original series length (N): " << date.size() << std::endl;
        Rcout << "Processing range: PIP levels 8 to " << (num_PIP - 1) << std::endl;
        
        Rcout << "\nPIP Management Strategy:" << std::endl;
        Rcout << "  1. PIPs provided in discovery order (1-based R indices)" << std::endl;
        Rcout << "  2. For each level: take prefix, convert to 0-based, sort by time" << std::endl;
        Rcout << "  3. Apply FindTurningPoints to reduce to true turning points" << std::endl;
        Rcout << "  4. Call helper function for pattern detection" << std::endl;
        
        Rcout << "\nPIP discovery order (first 10): ";
        for (int k = 0; k < std::min(10, num_PIP); k++) {
            Rcout << PIPData[k] << " ";
        }
        if (num_PIP > 10) Rcout << "... (showing first 10)";
        Rcout << std::endl;
        Rcout << "====================================================" << std::endl;
    }

    List SHSFormations;

    // Only meaningful when we have >6 pivots
    if (num_PIP > 7) {
        if (debug) {
            Rcout << "\nProcessing PIP levels 8 to " << (num_PIP - 1) << std::endl;
        }
        
        // i is the index of the last pivot included in the prefix
        for (int i = 7; i < num_PIP - 1; ++i) {
            if (debug) {
                Rcout << "\n--- PROCESSING PIP LEVEL " << (i + 1) << " (i=" << i << ") ---" << std::endl;
                Rcout << "Taking first " << (i + 1) << " PIPs from discovery order" << std::endl;
                Rcout << "Discovery order indices (1-based): ";
                for (int k = 0; k <= i; k++) {
                    Rcout << PIPData[k] << " ";
                }
                Rcout << std::endl;
                
                // NEW: Show discovery order prices
                Rcout << "Discovery order prices: ";
                for (int k = 0; k <= i; k++) {
                    Rcout << price[PIPData[k] - 1] << " ";
                }
                Rcout << std::endl;
            }
            
            // Build 0-based, sorted pivot indices for this prefix of size i+1
            IntegerVector indices = PIPData[Rcpp::Range(0, i)] - 1;
            
            if (debug) {
                Rcout << "Discovery order subset (0-based): ";
                for (int k = 0; k < indices.size(); k++) {
                    Rcout << indices[k] << " ";
                }
                Rcout << std::endl;
            }
            
            std::sort(indices.begin(), indices.end());
            
            if (debug) {
                Rcout << "After time sorting: ";
                for (int k = 0; k < indices.size(); k++) {
                    Rcout << indices[k] << " ";
                }
                Rcout << std::endl;
                
                // NEW: Show time-sorted prices
                Rcout << "Time-sorted prices: ";
                for (int k = 0; k < indices.size(); k++) {
                    Rcout << price[indices[k]] << " ";
                }
                Rcout << std::endl;
                
                Rcout << "Pattern points (Index, Time, Price):" << std::endl;
                for (int k = 0; k < std::min(10, (int)indices.size()); k++) {
                    Rcout << "  " << (k+1) << ". [" << indices[k] << ", " 
                          << date[indices[k]] << ", " << price[indices[k]] << "]" << std::endl;
                }
                if (indices.size() > 10) Rcout << "  ... (showing first 10)" << std::endl;
            }

            // Compute true turning-points
            IntegerVector tp = FindTurningPoints(price[indices]) - 1;
            
            if (debug) {
                Rcout << "FindTurningPoints result (0-based): ";
                for (int k = 0; k < tp.size(); k++) {
                    Rcout << tp[k] << " ";
                }
                Rcout << std::endl;
                
                Rcout << "Turning points reduced from " << indices.size() << " to " << tp.size() << " PIPs" << std::endl;
                
                // NEW: Show which PIPs were filtered out by FindTurningPoints
                if (tp.size() < indices.size()) {
                    Rcout << "PIPs filtered out by FindTurningPoints:" << std::endl;
                    std::vector<bool> kept(indices.size(), false);
                    for (int k = 0; k < tp.size(); k++) {
                        kept[tp[k]] = true;
                    }
                    for (int k = 0; k < indices.size(); k++) {
                        if (!kept[k]) {
                            Rcout << "  Filtered: Index " << indices[k] << ", Price " << price[indices[k]];
                            if (k > 0 && k < indices.size() - 1) {
                                Rcout << " (between " << price[indices[k-1]] << " and " << price[indices[k+1]] << ")";
                            }
                            Rcout << std::endl;
                        }
                    }
                }
            }
            
            indices = indices[tp];
            
            if (debug) {
                Rcout << "Final turning point indices: ";
                for (int k = 0; k < indices.size(); k++) {
                    Rcout << indices[k] << " ";
                }
                Rcout << std::endl;
                
                // NEW: Show final turning point prices
                Rcout << "Final turning point prices: ";
                for (int k = 0; k < indices.size(); k++) {
                    Rcout << price[indices[k]] << " ";
                }
                Rcout << std::endl;
                
                Rcout << "Final turning points (Index, Time, Price):" << std::endl;
                for (int k = 0; k < std::min(6, (int)indices.size()); k++) {
                    Rcout << "  " << (k+1) << ". [" << indices[k] << ", " 
                          << date[indices[k]] << ", " << price[indices[k]] << "]" << std::endl;
                }
                if (indices.size() > 6) Rcout << "  ... (showing first 6)" << std::endl;
            }

            // Only proceed when still >6 pivots
            if (indices.size() > 7) {
                if (debug) {
                    Rcout << "\n*** CALLING PATTERN RECOGNITION FUNCTION ***" << std::endl;
                    Rcout << "Input: " << indices.size() << " turning points" << std::endl;
                }
                
                // Call the pattern-recognition function
                SEXP tmp = patternRecognitionFunction(indices, date, price);
                // Wrap into a List for inspection
                List  result(tmp);

                // If the function returned an error, skip this iteration
                if (result.containsElementNamed("error")) {
                    if (debug) {
                        Rcout << "*** PATTERN RECOGNITION ERROR at level " << (i + 1) << " ***" << std::endl;
                        Rcout << "Error: " << as<std::string>(result["error"]) << std::endl;
                    }
                    
                    Rcpp::Rcout << "Warning: "
                                << as<std::string>(result["error"]) << std::endl;
                    continue;
                }

                // Otherwise, interpret as a DataFrame of results
                DataFrame df(result);
                
                if (debug) {
                    Rcout << "\n*** PATTERNS DETECTED at level " << (i + 1) << " ***" << std::endl;
                    
                    // Check if we can extract basic pattern info
                    if (df.containsElementNamed("patternInfo.PatternName")) {
                        std::vector<std::string> patternNames = df["patternInfo.PatternName"];
                        Rcout << "Number of patterns found: " << patternNames.size() << std::endl;
                        
                        for (size_t p = 0; p < patternNames.size(); p++) {
                            Rcout << "  Pattern " << (p+1) << ": " << patternNames[p];
                            
                            if (df.containsElementNamed("patternInfo.validPattern")) {
                                std::vector<bool> validPatterns = df["patternInfo.validPattern"];
                                if (p < validPatterns.size()) {
                                    Rcout << " (Valid: " << (validPatterns[p] ? "YES" : "NO") << ")";
                                }
                            }
                            
                            if (df.containsElementNamed("patternInfo.firstIndexinOriginal")) {
                                std::vector<int> startIndices = df["patternInfo.firstIndexinOriginal"];
                                if (p < startIndices.size()) {
                                    Rcout << " Start: " << startIndices[p];
                                }
                            }
                            
                            if (df.containsElementNamed("patternInfo.breakoutIndexinOrig")) {
                                std::vector<int> breakoutIndices = df["patternInfo.breakoutIndexinOrig"];
                                if (p < breakoutIndices.size()) {
                                    if (breakoutIndices[p] != NA_INTEGER) {
                                        Rcout << " Breakout: " << breakoutIndices[p];
                                    } else {
                                        Rcout << " Breakout: NA";
                                    }
                                }
                            }
                            
                            Rcout << std::endl;
                        }
                    } else {
                        Rcout << "Pattern recognition function returned data, but structure is not recognized" << std::endl;
                        Rcout << "DataFrame column names: ";
                        std::vector<std::string> colNames = df.names();
                        for (size_t n = 0; n < colNames.size(); n++) {
                            Rcout << colNames[n] << " ";
                        }
                        Rcout << std::endl;
                    }
                }
                
                df["PIPlvl"] = i + 1;  // 1-based pivot level
                SHSFormations.push_back(df);
            } else {
                if (debug) {
                    Rcout << "Insufficient turning points (" << indices.size() << " <= 7), skipping level " << (i + 1) << std::endl;
                }
            }
        }
    } else {
        if (debug) {
            Rcout << "Insufficient PIPs for pattern detection (need > 7, got " << num_PIP << ")" << std::endl;
        }
    }

    if (debug) {
        Rcout << "\n=== helpPatternRex FINAL SUMMARY ===" << std::endl;
        Rcout << "Algorithm: Two-step incremental approach with helper function" << std::endl;
        Rcout << "Total PIP levels processed: " << std::max(0, num_PIP - 8) << std::endl;
        Rcout << "DataFrames with patterns: " << SHSFormations.size() << std::endl;
        
        // Count total patterns across all levels
        int totalPatterns = 0;
        int totalValidPatterns = 0;
        int totalSHS = 0;
        int totalISHS = 0;
        
        for (int df_idx = 0; df_idx < SHSFormations.size(); df_idx++) {
            DataFrame df = as<DataFrame>(SHSFormations[df_idx]);
            if (df.containsElementNamed("patternInfo.PatternName")) {
                std::vector<std::string> patternNames = df["patternInfo.PatternName"];
                totalPatterns += patternNames.size();
                
                for (size_t p = 0; p < patternNames.size(); p++) {
                    if (patternNames[p] == "SHS") totalSHS++;
                    else if (patternNames[p] == "iSHS") totalISHS++;
                }
                
                if (df.containsElementNamed("patternInfo.validPattern")) {
                    std::vector<bool> validPatterns = df["patternInfo.validPattern"];
                    for (size_t p = 0; p < validPatterns.size(); p++) {
                        if (validPatterns[p]) totalValidPatterns++;
                    }
                }
            }
        }
        
        Rcout << "Pattern breakdown:" << std::endl;
        Rcout << "  Total patterns found: " << totalPatterns << std::endl;
        Rcout << "  Valid patterns: " << totalValidPatterns << std::endl;
        Rcout << "  Invalid patterns: " << (totalPatterns - totalValidPatterns) << std::endl;
        Rcout << "  SHS patterns: " << totalSHS << std::endl;
        Rcout << "  iSHS patterns: " << totalISHS << std::endl;
        if (totalPatterns > 0) {
            Rcout << "  Overall valid rate: " << (totalValidPatterns * 100.0 / totalPatterns) << "%" << std::endl;
        }
        Rcout << "====================================================" << std::endl;
    }

    return SHSFormations;
}
