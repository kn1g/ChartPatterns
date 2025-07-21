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
        Rcout << "=== helpPatternRex PATTERN DETECTION ===" << std::endl;
        Rcout << "Total PIPs: " << num_PIP << std::endl;
        Rcout << "Processing levels 5 to " << (num_PIP - 1) << std::endl;
    }

    List SHSFormations;

    if (num_PIP < 1) {
        if (debug) Rcout << "Insufficient PIPs for pattern detection" << std::endl;
        return SHSFormations;
    }

    // Start from 4 as we need at least 5 points for a pattern (i+1 = 5 when i=4)
    for (int i = 4; i < num_PIP - 1; i++) {
        if (debug) {
            Rcout << "\n--- Level " << (i + 1) << " (taking first " << (i + 1) << " PIPs) ---" << std::endl;
        }

        // Take first i+1 PIPs and convert to 0-based indices
        IntegerVector indices = PIPData[Rcpp::Range(0, i)] - 1;
        
        // Sort by time
        std::sort(indices.begin(), indices.end());
        
        // Apply FindTurningPoints to reduce to true turning points
        IntegerVector turningPoints = FindTurningPoints(price[indices]) - 1;
        indices = indices[turningPoints];
        
        if (debug) {
            Rcout << "After FindTurningPoints: " << indices.size() << " turning points" << std::endl;
        }

        // Only proceed if we have enough turning points
        if (indices.size() > 5) {
            // Call the pattern recognition function
            SEXP tmp = patternRecognitionFunction(indices, date, price);
            List result(tmp);

            // Skip if function returned an error
            if (result.containsElementNamed("error")) {
                if (debug) {
                    Rcout << "Pattern recognition error: " << as<std::string>(result["error"]) << std::endl;
                }
                continue;
            }

            // Handle different return types
            if (Rf_isNewList(tmp)) {
                // List result (e.g., from FastFindII_chaosRegin)
                List listResult(tmp);
                
                // Add PIPlvl to patternInfo if it exists
                if (listResult.containsElementNamed("patternInfo")) {
                    DataFrame patternInfo = as<DataFrame>(listResult["patternInfo"]);
                    patternInfo["PIPlvl"] = i + 1;  // 1-based pivot level
                    listResult["patternInfo"] = patternInfo;
                }
                
                if (debug && listResult.containsElementNamed("patternInfo")) {
                    DataFrame patternInfo = as<DataFrame>(listResult["patternInfo"]);
                    if (patternInfo.containsElementNamed("PatternName")) {
                        std::vector<std::string> patternNames = patternInfo["PatternName"];
                        Rcout << "Found " << patternNames.size() << " patterns" << std::endl;
                    }
                }
                
                SHSFormations.push_back(listResult);
            } else {
                // DataFrame result (direct DataFrame functions)
                DataFrame df(tmp);
                df["PIPlvl"] = i + 1;  // 1-based pivot level
                
                if (debug) {
                    Rcout << "Found patterns (DataFrame result)" << std::endl;
                }
                
                SHSFormations.push_back(df);
            }
        } else {
            if (debug) {
                Rcout << "Insufficient turning points (" << indices.size() << " <= 5)" << std::endl;
            }
        }
    }

    if (debug) {
        Rcout << "\n=== FINAL SUMMARY ===" << std::endl;
        Rcout << "Total levels processed: " << std::max(0, num_PIP - 5) << std::endl;
        Rcout << "DataFrames with patterns: " << SHSFormations.size() << std::endl;
        Rcout << "=========================" << std::endl;
    }

    return SHSFormations;
}
