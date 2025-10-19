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
//' @return A list of DataFrames (one per pattern found), each with a PIPlvl column.
//' @export
// [[Rcpp::export]]
List helpPatternRex(const List& dataList, Function patternRecognitionFunction) {
    // Unpack inputs
    List          TSData   = dataList["TSData"];
    IntegerVector PIPData  = dataList["PIPData"];
    NumericVector date     = TSData["DATE"];
    NumericVector price    = TSData["PRICE"];
    int           num_PIP  = PIPData.size();

    List SHSFormations;

    // Only meaningful when we have >6 pivots
    if (num_PIP >= 6) {
        // i is the index of the last pivot included in the prefix
        for (int i = 5; i < num_PIP - 1; ++i) {
            // Build 0-based, sorted pivot indices for this prefix of size i+1
            IntegerVector indices = PIPData[Rcpp::Range(0, i)] - 1;
            std::sort(indices.begin(), indices.end());

            // Compute true turning-points
            IntegerVector tp = FindTurningPoints(price[indices]) - 1;
            indices = indices[tp];

            // Only proceed when still >6 pivots
            if (indices.size() >= 6) {
                // Call the pattern-recognition function
                SEXP tmp = patternRecognitionFunction(indices, date, price);
                // Wrap into a List for inspection
                List  result(tmp);

                // If the function returned an error, skip this iteration
                if (result.containsElementNamed("error")) {
                    Rcpp::Rcout << "Warning: "
                                << as<std::string>(result["error"]) << std::endl;
                    continue;
                }

                // Otherwise, interpret as a DataFrame of results
                DataFrame df(result);
                df["PIPlvl"] = i + 1;  // 1-based pivot level
                SHSFormations.push_back(df);
            }
        }
    }

    return SHSFormations;
}
