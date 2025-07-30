#include <Rcpp.h>
#include <vector>
#include <set>
#include "cppHeader.hpp"

// Forward declaration – must match your FindTurningPoints signature
IntegerVector FindTurningPoints(NumericVector data);

//' @name debugHelperPatternRex
//' @title Debugging variant of helpPatternRex
//' @description Applies the pattern recognition and compares results with twoRuns for consistency
//' @param dataList A list with components TSData (DATE, PRICE) and PIPData (pivot indices)
//' @param patternRecognitionFunction An Rcpp::Function for pattern detection
//' @param twoRuns The reference implementation for pattern detection, using the full dataList
//' @export
// [[Rcpp::export]]
void debugHelperPatternRex(const List& dataList, Function patternRecognitionFunction, Function twoRuns) {
  List TSData = dataList["TSData"];
  IntegerVector PIPData = dataList["PIPData"];
  NumericVector date = TSData["DATE"];
  NumericVector price = TSData["PRICE"];
  int num_PIP = PIPData.size();

  std::set<std::pair<int, int>> seenByTwoRuns;
  std::set<std::pair<int, int>> seenByHelpPattern;

  // Build reference result once using full dataList
  List resultBList;
  try {
    resultBList = twoRuns(dataList);
  } catch (std::exception &ex) {
    Rcpp::stop("[twoRuns failed] %s", ex.what());
  } catch (...) {
    Rcpp::stop("[twoRuns failed with unknown error]");
  }

  for (int k = 0; k < resultBList.size(); ++k) {
    SEXP dfBListItem = resultBList[k];
    if (!Rf_isNewList(dfBListItem)) continue;

    DataFrame dfB;
    try {
      dfB = as<DataFrame>(dfBListItem);
    } catch (...) {
      continue;
    }

    if (dfB.containsElementNamed("patternInfo.firstIndexinOriginal") && dfB.containsElementNamed("patternInfo.breakoutIndexinOrig")) {
      IntegerVector idxB = dfB["patternInfo.firstIndexinOriginal"];
      IntegerVector brkB = dfB["patternInfo.breakoutIndexinOrig"];
      for (int j = 0; j < idxB.size(); ++j) {
        int breakout = (Rcpp::IntegerVector::is_na(brkB[j]) || brkB[j] < 0) ? INT_MIN : brkB[j];
        seenByTwoRuns.insert({idxB[j], breakout});
      }
    }
  }

  if (num_PIP > 7) {
    for (int i = 7; i < num_PIP - 1; ++i) {
      IntegerVector indices = PIPData[Rcpp::Range(0, i)] - 1;  // convert to 0-based
      std::sort(indices.begin(), indices.end());

      IntegerVector tp;
      try {
        if (Rcpp::is_true(Rcpp::any(indices < 0)) || Rcpp::is_true(Rcpp::any(indices >= price.size()))) {
          Rcpp::Rcerr << "[Invalid indices range] PIPlvl=" << (i + 1) << "\n";
          continue;
        }
        tp = FindTurningPoints(price[indices]) - 1;
        tp = tp[tp >= 0 & tp < indices.size()];
        indices = indices[tp];
      } catch (...) {
        continue;
      }

      if (indices.size() > 7) {
        SEXP tmp;
        try {
          tmp = patternRecognitionFunction(indices, date, price);
        } catch (...) {
          continue;
        }

        List result(tmp);

        if (!result.containsElementNamed("error")) {
          DataFrame dfA = DataFrame(result);

          if (dfA.containsElementNamed("patternInfo.firstIndexinOriginal") && dfA.containsElementNamed("patternInfo.breakoutIndexinOrig")) {
            IntegerVector idxA = dfA["patternInfo.firstIndexinOriginal"];
            IntegerVector brkA = dfA["patternInfo.breakoutIndexinOrig"];
            for (int j = 0; j < idxA.size(); ++j) {
              int breakout = (Rcpp::IntegerVector::is_na(brkA[j]) || brkA[j] < 0) ? INT_MIN : brkA[j];
              std::pair<int, int> p = {idxA[j], breakout};
              seenByHelpPattern.insert(p);

              if (seenByTwoRuns.count(p) == 0) {
                Rcpp::Rcout << "[Not seen by twoRuns] PIPlvl=" << (i + 1) << " pattern: (" << idxA[j] << ", " << breakout << ")\n";
              }
            }
          }
        }
      }
    }
  }

  // Now check for patterns seen by twoRuns but not seen by helpPattern
  for (const auto& p : seenByTwoRuns) {
    if (seenByHelpPattern.count(p) == 0) {
      Rcpp::Rcout << "[Not seen by helpPatternRex] pattern: (" << p.first << ", " << p.second << ")\n";
    }
  }
}
