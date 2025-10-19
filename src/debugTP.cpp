#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include "cppHeader.hpp"

using namespace Rcpp;

// Forward declaration of your existing turning-point finder
IntegerVector FindTurningPoints(NumericVector data);

// [[Rcpp::export]]
void debugTurningPointDetectors(const List& dataList) {
    // Unpack inputs
    List TSData       = dataList["TSData"];
    NumericVector date  = TSData["DATE"];
    NumericVector price = TSData["PRICE"];
    IntegerVector PIPData = dataList["PIPData"];
    int num_PIP = PIPData.size();

    // Loop over the same prefixes used by helpPatternRex
    for (int i = 7; i < num_PIP - 1; ++i) {
        // 1) Build sorted, 0-based pivot indices for this prefix
        IntegerVector idx = PIPData[Rcpp::Range(0, i)] - 1;
        std::sort(idx.begin(), idx.end());

        // 2) Manual zig-zag detector
        std::vector<int> zigzag;
        int prevDir = 0;
        for (int j = 1; j < idx.size(); ++j) {
            double p0 = price[idx[j-1]];
            double p1 = price[idx[j]];
            int dir = (p1 > p0) ? 1 : (p1 < p0) ? -1 : 0;
            if (dir != 0 && prevDir != 0 && dir != prevDir) {
                zigzag.push_back(idx[j-1]);
            }
            prevDir = dir;
        }
        if (idx.size() > 0) {
            zigzag.push_back(idx[idx.size() - 1]);
        }

        // 3) True turning-points via your Rcpp function
        IntegerVector tp = FindTurningPoints(price[idx]) - 1;
        std::vector<int> trueTP;
        for (int k = 0; k < tp.size(); ++k) {
            int pos = tp[k];
            if (pos >= 0 && pos < idx.size()) {
                trueTP.push_back(idx[pos]);
            }
        }

        // 4) Sort both results for direct comparison
        std::sort(zigzag.begin(), zigzag.end());
        std::sort(trueTP.begin(), trueTP.end());

        // 5) Print any mismatches
        if (zigzag.size() != trueTP.size() ||
            !std::equal(zigzag.begin(), zigzag.end(), trueTP.begin())) {

            Rcout << "❗️ Disagreement at prefix size " << (i + 1) << ":\n";
            Rcout << "  manual: ";
            for (int v : zigzag) Rcout << v << " ";
            Rcout << "\n  trueTP: ";
            for (int v : trueTP) Rcout << v << " ";
            Rcout << std::endl;
        }
    }

    Rcout << "*** Debug complete ***\n";
}
