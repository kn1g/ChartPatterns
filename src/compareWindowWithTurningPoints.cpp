// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <vector>
#include <unordered_set>
#include <algorithm>

using namespace Rcpp;

IntegerVector FindTurningPoints(NumericVector data);


// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <vector>
#include <unordered_set>
#include <algorithm>

using namespace Rcpp;

// Helper: Returns leftmost point of a plateau
int skipFlatLeftmost(const std::vector<int>& activePIPs, const NumericVector& prices, int pos) {
  double v = prices[activePIPs[pos]];
  while (pos > 0 && prices[activePIPs[pos - 1]] == v) {
    --pos;
  }
  return pos;
}

// Helper: Checks if pos is a local extremum in activePIPs
bool isLocalExtremum(const std::vector<int>& activePIPs, const NumericVector& prices, int pos) {
  int size = activePIPs.size();
  int left = pos - 1, right = pos + 1;
  if (left < 0 || right >= size) return true;
  double p = prices[activePIPs[pos]];
  double pl = prices[activePIPs[left]];
  double pr = prices[activePIPs[right]];
  return (p > pl && p > pr) || (p < pl && p < pr);
}

// [[Rcpp::export]]
List compareExtremaWindows(NumericVector prices, IntegerVector PIPs_R, int maxLevel) {
  std::vector<List> results;

  for (int pipLevel = 11; pipLevel <= maxLevel; ++pipLevel) {
    std::vector<int> PIPs(pipLevel);
    for (int i = 0; i < pipLevel; ++i) PIPs[i] = PIPs_R[i] - 1; // R -> C++

    const int N = PIPs.size();
    if (N < 11) continue;

    // Construct pipPrices vector
    NumericVector pipPrices(pipLevel);
    for (int i = 0; i < pipLevel; ++i) pipPrices[i] = prices[PIPs[i]];

    // Get turning point indices (1-based) from pipPrices
    IntegerVector tpIndicesR = FindTurningPoints(pipPrices);

    // Translate back to original time series indices
    std::vector<int> tps;
    for (int i = 0; i < tpIndicesR.size(); ++i) {
      int idx = tpIndicesR[i] - 1;
      if (idx >= 0 && idx < (int)PIPs.size()) {
        tps.push_back(PIPs[idx]);
      }
    }

    std::sort(tps.begin(), tps.end());

    // Find the new point (last point in PIPs)
    int newest = PIPs.back();
    int centerIdx = -1;
    for (int i = 0; i < (int)tps.size(); ++i) {
      if (tps[i] == newest) {
        centerIdx = i;
        break;
      }
    }
    if (centerIdx == -1) continue;

    // Construct the window of 11 turning points centered on newest point
    std::vector<int> activeWindow;
    int left = std::max(0, centerIdx - 5);
    int right = std::min((int)tps.size(), centerIdx + 6);
    for (int i = left; i < right; ++i) {
      activeWindow.push_back(tps[i]);
    }

    // Check if activeWindow is a consecutive subset of turningPoints
    bool isSubset = false;
    for (int i = 0; i <= (int)tps.size() - (int)activeWindow.size(); ++i) {
      bool match = true;
      for (int j = 0; j < (int)activeWindow.size(); ++j) {
        if (tps[i + j] != activeWindow[j]) {
          match = false;
          break;
        }
      }
      if (match) {
        isSubset = true;
        break;
      }
    }

    if (!isSubset) {
        results.push_back(List::create(
          Named("pipLevel") = pipLevel,
          Named("activeWindow") = activeWindow,
          Named("turningPoints") = tps,
          Named("isSubset") = isSubset
        ));
    }
  }

  return wrap(results);
}