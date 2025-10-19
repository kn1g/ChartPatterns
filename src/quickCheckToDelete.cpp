#include <Rcpp.h>
using namespace Rcpp;
#include <vector>
#include <limits>
#include <cmath>

// [[Rcpp::export]]
void testZigzagTurningPoints() {
  NumericVector prices = {
    2.10, 1.86, 1.94, 1.80, 1.81, 2.05, 1.95, 1.95,
    2.05, 1.95, 2.02, 2.11, 2.00, 2.11, 1.89
  };

  int N = prices.size();
  if (N == 0) return;

  std::vector<int> extremaIndices;

  int last = 0;
  int direction = 0; // 0 = start, +1 = up, -1 = down

  for (int i = 1; i < N; ++i) {
    double diff = prices[i] - prices[last];

    if (diff > 0 && direction <= 0) {
      if (direction != 0) extremaIndices.push_back(last);
      direction = +1;
    } else if (diff < 0 && direction >= 0) {
      if (direction != 0) extremaIndices.push_back(last);
      direction = -1;
    }

    if (diff != 0) last = i;
  }

  // Always include the last turning point
  extremaIndices.push_back(last);

  // === Output ===
  Rcout << "=== Zigzag Points (directional reversals) ===\n";
  for (int i : extremaIndices) {
    Rcout << "Index: " << i << ", Price: " << prices[i] << "\n";
  }

  // === Flat check ===
  Rcout << "=== Flat Check ===\n";
  for (int i = 1; i < extremaIndices.size(); ++i) {
    int prev = extremaIndices[i - 1];
    int curr = extremaIndices[i];
    if (prices[prev] == prices[curr]) {
      Rcout << "⚠️ Flat duplicate at " << prev << " and " << curr << "\n";
    }
  }
}
