#include <Rcpp.h>
#include <algorithm>
using namespace Rcpp;

//' @name findPIP
//' @title findPIP (baseline, global scan; deterministic leftmost tie-break)
//' @description Greedy PIP selection by global max squared error to the current
//'   piecewise-linear fit. Ties are broken by picking the globally leftmost index.
//'   Returns 0-based indices in discovery order.
//' @param x NumericVector of times
//' @param y NumericVector of prices (same length as x)
//' @return IntegerVector (length n) with 0-based picks in discovery order; unused entries remain -1
//' @export
// [[Rcpp::export]]
IntegerVector findPIP(NumericVector x, NumericVector y) {
  const int n = x.size();
  if (n < 2 || y.size() != n) stop("x and y must have same length >= 2.");

  IntegerVector outResult(n, -1);
  outResult[0] = 0;          // endpoints always present
  outResult[1] = n - 1;

  NumericVector PIPLine(n), diff2(n);
  IntegerVector tempPIPs(n, -1);
  IntegerVector neigh(3);

  // initialize full-span line (guard dx==0 for robustness)
  {
    double dx = x[0] - x[n - 1];
    if (dx == 0.0) dx = 1e-10;
    const double m = (y[0] - y[n - 1]) / dx;
    for (int i = 0; i < n; ++i) PIPLine[i] = m * (x[i] - x[0]) + y[0];
  }

  for (int z = 2; z < n; ++z) {
    // squared deviations to current polyline
    for (int i = 0; i < n; ++i) {
      const double d = y[i] - PIPLine[i];
      diff2[i] = d * d;
    }

    // global argmax with deterministic leftmost tiebreak
    int argMax = 0;
    double maxErr = diff2[0];
    for (int i = 1; i < n; ++i) {
      if (diff2[i] > maxErr) {
        maxErr = diff2[i]; argMax = i;
      }
      // if equal, keep existing argMax (leftmost wins)
    }

    // stop if an endpoint wins (original stopping style)
    if (argMax == 0 || argMax == (n - 1)) break;

    // accept the pick
    outResult[z] = argMax;

    // sort active PIPs, find neighbors around argMax
    tempPIPs = outResult[outResult >= 0];
    std::sort(tempPIPs.begin(), tempPIPs.end());
    IntegerVector::iterator it = std::find(tempPIPs.begin(), tempPIPs.end(), argMax);
    neigh[1] = *it;          // center
    std::advance(it, -1);    // left neighbor
    neigh[0] = *it;
    std::advance(it, 2);     // right neighbor
    neigh[2] = *it;

    // update polyline on the two affected spans
    for (int k = 0; k < 2; ++k) {
      int L = neigh[k], R = neigh[k + 1];
      if (L > R) std::swap(L, R);

      double dx = x[L] - x[R];
      if (dx == 0.0) dx = 1e-10;
      const double m = (y[L] - y[R]) / dx;

      for (int i = L; i <= R; ++i)
        PIPLine[i] = m * (x[i] - x[L]) + y[L];
    }
  }

  return outResult;
}
