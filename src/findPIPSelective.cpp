#include <Rcpp.h>
#include <queue>
#include <vector>
#include <algorithm>
using namespace Rcpp;

struct Segment {
  int start;
  int end;
  double error;   // max squared deviation in (start,end)
  int maxIndex;   // index attaining that error, -1 if none
};

// Deterministic comparator: larger error first;
// if equal, prefer globally smaller maxIndex (leftmost);
// then smaller start, then smaller end (for full determinism).
struct SegmentCompare {
  bool operator()(const Segment& a, const Segment& b) const {
    if (a.error != b.error)        return a.error < b.error;       // max-heap
    if (a.maxIndex != b.maxIndex)  return a.maxIndex > b.maxIndex; // leftmost first
    if (a.start != b.start)        return a.start > b.start;
    return a.end > b.end;
  }
};

static Segment computeSegment(const std::vector<double>& x,
                              const std::vector<double>& y,
                              int L, int R) {
  Segment s; s.start = L; s.end = R; s.error = 0.0; s.maxIndex = -1;
  if (R - L <= 1) return s;

  const double x1 = x[L], y1 = y[L];
  const double x2 = x[R], y2 = y[R];
  double dx = (x2 - x1);
  if (dx == 0.0) dx = 1e-10;                    // same guard as baseline
  const double m = (y2 - y1) / dx;

  // scan interior points; strict '>' keeps the first (leftmost) max
  for (int i = L + 1; i < R; ++i) {
    const double yi = m * (x[i] - x1) + y1;
    const double e  = (y[i] - yi) * (y[i] - yi);
    if (e > s.error) { s.error = e; s.maxIndex = i; }
  }
  return s;
}

//' @name findPIPSelective
//' @title findPIPSelective (segment/heap; deterministic leftmost tie-break)
//' @description Greedy PIP selection by repeatedly splitting the segment whose
//'   interior point yields the largest squared deviation. Ties are resolved to
//'   match the baseline's global leftmost rule. Returns 0-based indices.
//' @param x NumericVector of times
//' @param y NumericVector of prices (same length as x)
//' @return IntegerVector (length n) with 0-based picks in discovery order; unused entries remain -1
//' @export
// [[Rcpp::export]]
IntegerVector findPIPSelective(NumericVector x, NumericVector y) {
  const int n = x.size();
  if (n < 2 || y.size() != n) stop("x and y must have same length >= 2.");

  std::vector<double> xv(x.begin(), x.end());
  std::vector<double> yv(y.begin(), y.end());

  IntegerVector outResult(n, -1);
  outResult[0] = 0;
  outResult[1] = n - 1;

  std::priority_queue<Segment, std::vector<Segment>, SegmentCompare> pq;
  pq.push(computeSegment(xv, yv, 0, n - 1));

  for (int z = 2; z < n; ++z) {
    if (pq.empty()) break;

    Segment seg = pq.top(); pq.pop();
    if (seg.maxIndex == -1 || seg.error == 0.0) break; // nothing left to split

    const int pick = seg.maxIndex;
    outResult[z] = pick;

    // push subsegments (only if they have interior)
    if (pick - seg.start > 1) pq.push(computeSegment(xv, yv, seg.start, pick));
    if (seg.end - pick > 1)   pq.push(computeSegment(xv, yv, pick, seg.end));
  }

  return outResult;
}
