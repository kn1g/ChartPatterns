#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include <string>
#include <limits>
#include <cmath>

using namespace Rcpp;

// Performance-critical compiler optimizations
#pragma GCC optimize("O3,unroll-loops,inline-functions")
#pragma GCC target("native")

// Branch-prediction hints
#define LIKELY(x)   __builtin_expect(!!(x), 1)
#define UNLIKELY(x) __builtin_expect(!!(x), 0)

// Forward declaration of the global turning-point finder
IntegerVector FindTurningPoints(NumericVector data);

// Structure for a 6-pivot candidate
struct Candidate {
  int     piv[6];
  int     discoveryLevel;
  int     firstPipIndex;
  double  slope, intercept;
  bool    inverse;
};

// Active pattern for breakout detection
struct Active { Candidate* c; };

// [[Rcpp::export]]
DataFrame twoRuns_optimized(const List& dataList) {
  // STEP 1: Unpack & validate inputs (unchanged semantics)
  List ts               = dataList["TSData"];
  NumericVector times   = ts["DATE"];
  NumericVector prices  = ts["PRICE"];
  IntegerVector rawPIPs = dataList["PIPData"];

  const int M = rawPIPs.size();
  const int N = times.size();

  if (UNLIKELY(M < 6)) {
    // Return empty DataFrame with appropriate columns
    return DataFrame::create(
      _["patternInfo.PatternName"]          = std::vector<std::string>(),
      _["patternInfo.validPattern"]         = std::vector<bool>(),
      _["patternInfo.firstIndexinPrePro"]   = std::vector<int>(),
      _["patternInfo.firstIndexinOriginal"] = std::vector<int>(),
      _["patternInfo.breakoutIndexinOrig"]  = std::vector<int>(),
      _["PIPlvl"]                           = std::vector<int>(),
      _["patternInfo.timeStamp0"]           = std::vector<int>(),
      _["patternInfo.timeStamp1"]           = std::vector<int>(),
      _["patternInfo.timeStamp2"]           = std::vector<int>(),
      _["patternInfo.timeStamp3"]           = std::vector<int>(),
      _["patternInfo.timeStamp4"]           = std::vector<int>(),
      _["patternInfo.timeStamp5"]           = std::vector<int>(),
      _["patternInfo.timeStampBreakOut"]    = std::vector<int>(),
      _["patternInfo.priceStamp0"]          = std::vector<double>(),
      _["patternInfo.priceStamp1"]          = std::vector<double>(),
      _["patternInfo.priceStamp2"]          = std::vector<double>(),
      _["patternInfo.priceStamp3"]          = std::vector<double>(),
      _["patternInfo.priceStamp4"]          = std::vector<double>(),
      _["patternInfo.priceStamp5"]          = std::vector<double>(),
      _["patternInfo.priceStampBreakOut"]   = std::vector<double>(),
      _["patternInfo.index0"]               = std::vector<int>(),
      _["patternInfo.index1"]               = std::vector<int>(),
      _["patternInfo.index2"]               = std::vector<int>(),
      _["patternInfo.index3"]               = std::vector<int>(),
      _["patternInfo.index4"]               = std::vector<int>(),
      _["patternInfo.index5"]               = std::vector<int>(),
      _["patternInfo.necklineSlope"]        = std::vector<double>(),
      _["patternInfo.necklineIntercept"]    = std::vector<double>()
    );
  }

  // Convert to 0-based
  std::vector<int> rawP(M);
  for (int i = 0; i < M; ++i) rawP[i] = rawPIPs[i] - 1;

  // Pointers for speed
  const double* __restrict timesPtr  = &times[0];
  const double* __restrict pricesPtr = &prices[0];

  // Candidate buffer
  std::vector<Candidate> buf;
  buf.reserve(M);

  // Active PIPs, start with first two (kept sorted by insertion)
  std::vector<int> activePIPs;
  activePIPs.reserve(M);
  activePIPs.push_back(rawP[0]);
  activePIPs.push_back(rawP[1]);
  if (activePIPs[1] < activePIPs[0]) std::swap(activePIPs[0], activePIPs[1]);

  // STEP 2: incremental processing
  for (int z = 2; z < M; ++z) {
    const int newPip = rawP[z];

    // (3) Fast path for append if in order; otherwise stable lower_bound insert
    if (LIKELY(newPip > activePIPs.back())) {
      activePIPs.push_back(newPip);
    } else {
      auto it = std::lower_bound(activePIPs.begin(), activePIPs.end(), newPip);
      activePIPs.insert(it, newPip);
    }

    const int A = (int)activePIPs.size();
    if (A < 6) continue;

    // (4) Strict-monotone short-circuit: if insertion cannot change local extrema,
    //     skip TP recomputation & scan (ties fall back to full recompute)
    {
      // Find neighbors around 'newPip' in the ORIGINAL series (by index)
      auto it = std::lower_bound(activePIPs.begin(), activePIPs.end(), newPip);
      const int pos = (int)(it - activePIPs.begin());

      if (pos > 0 && pos + 1 < A) {
        const int L = activePIPs[pos - 1];
        const int R = activePIPs[pos + 1];
        const double d1 = pricesPtr[newPip] - pricesPtr[L];
        const double d2 = pricesPtr[R]      - pricesPtr[newPip];
        if ((d1 > 0.0 && d2 > 0.0) || (d1 < 0.0 && d2 < 0.0)) {
          // strictly monotone around the new point → no new extremum → nothing to scan
          continue;
        }
        // any tie or mixed sign -> fall through to full recompute (preserves semantics)
      }
    }

    // Build subseries of prices at active PIPs
    NumericVector subPrices(A);
    for (int i = 0; i < A; ++i) subPrices[i] = pricesPtr[ activePIPs[i] ];

    // Global TP detection
    IntegerVector tp = FindTurningPoints(subPrices) - 1;

    // (2) Use tp directly: FindTurningPoints already returns sorted, in-range, unique,
    //     including 0 and A-1. No copy/sort/filter needed.
#ifdef DEBUG
    // In debug, assert invariants; in release we trust FindTurningPoints.
    if (!(tp.size() >= 2 &&
          std::is_sorted(tp.begin(), tp.end()) &&
          tp[0] == 0 && tp[tp.size()-1] == A-1)) {
      stop("FindTurningPoints invariants violated.");
    }
#endif
    const int E = tp.size();
    if (E < 6) continue;

    // Map the inserted PIP to the nearest TP position.
    // If its exact pos isn't a TP, use the TP immediately to its left (or 0).
    int newPos;
    {
      auto it = std::lower_bound(activePIPs.begin(), activePIPs.end(), newPip);
      newPos = (int)(it - activePIPs.begin());
    }
    int newExtPos;
    {
      auto itNear = std::lower_bound(tp.begin(), tp.end(), newPos);
      newExtPos = (int)(itNear - tp.begin());
      if (newExtPos > 0 && (itNear == tp.end() || *itNear != newPos)) --newExtPos;
    }

    // Scan a tight band: up to 6 TPs back, and **one** window to the right.
    const int minStart = std::max(0, newExtPos - 6);
    const int maxStart = std::min(newExtPos + 1, E - 6);  // unchanged logic

    for (int start = minStart; start <= maxStart; ++start) {
      int w[6];
      for (int k = 0; k < 6; ++k)
        w[k] = activePIPs[ tp[start + k] ];

      // Cheap shape gate first (no neckline math yet)
      const double y0 = pricesPtr[w[0]];
      const double y1 = pricesPtr[w[1]];
      const double p2 = pricesPtr[w[2]];
      const double y3 = pricesPtr[w[3]];
      const double y5 = pricesPtr[w[5]];

      const bool cheapSHS =
        (y0 < y1) && (y0 < p2) && (y1 < y3) && (y5 < y3);
      const bool cheapISH =
        (y0 > y1) && (y0 > p2) && (y1 > y3) && (y5 > y3);

      if (!(cheapSHS || cheapISH)) continue;

      // Compute neckline now (post cheap gate)
      const double t2 = timesPtr[w[2]];
      const double t4 = timesPtr[w[4]];
      const double dp = pricesPtr[w[4]] - pricesPtr[w[2]];
      const double dt = t4 - t2;

      double slope, intercept;
      if (dp == 0.0) {
        slope = 0.0; intercept = pricesPtr[w[2]];
      } else if (dt == 0.0) {
        // degenerate vertical time step: skip (unchanged behavior)
        continue;
      } else {
        slope = dp / dt;
        intercept = pricesPtr[w[2]] - slope * t2;
      }

      // Evaluate neckline at needed points
      const double neck0 = slope * timesPtr[w[0]] + intercept;
      const double neck1 = slope * timesPtr[w[1]] + intercept;
      const double neck5 = slope * timesPtr[w[5]] + intercept;

      // Buffer (epsilon-scaled) — identical formula, but avoid initializer-list max
      const double eps = std::numeric_limits<double>::epsilon();
      double mm = std::fabs(y0);
      mm = std::fmax(mm, std::fabs(y1));
      mm = std::fmax(mm, std::fabs(pricesPtr[w[2]]));
      mm = std::fmax(mm, std::fabs(pricesPtr[w[4]]));
      mm = std::fmax(mm, std::fabs(y5));
      const double buffer = eps * mm * 1e4;

      // Full gates (unchanged semantics)
      const bool shs =
        cheapSHS &&
        (y5 - neck5 > buffer) &&
        (y1 - neck1 > buffer) &&
        (neck0 - y0 > buffer);

      const bool ish =
        cheapISH &&
        (neck5 - y5 > buffer) &&
        (neck1 - y1 > buffer) &&
        (y0 - neck0 > buffer);

      if (!(shs || ish)) continue;

      // Record candidate
      Candidate C;
      for (int k = 0; k < 6; ++k) C.piv[k] = w[k];
      C.discoveryLevel = A;
      C.firstPipIndex  = tp[start] + 1;   // same as before, 1-based in subseries
      C.slope          = slope;
      C.intercept      = intercept;
      C.inverse        = ish;
      buf.push_back(C);
    }
  }

  // Steps 3–6: breakout detection and DataFrame build (unchanged semantics)
  std::sort(buf.begin(), buf.end(), [](const Candidate &A, const Candidate &B){
    return A.piv[5] < B.piv[5];
  });
  std::vector<Active> active;
  active.reserve(buf.size());
  size_t nextAct = 0;

  // Output containers (pre-reserve modestly; exact count unknown before scan)
  std::vector<std::string> out_name;           out_name.reserve(buf.size());
  std::vector<bool>        out_valid;          out_valid.reserve(buf.size());
  std::vector<int>         out_firstPrePro;    out_firstPrePro.reserve(buf.size());
  std::vector<int>         out_firstOrig;      out_firstOrig.reserve(buf.size());
  std::vector<int>         out_break;          out_break.reserve(buf.size());
  std::vector<int>         out_lvl;            out_lvl.reserve(buf.size());
  std::vector<int>         out_t0,out_t1,out_t2,out_t3,out_t4,out_t5; 
  out_t0.reserve(buf.size()); out_t1.reserve(buf.size()); out_t2.reserve(buf.size());
  out_t3.reserve(buf.size()); out_t4.reserve(buf.size()); out_t5.reserve(buf.size());
  std::vector<int>         out_tb;             out_tb.reserve(buf.size());
  std::vector<double>      out_p0,out_p1,out_p2,out_p3,out_p4,out_p5,out_pb;
  out_p0.reserve(buf.size()); out_p1.reserve(buf.size()); out_p2.reserve(buf.size());
  out_p3.reserve(buf.size()); out_p4.reserve(buf.size()); out_p5.reserve(buf.size());
  out_pb.reserve(buf.size());
  std::vector<double>      out_slope,out_intercept;
  out_slope.reserve(buf.size()); out_intercept.reserve(buf.size());

  auto addPat = [&](Candidate*C,bool valid,int brk){
    out_name.push_back(C->inverse?"iSHS":"SHS");
    out_valid.push_back(valid);
    out_firstPrePro.push_back(C->firstPipIndex);
    out_firstOrig.push_back(C->piv[0]+1);
    out_break.push_back(brk);
    out_lvl.push_back(C->discoveryLevel);
    out_t0.push_back(timesPtr[C->piv[0]]);
    out_t1.push_back(timesPtr[C->piv[1]]);
    out_t2.push_back(timesPtr[C->piv[2]]);
    out_t3.push_back(timesPtr[C->piv[3]]);
    out_t4.push_back(timesPtr[C->piv[4]]);
    out_t5.push_back(timesPtr[C->piv[5]]);
    out_p0.push_back(pricesPtr[C->piv[0]]);
    out_p1.push_back(pricesPtr[C->piv[1]]);
    out_p2.push_back(pricesPtr[C->piv[2]]);
    out_p3.push_back(pricesPtr[C->piv[3]]);
    out_p4.push_back(pricesPtr[C->piv[4]]);
    out_p5.push_back(pricesPtr[C->piv[5]]);
    if (brk==NA_INTEGER) { out_tb.push_back(NA_INTEGER); out_pb.push_back(NA_REAL); }
    else { out_tb.push_back(timesPtr[brk-1]); out_pb.push_back(pricesPtr[brk-1]); }
    out_slope.push_back(C->slope);
    out_intercept.push_back(C->intercept);
  };

  for (int j=0;j<N;++j){
    while(nextAct<buf.size()&&buf[nextAct].piv[5]==j)
      active.push_back({&buf[nextAct++]});

    const double pj=pricesPtr[j];
    const double t =timesPtr[j];

    // scan actives; erase on resolution (order preserved)
    for(auto it=active.begin();it!=active.end();){
      Candidate*C=it->c;
      const double nl=C->slope*t+C->intercept;
      const double RS = pricesPtr[C->piv[5]];  // cache RS price (micro-opt)

      bool done=false;
      if(!C->inverse){
        if(pj>RS && j!=C->piv[5]){ addPat(C,false,NA_INTEGER); done=true; }
        else if(pj<nl && j+1<N && pricesPtr[j+1]<RS){ addPat(C,true,j+1); done=true; }
      } else {
        if(pj<RS && j!=C->piv[5]){ addPat(C,false,NA_INTEGER); done=true; }
        else if(pj>nl && j+1<N && pricesPtr[j+1]>RS){ addPat(C,true,j+1); done=true; }
      }
      if(done) it=active.erase(it); else ++it;
    }
  }
  for(auto &a:active) addPat(a.c,false,NA_INTEGER);

  return DataFrame::create(
    _["patternInfo.PatternName"]         = out_name,
    _["patternInfo.validPattern"]        = out_valid,
    _["patternInfo.firstIndexinPrePro"]  = out_firstPrePro,
    _["patternInfo.firstIndexinOriginal"]= out_firstOrig,
    _["patternInfo.breakoutIndexinOrig"] = out_break,
    _["PIPlvl"]                          = out_lvl,
    _["patternInfo.timeStamp0"]          = out_t0,
    _["patternInfo.timeStamp1"]          = out_t1,
    _["patternInfo.timeStamp2"]          = out_t2,
    _["patternInfo.timeStamp3"]          = out_t3,
    _["patternInfo.timeStamp4"]          = out_t4,
    _["patternInfo.timeStamp5"]          = out_t5,
    _["patternInfo.timeStampBreakOut"]   = out_tb,
    _["patternInfo.priceStamp0"]         = out_p0,
    _["patternInfo.priceStamp1"]         = out_p1,
    _["patternInfo.priceStamp2"]         = out_p2,
    _["patternInfo.priceStamp3"]         = out_p3,
    _["patternInfo.priceStamp4"]         = out_p4,
    _["patternInfo.priceStamp5"]         = out_p5,
    _["patternInfo.priceStampBreakOut"]  = out_pb,
    _["patternInfo.necklineSlope"]       = out_slope,
    _["patternInfo.necklineIntercept"]   = out_intercept
  );
}
