#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include <string>
using namespace Rcpp;

// Performance‑critical compiler optimizations
#pragma GCC optimize("O3,unroll-loops,inline-functions")
#pragma GCC target("native")

// Branch‑prediction hints
#define LIKELY(x)   __builtin_expect(!!(x), 1)
#define UNLIKELY(x) __builtin_expect(!!(x), 0)

//————————————————————————————————————————————————————————————————————
// A candidate 6‑pivot pattern structure
struct Candidate {
  int     piv[6];           // 0‑based indices into original time series
  int     discoveryLevel;   // Number of PIPs in active buffer when discovered
  int     firstPipIndex;    // 1‑based position in activePIPs
  double  slope, intercept; // Neckline coefficients: price = slope*time + intercept
  bool    inverse;          // false = SHS, true = iSHS
};

// Active pattern for breakout detection
struct Active { Candidate *c; };

//————————————————————————————————————————————————————————————————————
// [[Rcpp::export]]
DataFrame twoRuns(const List& dataList) {
  // STEP 1: Unpack & validate
  List ts             = dataList["TSData"];
  NumericVector times = ts["DATE"];
  NumericVector prices= ts["PRICE"];
  IntegerVector rawPIPs = dataList["PIPData"];

  int M = rawPIPs.size(), N = times.size();
  if (UNLIKELY(M < 6)) {
    return DataFrame::create(
      _["patternInfo.PatternName"]          = std::vector<std::string>(),
      _["patternInfo.validPattern"]         = std::vector<bool>(),
      _["patternInfo.firstIndexinPrePro"]   = std::vector<int>(),
      _["patternInfo.firstIndexinOriginal"] = std::vector<int>(),
      _["patternInfo.breakoutIndexinOrig"]  = std::vector<int>(),
      _["PIPlvl"]                           = std::vector<int>(),
      
      // Pattern point timestamps
      _["patternInfo.timeStamp0"]           = std::vector<int>(),
      _["patternInfo.timeStamp1"]           = std::vector<int>(),
      _["patternInfo.timeStamp2"]           = std::vector<int>(),
      _["patternInfo.timeStamp3"]           = std::vector<int>(),
      _["patternInfo.timeStamp4"]           = std::vector<int>(),
      _["patternInfo.timeStamp5"]           = std::vector<int>(),
      _["patternInfo.timeStampBreakOut"]    = std::vector<int>(),
      
      // Pattern point prices
      _["patternInfo.priceStamp0"]          = std::vector<double>(),
      _["patternInfo.priceStamp1"]          = std::vector<double>(),
      _["patternInfo.priceStamp2"]          = std::vector<double>(),
      _["patternInfo.priceStamp3"]          = std::vector<double>(),
      _["patternInfo.priceStamp4"]          = std::vector<double>(),
      _["patternInfo.priceStamp5"]          = std::vector<double>(),
      _["patternInfo.priceStampBreakOut"]   = std::vector<double>(),
      
      // Pattern point indices (1-based for R)
      _["patternInfo.index0"]               = std::vector<int>(),
      _["patternInfo.index1"]               = std::vector<int>(),
      _["patternInfo.index2"]               = std::vector<int>(),
      _["patternInfo.index3"]               = std::vector<int>(),
      _["patternInfo.index4"]               = std::vector<int>(),
      _["patternInfo.index5"]               = std::vector<int>(),
      
      // Neckline information
      _["patternInfo.necklineSlope"]        = std::vector<double>(),
      _["patternInfo.necklineIntercept"]    = std::vector<double>()
    );
  }

  // Convert 1‑based R indices → 0‑based C++
  std::vector<int> rawP(M);
  for(int i = 0; i < M; ++i) rawP[i] = rawPIPs[i] - 1;

  // Pointer‑access for speed
  const double* __restrict timesPtr  = &times[0];
  const double* __restrict pricesPtr = &prices[0];

  // Reserve to avoid reallocations
  std::vector<Candidate> buf;
  buf.reserve(M);
  std::vector<int> activePIPs;
  activePIPs.reserve(M);
  // Must start with first & last as per spec
  activePIPs.push_back(rawP[0]);
  activePIPs.push_back(rawP[1]);

  // STEP 2: Incremental PIP processing
  for(int z = 2; z < M; ++z) {
    // Insert next PIP in time‑sorted order
    int newPipIndex = rawP[z];
    auto insertPos = std::lower_bound(activePIPs.begin(), activePIPs.end(), newPipIndex);
    int newPipPosition = insertPos - activePIPs.begin();
    activePIPs.insert(insertPos, newPipIndex);

    int activeSize = activePIPs.size();
    if (UNLIKELY(activeSize < 6)) continue;  // need at least 6 PIPs

    // Shorthand pointer to the array of PIP indices
    const int* __restrict activePipPtr = &activePIPs[0];

    // ——— Flat‑skipping neighbor finder ———
    // ——— Canonical plateau resolver: always returns leftmost index ———
    auto skipFlatLeftmost = [&](int pos) {
      double v = pricesPtr[ activePipPtr[pos] ];
      while (pos > 0 && pricesPtr[ activePipPtr[pos - 1] ] == v) {
        --pos;
      }
      return pos;
    };

    // ——— Local‑extremum test ———
    auto isLocalExtremum = [&](int pos) {
      int left  = pos - 1;
      int right = pos + 1;

      if (left < 0 || right >= activeSize) return true;

      double price  = pricesPtr[ activePipPtr[pos] ];
      double pleft  = pricesPtr[ activePipPtr[left] ];
      double pright = pricesPtr[ activePipPtr[right] ];

      return (price > pleft && price > pright)
          || (price < pleft && price < pright);
    };


    // ——— Zig‑zag validation around the new PIP ———
    int canonicalNewPos = skipFlatLeftmost(newPipPosition);
    if (canonicalNewPos != newPipPosition) continue;  // skip non-leftmost plateau members
    if (!isLocalExtremum(canonicalNewPos)) continue;  // skip non-extremum points

    // ——— Build ±5-extrema window ———
    std::vector<int> windowExtrema;
    windowExtrema.reserve(11);

    // Scan 5 extrema to the left
    std::vector<int> leftExtrema;
    leftExtrema.reserve(5);
    for (int pos = canonicalNewPos - 1; pos >= 0 && (int)leftExtrema.size() < 5; --pos) {
      int canon = skipFlatLeftmost(pos);
      if (isLocalExtremum(canon)) {
        leftExtrema.push_back(canon);
      }
    }
    std::reverse(leftExtrema.begin(), leftExtrema.end());
    windowExtrema.insert(windowExtrema.end(), leftExtrema.begin(), leftExtrema.end());

    // Add current extremum (already validated)
    windowExtrema.push_back(canonicalNewPos);

    // Scan 5 extrema to the right
    for (int pos = canonicalNewPos + 1; pos < activeSize && (int)windowExtrema.size() < 11; ++pos) {
      int canon = skipFlatLeftmost(pos);
      if (isLocalExtremum(canon)) {
        windowExtrema.push_back(canon);
      }
    }

    // Remove duplicates (safety)
    std::sort(windowExtrema.begin(), windowExtrema.end());
    windowExtrema.erase(std::unique(windowExtrema.begin(), windowExtrema.end()), windowExtrema.end());


    int E = windowExtrema.size();
    if (UNLIKELY(E < 6)) continue;

    // ——— Locate new pip inside window ———
    int newExtPos = -1;
    for (int i = 0; i < windowExtrema.size(); ++i) {
      if (windowExtrema[i] == canonicalNewPos) {
        newExtPos = i;
        break;
      }
    }

    // ——— Sliding window detection with new pip as center ———
    int minStart = std::max(0, newExtPos - 5);
    int maxStart = std::min(newExtPos, E - 6);
    if (UNLIKELY(maxStart < minStart)) continue;


    // ——— Pattern detection on each 6‑extrema block ———
    #pragma GCC push_options
    #pragma GCC optimize("O3,fast-math,unroll-loops")
    for (int start = minStart; start <= maxStart; ++start) {
      int w0 = activePipPtr[ windowExtrema[start + 0] ];
      int w1 = activePipPtr[ windowExtrema[start + 1] ];
      int w2 = activePipPtr[ windowExtrema[start + 2] ];
      int w3 = activePipPtr[ windowExtrema[start + 3] ];
      int w4 = activePipPtr[ windowExtrema[start + 4] ];
      int w5 = activePipPtr[ windowExtrema[start + 5] ];

      // Neckline
      double t2 = timesPtr[w2], p2 = pricesPtr[w2];
      double t4 = timesPtr[w4], p4 = pricesPtr[w4];
      double dt = t4 - t2, dp = p4 - p2;
      double slope, intercept;
      if      (dp == 0.0)         { slope = 0.0;            intercept = p2;          }
      else if (dt == 0.0)         { continue; /* invalid */ }
      else                        { slope = dp / dt;        intercept = p2 - slope*t2; }
      
      // Prices & times
      double y0 = pricesPtr[w0], y1 = pricesPtr[w1], y3 = pricesPtr[w3], y5 = pricesPtr[w5];
      double tt0 = timesPtr[w0], tt1 = timesPtr[w1], tt5 = timesPtr[w5];
      double neck0 = slope*tt0 + intercept;
      double neck1 = slope*tt1 + intercept;
      double neck5 = slope*tt5 + intercept;

      // Boolean flags
      bool shs = (y0 < y1) & (y0 < p2) & (y1 < y3) & (y5 < y3)
              & (y5 > neck5) & (y1 > neck1) & (y0 < neck0);
      bool ish = (y0 > y1) & (y0 > p2) & (y1 > y3) & (y5 > y3)
              & (y5 < neck5) & (y1 < neck1) & (y0 > neck0);
      if (LIKELY(!(shs | ish))) continue;

      Candidate C;
      C.piv[0] = w0; C.piv[1] = w1; C.piv[2] = w2;
      C.piv[3] = w3; C.piv[4] = w4; C.piv[5] = w5;
      C.discoveryLevel = activeSize;
      C.firstPipIndex = windowExtrema[start] + 1; // 1‑based
      C.slope = slope; C.intercept = intercept;
      C.inverse = ish;
      buf.push_back(C);
    }
    #pragma GCC pop_options
  }

  // STEP 3: Sort candidates & prepare for breakout sweep
  std::sort(buf.begin(), buf.end(),
            [&](const Candidate &A, const Candidate &B) {
              return A.piv[5] < B.piv[5];
            });

  std::vector<Active> active;
  active.reserve(buf.size());
  size_t nextAct = 0;

  std::vector<std::string> out_name;
  std::vector<bool>        out_valid;
  std::vector<int>         out_firstPrePro;
  std::vector<int>         out_firstOrig;
  std::vector<int>         out_break;
  std::vector<int>         out_lvl;
  
  // Pattern point details for debugging
  std::vector<int>    out_timeStamp0, out_timeStamp1, out_timeStamp2;
  std::vector<int>    out_timeStamp3, out_timeStamp4, out_timeStamp5;
  std::vector<double> out_priceStamp0, out_priceStamp1, out_priceStamp2;
  std::vector<double> out_priceStamp3, out_priceStamp4, out_priceStamp5;
  std::vector<int>    out_index0, out_index1, out_index2;
  std::vector<int>    out_index3, out_index4, out_index5;
  
  // Breakout and neckline details
  std::vector<int>    out_timeStampBreakOut;
  std::vector<double> out_priceStampBreakOut;
  std::vector<double> out_necklineSlope;
  std::vector<double> out_necklineIntercept;

  // STEP 4: Breakout detection
  
  // Helper lambda to populate detailed pattern information
  auto addPatternDetails = [&](Candidate *C, bool valid, int breakoutIndex) {
    out_name.push_back(C->inverse ? "iSHS" : "SHS");
    out_valid.push_back(valid);
    out_firstPrePro.push_back(C->firstPipIndex);
    out_firstOrig.push_back(C->piv[0] + 1);
    out_break.push_back(breakoutIndex);
    out_lvl.push_back(C->discoveryLevel);
    
    // Pattern point times (convert to int)
    out_timeStamp0.push_back((int)timesPtr[C->piv[0]]);
    out_timeStamp1.push_back((int)timesPtr[C->piv[1]]);
    out_timeStamp2.push_back((int)timesPtr[C->piv[2]]);
    out_timeStamp3.push_back((int)timesPtr[C->piv[3]]);
    out_timeStamp4.push_back((int)timesPtr[C->piv[4]]);
    out_timeStamp5.push_back((int)timesPtr[C->piv[5]]);
    
    // Pattern point prices
    out_priceStamp0.push_back(pricesPtr[C->piv[0]]);
    out_priceStamp1.push_back(pricesPtr[C->piv[1]]);
    out_priceStamp2.push_back(pricesPtr[C->piv[2]]);
    out_priceStamp3.push_back(pricesPtr[C->piv[3]]);
    out_priceStamp4.push_back(pricesPtr[C->piv[4]]);
    out_priceStamp5.push_back(pricesPtr[C->piv[5]]);
    
    // Pattern point indices (1-based for R)
    out_index0.push_back(C->piv[0] + 1);
    out_index1.push_back(C->piv[1] + 1);
    out_index2.push_back(C->piv[2] + 1);
    out_index3.push_back(C->piv[3] + 1);
    out_index4.push_back(C->piv[4] + 1);
    out_index5.push_back(C->piv[5] + 1);
    
    // Breakout details
    if (valid && breakoutIndex != NA_INTEGER) {
      out_timeStampBreakOut.push_back((int)timesPtr[breakoutIndex - 1]);
      out_priceStampBreakOut.push_back(pricesPtr[breakoutIndex - 1]);
    } else {
      out_timeStampBreakOut.push_back(NA_INTEGER);
      out_priceStampBreakOut.push_back(NA_REAL);
    }
    
    // Neckline details
    out_necklineSlope.push_back(C->slope);
    out_necklineIntercept.push_back(C->intercept);
  };
  
  for (int j = 0; j < N; ++j) {
    // Activate patterns completing at j
    while (nextAct < buf.size() && buf[nextAct].piv[5] == j) {
      active.push_back({ &buf[nextAct++] });
    }
    double pj = pricesPtr[j], t = timesPtr[j];

    for (auto it = active.begin(); it != active.end(); ) {
      Candidate *C = it->c;
      double neckline = C->slope * t + C->intercept;
      double rs = pricesPtr[C->piv[5]];
      bool done = false;

      if (!C->inverse) {
        // SHS bearish breakout/invalidation
        if (pj > rs && j != C->piv[5]) {
          addPatternDetails(C, false, NA_INTEGER);
          done = true;
        }
        else if (pj < neckline && j+1 < N && pricesPtr[j+1] < rs) {
          addPatternDetails(C, true, j+1);
          done = true;
        }
      } else {
        // iSHS bullish breakout/invalidation
        if (pj < rs && j != C->piv[5]) {
          addPatternDetails(C, false, NA_INTEGER);
          done = true;
        }
        else if (pj > neckline && j+1 < N && pricesPtr[j+1] > rs) {
          addPatternDetails(C, true, j+1);
          done = true;
        }
      }

      if (done) it = active.erase(it);
      else       ++it;
    }
  }

  // STEP 5: Any remaining active patterns → invalid
  for (auto &act : active) {
    Candidate *C = act.c;
    addPatternDetails(C, false, NA_INTEGER);
  }

  // STEP 6: Return
  return DataFrame::create(
    _["patternInfo.PatternName"]          = out_name,
    _["patternInfo.validPattern"]         = out_valid,
    _["patternInfo.firstIndexinPrePro"]   = out_firstPrePro,
    _["patternInfo.firstIndexinOriginal"] = out_firstOrig,
    _["patternInfo.breakoutIndexinOrig"]  = out_break,
    _["PIPlvl"]                           = out_lvl,
    
    // Pattern point timestamps
    _["patternInfo.timeStamp0"]           = out_timeStamp0,
    _["patternInfo.timeStamp1"]           = out_timeStamp1,
    _["patternInfo.timeStamp2"]           = out_timeStamp2,
    _["patternInfo.timeStamp3"]           = out_timeStamp3,
    _["patternInfo.timeStamp4"]           = out_timeStamp4,
    _["patternInfo.timeStamp5"]           = out_timeStamp5,
    _["patternInfo.timeStampBreakOut"]    = out_timeStampBreakOut,
    
    // Pattern point prices
    _["patternInfo.priceStamp0"]          = out_priceStamp0,
    _["patternInfo.priceStamp1"]          = out_priceStamp1,
    _["patternInfo.priceStamp2"]          = out_priceStamp2,
    _["patternInfo.priceStamp3"]          = out_priceStamp3,
    _["patternInfo.priceStamp4"]          = out_priceStamp4,
    _["patternInfo.priceStamp5"]          = out_priceStamp5,
    _["patternInfo.priceStampBreakOut"]   = out_priceStampBreakOut,
    
    // Pattern point indices (1-based for R)
    _["patternInfo.index0"]               = out_index0,
    _["patternInfo.index1"]               = out_index1,
    _["patternInfo.index2"]               = out_index2,
    _["patternInfo.index3"]               = out_index3,
    _["patternInfo.index4"]               = out_index4,
    _["patternInfo.index5"]               = out_index5,
    
    // Neckline information
    _["patternInfo.necklineSlope"]        = out_necklineSlope,
    _["patternInfo.necklineIntercept"]    = out_necklineIntercept
  );
}
