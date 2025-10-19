#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include <string>
#include <limits>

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
DataFrame twoRuns(const List& dataList) {
  // STEP 1: Unpack & validate inputs
  List ts               = dataList["TSData"];
  NumericVector times   = ts["DATE"];
  NumericVector prices  = ts["PRICE"];
  IntegerVector rawPIPs = dataList["PIPData"];

  int M = rawPIPs.size(), N = times.size();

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

  // Active PIPs, start with first two
  std::vector<int> activePIPs;
  activePIPs.reserve(M);
  activePIPs.push_back(rawP[0]);
  activePIPs.push_back(rawP[1]);

    // gleich nach rawP befüllen:
    int neg=0, geN=0;
    for (int i=0;i<M;++i){
      if (rawP[i] < 0) ++neg;
      if (rawP[i] >= N) ++geN;
    }

  // Step 2: incremental processing
  for (int z = 2; z < M; ++z) {
    int newPip = rawP[z];
    auto it = std::lower_bound(activePIPs.begin(), activePIPs.end(), newPip);
    int newPos = it - activePIPs.begin();
    activePIPs.insert(it, newPip);

    int A = activePIPs.size();
    if (A < 6) continue;

    // Build subseries of prices at active PIPs
    NumericVector subPrices(A);
    for (int i = 0; i < A; ++i)
      subPrices[i] = pricesPtr[ activePIPs[i] ];

    // Global TP detection
    IntegerVector tp = FindTurningPoints(subPrices) - 1;
    std::vector<int> windowExt;
    windowExt.reserve(tp.size());
    for (int i = 0; i < tp.size(); ++i) {
      int pos = tp[i];
      if (pos >= 0 && pos < A) windowExt.push_back(pos);
    }
    std::sort(windowExt.begin(), windowExt.end());
    int E = windowExt.size();
    if (E < 6) continue;

    // Map the inserted PIP to the nearest TP position.
    // If newPos isn't itself a TP, use the TP immediately to its left (or 0 if none).
    int newExtPos;
    {
      auto itNear = std::lower_bound(windowExt.begin(), windowExt.end(), newPos);
      newExtPos = static_cast<int>(itNear - windowExt.begin());
      if (newExtPos > 0 && (itNear == windowExt.end() || *itNear != newPos))
        --newExtPos;  // <-- fallback to left neighbor TP
    }

    // Scan a tight band: up to 6 TPs back, and **one** window to the right.
    int minStart = std::max(0, newExtPos - 6);
    int maxStart = std::min(newExtPos + 1, E - 6);  // <-- +1 is important

    for (int start = minStart; start <= maxStart; ++start) {
      int w[6];
      for (int k = 0; k < 6; ++k)
        w[k] = activePIPs[ windowExt[start + k] ];

      // Compute neckline
      double t2 = timesPtr[w[2]], p2 = pricesPtr[w[2]];
      double t4 = timesPtr[w[4]], p4 = pricesPtr[w[4]];
      double dt = t4 - t2, dp = p4 - p2;
      double slope, intercept;
      if      (dp == 0.0)         { slope = 0.0;            intercept = p2; }
      else if (dt == 0.0)         { continue; }
      else                        { slope = dp/dt;          intercept = p2 - slope*t2; }

      // Price checks
      double y0 = pricesPtr[w[0]], y1 = pricesPtr[w[1]];
      double y3 = pricesPtr[w[3]], y5 = pricesPtr[w[5]];
      double neck0 = slope*timesPtr[w[0]] + intercept;
      double neck1 = slope*timesPtr[w[1]] + intercept;
      double neck5 = slope*timesPtr[w[5]] + intercept;

      // Inside your sliding‐window loop, before computing shs/ish:
      double eps = std::numeric_limits<double>::epsilon();  
      // Scale ε up to your price magnitudes, e.g. 1e4×machine‐epsilon
      double buffer = eps * std::max({fabs(y0), fabs(y1), fabs(p2), fabs(p4), fabs(y5)}) * 1e4;

      bool shs = 
        (y0 < y1) && (y0 < p2) && (y1 < y3) && (y5 < y3)
        // require shoulders strictly above line by >buffer
        && (y5 - neck5 > buffer)
        && (y1 - neck1 > buffer)
        // require head strictly below line by >buffer
        && (neck0 - y0 > buffer);

      bool ish = 
        (y0 > y1) && (y0 > p2) && (y1 > y3) && (y5 > y3)
        // bullish shoulders strictly below line
        && (neck5 - y5 > buffer)
        && (neck1 - y1 > buffer)
        // head strictly above line
        && (y0 - neck0 > buffer);

      if (!(shs || ish)) continue;

      // Record candidate
      Candidate C;
      for (int k = 0; k < 6; ++k) C.piv[k] = w[k];
      C.discoveryLevel = A;
      C.firstPipIndex  = windowExt[start] + 1;
      C.slope          = slope;
      C.intercept      = intercept;
      C.inverse        = ish;
      buf.push_back(C);
    }
  }

  // Steps 3–6: breakout detection and DataFrame build (unchanged)
  std::sort(buf.begin(), buf.end(), [](const Candidate &A, const Candidate &B){
    return A.piv[5] < B.piv[5];
  });
  std::vector<Active> active;
  active.reserve(buf.size());
  size_t nextAct = 0;

  // Output containers
  std::vector<std::string> out_name;
  std::vector<bool>        out_valid;
  std::vector<int>         out_firstPrePro, out_firstOrig, out_break, out_lvl;
  std::vector<int>         out_t0,out_t1,out_t2,out_t3,out_t4,out_t5;
  std::vector<int>         out_tb;
  std::vector<double>      out_p0,out_p1,out_p2,out_p3,out_p4,out_p5,out_pb;
  std::vector<double>      out_slope,out_intercept;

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
    double pj=pricesPtr[j], t=timesPtr[j];
    for(auto it=active.begin();it!=active.end();){
      Candidate*C=it->c;
      double nl=C->slope*t+C->intercept;
      bool done=false;
      if(!C->inverse){
        if(pj>pricesPtr[C->piv[5]]&&j!=C->piv[5]){addPat(C,false,NA_INTEGER);done=true;}
        else if(pj<nl&&j+1<N&&pricesPtr[j+1]<pricesPtr[C->piv[5]]){addPat(C,true,j+1);done=true;}
      } else {
        if(pj<pricesPtr[C->piv[5]]&&j!=C->piv[5]){addPat(C,false,NA_INTEGER);done=true;}
        else if(pj>nl&&j+1<N&&pricesPtr[j+1]>pricesPtr[C->piv[5]]){addPat(C,true,j+1);done=true;}
      }
      if(done) it=active.erase(it); else ++it;
    }
  }
  for(auto &a:active) addPat(a.c,false,NA_INTEGER);

  return DataFrame::create(
    _["patternInfo.PatternName"]       = out_name,
    _["patternInfo.validPattern"]      = out_valid,
    _["patternInfo.firstIndexinPrePro"]= out_firstPrePro,
    _["patternInfo.firstIndexinOriginal"]=out_firstOrig,
    _["patternInfo.breakoutIndexinOrig"]=out_break,
    _["PIPlvl"]                        = out_lvl,
    _["patternInfo.timeStamp0"]        = out_t0,
    _["patternInfo.timeStamp1"]        = out_t1,
    _["patternInfo.timeStamp2"]        = out_t2,
    _["patternInfo.timeStamp3"]        = out_t3,
    _["patternInfo.timeStamp4"]        = out_t4,
    _["patternInfo.timeStamp5"]        = out_t5,
    _["patternInfo.timeStampBreakOut"] = out_tb,
    _["patternInfo.priceStamp0"]        = out_p0,
    _["patternInfo.priceStamp1"]        = out_p1,
    _["patternInfo.priceStamp2"]        = out_p2,
    _["patternInfo.priceStamp3"]        = out_p3,
    _["patternInfo.priceStamp4"]        = out_p4,
    _["patternInfo.priceStamp5"]        = out_p5,
    _["patternInfo.priceStampBreakOut"] = out_pb,
    _["patternInfo.necklineSlope"]      = out_slope,
    _["patternInfo.necklineIntercept"]  = out_intercept
  );
}