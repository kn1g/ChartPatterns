// [[Rcpp::depends(Rcpp)]]
#include <Rcpp.h>
#include <vector>
#include <cmath>
#include <limits>
using namespace Rcpp;

// --- helpers ---------------------------------------------------------------

static inline int lower_bound_idx(const double* a, int n, double target) {
  int lo = 0, hi = n;
  while (lo < hi) {
    int mid = lo + ((hi - lo) >> 1);
    if (a[mid] < target) lo = mid + 1; else hi = mid;
  }
  return lo;
}

static inline void fetch_at_least(
    const double* times, const double* prices, int n,
    double cutoff,
    int& out_time, double& out_price
){
  int idx = lower_bound_idx(times, n, cutoff);
  if (idx >= n) {
    out_time = NA_INTEGER;
    out_price = NA_REAL;
  } else {
    out_time  = (int)std::llround(times[idx]);
    out_price = prices[idx];
  }
}

// Pull a column by trying a list of candidate names; also enforce length == K
template <typename VEC>
VEC pull_col_checked(const DataFrame& df,
                     const std::vector<std::string>& names,
                     int K,
                     const char* whatFor) {
  SEXP col = R_NilValue;
  std::string found;
  for (const auto& nm : names) {
    if (df.containsElementNamed(nm.c_str())) {
      col = df[nm];
      found = nm;
      break;
    }
  }
  if (col == R_NilValue) {
    std::string tried;
    for (size_t i = 0; i < names.size(); ++i) {
      if (i) tried += ", ";
      tried += names[i];
    }
    stop("augment_breakout_windows_safe: required column not found for %s. "
         "Tried: %s", whatFor, tried.c_str());
  }
  VEC v = as<VEC>(col);
  if (v.size() != K) {
    stop("augment_breakout_windows_safe: column '%s' length %d != nrows %d",
         found.c_str(), v.size(), K);
  }
  return v;
}

// [[Rcpp::export]]
DataFrame augment_breakout_windows_safe(const List& dataList, const SEXP patternsSEXP) {
  if (!Rf_isFrame(patternsSEXP)) {
    stop("augment_breakout_windows_safe: 'patterns' must be a data.frame (got type %s)",
         type2name(patternsSEXP));
  }
  DataFrame patterns(patternsSEXP);
  const int K = patterns.nrows();

  // TSData
  List ts              = dataList["TSData"];
  NumericVector timesN = ts["DATE"];
  NumericVector pricesN= ts["PRICE"];
  const double* times  = &timesN[0];
  const double* prices = &pricesN[0];
  const int N          = timesN.size();

  // Required pattern columns (try a few aliases for robustness)
  LogicalVector valid = pull_col_checked<LogicalVector>(
    patterns,
    {"patternInfo.validPattern", "validPattern", "pattern.valid", "valid"},
    K, "valid flag"
  );

  IntegerVector t0 = pull_col_checked<IntegerVector>(
    patterns,
    {"patternInfo.timeStamp0", "timeStamp0", "t0"},
    K, "timeStamp0"
  );

  IntegerVector t5 = pull_col_checked<IntegerVector>(
    patterns,
    {"patternInfo.timeStamp5", "timeStamp5", "t5"},
    K, "timeStamp5"
  );

  IntegerVector tbr = pull_col_checked<IntegerVector>(
    patterns,
    {"patternInfo.timeStampBreakOut", "patternInfo.timeStampBreakout",
     "timeStampBreakOut", "timeStampBreakout", "tBreakOut", "tBO"},
    K, "timeStampBreakOut"
  );

  // Prepare outputs
  IntegerVector abs_t1(K),  abs_t3(K),  abs_t5(K),  abs_t10(K),
                abs_t20(K), abs_t30(K), abs_t40(K), abs_t60(K);
  NumericVector abs_p1(K),  abs_p3(K),  abs_p5(K),  abs_p10(K),
                abs_p20(K), abs_p30(K), abs_p40(K), abs_p60(K);

  IntegerVector rel_t_1_3(K), rel_t_1_2(K), rel_t_3_4(K),
                rel_t_1(K),   rel_t_2(K),   rel_t_4(K);
  NumericVector rel_p_1_3(K), rel_p_1_2(K), rel_p_3_4(K),
                rel_p_1(K),   rel_p_2(K),   rel_p_4(K);

  // Process rows
  for (int i = 0; i < K; ++i) {
    if (!valid[i] || tbr[i] == NA_INTEGER) {
      abs_t1[i]=abs_t3[i]=abs_t5[i]=abs_t10[i]=abs_t20[i]=abs_t30[i]=abs_t40[i]=abs_t60[i]=NA_INTEGER;
      abs_p1[i]=abs_p3[i]=abs_p5[i]=abs_p10[i]=abs_p20[i]=abs_p30[i]=abs_p40[i]=abs_p60[i]=NA_REAL;
      rel_t_1_3[i]=rel_t_1_2[i]=rel_t_3_4[i]=rel_t_1[i]=rel_t_2[i]=rel_t_4[i]=NA_INTEGER;
      rel_p_1_3[i]=rel_p_1_2[i]=rel_p_3_4[i]=rel_p_1[i]=rel_p_2[i]=rel_p_4[i]=NA_REAL;
      continue;
    }

    const double t_break = (double)tbr[i];

    // Absolute windows
    fetch_at_least(times, prices, N, t_break +  1.0, abs_t1[i],  abs_p1[i]);
    fetch_at_least(times, prices, N, t_break +  3.0, abs_t3[i],  abs_p3[i]);
    fetch_at_least(times, prices, N, t_break +  5.0, abs_t5[i],  abs_p5[i]);
    fetch_at_least(times, prices, N, t_break + 10.0, abs_t10[i], abs_p10[i]);
    fetch_at_least(times, prices, N, t_break + 20.0, abs_t20[i], abs_p20[i]);
    fetch_at_least(times, prices, N, t_break + 30.0, abs_t30[i], abs_p30[i]);
    fetch_at_least(times, prices, N, t_break + 40.0, abs_t40[i], abs_p40[i]);
    fetch_at_least(times, prices, N, t_break + 60.0, abs_t60[i], abs_p60[i]);

    // Relative windows
    int t0i = t0[i], t5i = t5[i];
    if (t0i != NA_INTEGER && t5i != NA_INTEGER) {
      double span = (double)(t5i - t0i);
      if (span < 0) span = 0;

      double d_1_3 = std::ceil(span * (1.0/3.0));
      double d_1_2 = std::ceil(span * (1.0/2.0));
      double d_3_4 = std::ceil(span * (3.0/4.0));
      double d_1   = std::ceil(span * 1.0);
      double d_2   = std::ceil(span * 2.0);
      double d_4   = std::ceil(span * 4.0);

      fetch_at_least(times, prices, N, t_break + d_1_3, rel_t_1_3[i], rel_p_1_3[i]);
      fetch_at_least(times, prices, N, t_break + d_1_2, rel_t_1_2[i], rel_p_1_2[i]);
      fetch_at_least(times, prices, N, t_break + d_3_4, rel_t_3_4[i], rel_p_3_4[i]);
      fetch_at_least(times, prices, N, t_break + d_1,   rel_t_1[i],   rel_p_1[i]);
      fetch_at_least(times, prices, N, t_break + d_2,   rel_t_2[i],   rel_p_2[i]);
      fetch_at_least(times, prices, N, t_break + d_4,   rel_t_4[i],   rel_p_4[i]);
    } else {
      rel_t_1_3[i]=rel_t_1_2[i]=rel_t_3_4[i]=rel_t_1[i]=rel_t_2[i]=rel_t_4[i]=NA_INTEGER;
      rel_p_1_3[i]=rel_p_1_2[i]=rel_p_3_4[i]=rel_p_1[i]=rel_p_2[i]=rel_p_4[i]=NA_REAL;
    }
  }

  return DataFrame::create(
    _["followAbs.time1"]  = abs_t1,   _["followAbs.price1"]  = abs_p1,
    _["followAbs.time3"]  = abs_t3,   _["followAbs.price3"]  = abs_p3,
    _["followAbs.time5"]  = abs_t5,   _["followAbs.price5"]  = abs_p5,
    _["followAbs.time10"] = abs_t10,  _["followAbs.price10"] = abs_p10,
    _["followAbs.time20"] = abs_t20,  _["followAbs.price20"] = abs_p20,
    _["followAbs.time30"] = abs_t30,  _["followAbs.price30"] = abs_p30,
    _["followAbs.time40"] = abs_t40,  _["followAbs.price40"] = abs_p40,
    _["followAbs.time60"] = abs_t60,  _["followAbs.price60"] = abs_p60,

    _["followRel.timeSpan1_3"] = rel_t_1_3, _["followRel.priceSpan1_3"] = rel_p_1_3,
    _["followRel.timeSpan1_2"] = rel_t_1_2, _["followRel.priceSpan1_2"] = rel_p_1_2,
    _["followRel.timeSpan3_4"] = rel_t_3_4, _["followRel.priceSpan3_4"] = rel_p_3_4,
    _["followRel.timeSpan1"]   = rel_t_1,   _["followRel.priceSpan1"]   = rel_p_1,
    _["followRel.timeSpan2"]   = rel_t_2,   _["followRel.priceSpan2"]   = rel_p_2,
    _["followRel.timeSpan4"]   = rel_t_4,   _["followRel.priceSpan4"]   = rel_p_4
  );
}
