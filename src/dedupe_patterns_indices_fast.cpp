// [[Rcpp::depends(Rcpp)]]
#include <Rcpp.h>
#include <unordered_map>
#include <string>
using namespace Rcpp;

struct Key {
  std::string name;
  int idx;
  bool operator==(const Key& o) const noexcept {
    return idx == o.idx && name == o.name;
  }
};
struct KeyHash {
  std::size_t operator()(const Key& k) const noexcept {
    std::hash<std::string> hs; std::hash<int> hi;
    return (hs(k.name) * 1315423911u) ^ (unsigned)hi(k.idx);
  }
};
struct BestRec {
  bool seen_valid = false;
  int best_lvl = INT_MAX;
  int best_row = -1; // 0-based
};

inline void maybe_update(BestRec& r, bool is_valid, int lvl, int row){
  if (is_valid) {
    if (!r.seen_valid || lvl < r.best_lvl || (lvl == r.best_lvl && row < r.best_row)) {
      r.seen_valid = true; r.best_lvl = lvl; r.best_row = row;
    }
  } else if (!r.seen_valid) { // only compete if no valid seen yet
    if (lvl < r.best_lvl || (lvl == r.best_lvl && row < r.best_row)) {
      r.best_lvl = lvl; r.best_row = row;
    }
  }
}

// [[Rcpp::export]]
IntegerVector dedupe_patterns_indices_fast(const DataFrame& df) {
  const int n = df.nrows();
  if (n == 0) return IntegerVector(0);

  CharacterVector nm  = df["patternInfo.PatternName"];
  LogicalVector   ok  = df["patternInfo.validPattern"];
  IntegerVector   f0  = df["patternInfo.firstIndexinOriginal"];
  IntegerVector   br  = df["patternInfo.breakoutIndexinOrig"];
  IntegerVector   lvl = df["PIPlvl"];

  // Pass 1: best per (name, firstIndex)
  std::unordered_map<Key, BestRec, KeyHash> best_first;
  best_first.reserve(n*1.3);
  for (int i=0;i<n;++i){
    Key k{ as<std::string>(nm[i]), f0[i] };
    auto& rec = best_first[k];
    maybe_update(rec, ok[i]==TRUE, lvl[i], i);
  }

  // Mark winners of pass 1
  std::vector<char> win1(n, 0);
  win1.shrink_to_fit();
  for (const auto& kv : best_first) {
    if (kv.second.best_row >= 0) win1[kv.second.best_row] = 1;
  }

  // Pass 2: among valid & non-NA breakout, best per (name, breakoutIndex)
  std::unordered_map<Key, BestRec, KeyHash> best_brk;
  best_brk.reserve(n/2+1);
  for (int i=0;i<n;++i){
    if (ok[i] != TRUE) continue;
    if (br[i] == NA_INTEGER) continue;
    Key k{ as<std::string>(nm[i]), br[i] };
    auto& rec = best_brk[k];
    // Here all competitors are valid, so seen_valid is irrelevant; lowest lvl wins.
    if (rec.best_row < 0 || lvl[i] < rec.best_lvl || (lvl[i]==rec.best_lvl && i < rec.best_row)) {
      rec.seen_valid = true; rec.best_lvl = lvl[i]; rec.best_row = i;
    }
  }

  std::vector<char> win2(n, 0);
  win2.shrink_to_fit();
  // Valid with non-NA breakout → only the per-key winner
  for (const auto& kv : best_brk) {
    if (kv.second.best_row >= 0) win2[kv.second.best_row] = 1;
  }
  // NA breakout → pass this stage by default
  for (int i=0;i<n;++i){
    if (br[i] == NA_INTEGER) win2[i] = 1;
  }

  // Final keep = win1 ∧ win2
  std::vector<int> keep;
  keep.reserve(std::min((int)best_first.size(), n));
  for (int i=0;i<n;++i){
    if (win1[i] && win2[i]) keep.push_back(i+1); // 1-based
  }

  // Keep original order (already preserved by scan)
  return IntegerVector(keep.begin(), keep.end());
}
