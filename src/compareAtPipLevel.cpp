#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include <string>
#include <set>
#include <sstream>
using namespace Rcpp;

// Forward declaration
List FastFindII_chaosRegin(IntegerVector PrePro_indexFilter,
                           NumericVector Original_times,
                           NumericVector Original_prices);

// [[Rcpp::export]]
List compareAtPipLevel(const List& dataList, int pipLevel) {
  List ts = dataList["TSData"];
  NumericVector times = ts["DATE"];
  NumericVector prices = ts["PRICE"];
  IntegerVector rawPIPs = dataList["PIPData"];

  int M = rawPIPs.size();
  if (pipLevel < 2 || pipLevel >= M) {
    stop("pipLevel must be between 2 and number_of_PIPs-1");
  }

  int prefixLen = pipLevel + 1;
  std::vector<int> rawP(prefixLen);
  for (int i = 0; i < prefixLen; ++i) rawP[i] = rawPIPs[i] - 1;
  std::sort(rawP.begin(), rawP.end());
  std::vector<int> activePIPs = rawP;

  int activeSize = activePIPs.size();
  const int* __restrict activePipPtr = &activePIPs[0];

  // === NEW: Directional reversal zigzag detection ===
  std::vector<int> windowExtrema;
  int prevDir = 0;

  for (int i = 1; i < activeSize; ++i) {
    double prevPrice = prices[activePipPtr[i - 1]];
    double currPrice = prices[activePipPtr[i]];
    int dir = (currPrice > prevPrice) ? 1 : (currPrice < prevPrice) ? -1 : 0;

    if (dir == 0) continue;

    if (prevDir != 0 && dir != prevDir) {
      int extremumPos = i - 1;
      if (windowExtrema.empty() || extremumPos != windowExtrema.back()) {
        windowExtrema.push_back(extremumPos);
      }
    }

    prevDir = dir;
  }

  if (activeSize > 1) {
    int lastPos = activeSize - 1;
    if (windowExtrema.empty() || lastPos != windowExtrema.back()) {
      windowExtrema.push_back(lastPos);
    }
  }

  std::vector<int> fastFindIndicesVec;
  for (int extremaPos : windowExtrema) {
    fastFindIndicesVec.push_back(activePipPtr[extremaPos]);
  }
  IntegerVector filteredIndices = wrap(fastFindIndicesVec);

  // Debug: check min and print first few entries
  int minIdx = *std::min_element(filteredIndices.begin(), filteredIndices.end());
  // if (minIdx != 0) {
  //   Rcout << "⚠️ filteredIndices does not start at 0. First few entries: ";
  //   for (int i = 0; i < std::min(5, (int)filteredIndices.size()); ++i) {
  //     Rcout << filteredIndices[i] << " ";
  //   }
  //   Rcout << "\n";
  // }
  

  List chaosRes;
  std::set<std::string> fastFindPatternHashes;
  if (filteredIndices.size() >= 6) {
    chaosRes = FastFindII_chaosRegin(filteredIndices, times, prices);
    if (chaosRes.containsElementNamed("patternInfo")) {
      DataFrame Features2 = as<DataFrame>(chaosRes["Features2"]);
      NumericVector priceStamp0 = Features2["priceStamp0"];
      NumericVector priceStamp1 = Features2["priceStamp1"];
      NumericVector priceStamp2 = Features2["priceStamp2"];
      NumericVector priceStamp3 = Features2["priceStamp3"];
      NumericVector priceStamp4 = Features2["priceStamp4"];
      NumericVector priceStamp5 = Features2["priceStamp5"];
      for (int i = 0; i < priceStamp0.size(); ++i) {
        std::string hash = std::to_string(priceStamp0[i]) + "," +
                           std::to_string(priceStamp1[i]) + "," +
                           std::to_string(priceStamp2[i]) + "," +
                           std::to_string(priceStamp3[i]) + "," +
                           std::to_string(priceStamp4[i]) + "," +
                           std::to_string(priceStamp5[i]);
        fastFindPatternHashes.insert(hash);
      }
    }
  }

  std::set<std::string> twoRunsHashes;
  int E = windowExtrema.size();
  if (E >= 6) {
    for (int start = 0; start <= E - 6; ++start) {
      int w0 = activePipPtr[windowExtrema[start + 0]];
      int w1 = activePipPtr[windowExtrema[start + 1]];
      int w2 = activePipPtr[windowExtrema[start + 2]];
      int w3 = activePipPtr[windowExtrema[start + 3]];
      int w4 = activePipPtr[windowExtrema[start + 4]];
      int w5 = activePipPtr[windowExtrema[start + 5]];

      double t2 = times[w2], p2 = prices[w2];
      double t4 = times[w4], p4 = prices[w4];
      double dt = t4 - t2;
      if (dt == 0.0) continue;
      double slope = (p4 - p2) / dt;
      double intercept = p2 - slope * t2;

      double y0 = prices[w0], y1 = prices[w1], y3 = prices[w3], y5 = prices[w5];
      double tt0 = times[w0], tt1 = times[w1], tt5 = times[w5];
      double neck0 = slope * tt0 + intercept;
      double neck1 = slope * tt1 + intercept;
      double neck5 = slope * tt5 + intercept;

      bool shs = (y0 < y1) && (y0 < p2) && (y1 < y3) && (y5 < y3) &&
                 (y5 > neck5) && (y1 > neck1) && (y0 < neck0);
      bool ish = (y0 > y1) && (y0 > p2) && (y1 > y3) && (y5 > y3) &&
                 (y5 < neck5) && (y1 < neck1) && (y0 > neck0);

      if (shs || ish) {
        std::string hash = std::to_string(y0) + "," +
                           std::to_string(y1) + "," +
                           std::to_string(p2) + "," +
                           std::to_string(y3) + "," +
                           std::to_string(p4) + "," +
                           std::to_string(y5);
        twoRunsHashes.insert(hash);
      }
    }
  }

  std::vector<std::string> onlyInFastFind;
  for (const auto& h : fastFindPatternHashes) {
    if (!twoRunsHashes.count(h)) onlyInFastFind.push_back(h);
  }

  std::vector<std::string> onlyInTwoRuns;
  for (const auto& h : twoRunsHashes) {
    if (!fastFindPatternHashes.count(h)) onlyInTwoRuns.push_back(h);
  }

  bool hasDisagreement = !(onlyInFastFind.empty() && onlyInTwoRuns.empty());

  return List::create(Named("FastFindHashes") = fastFindPatternHashes,
                      Named("twoRunsHashes") = twoRunsHashes,
                      Named("onlyInFastFind") = onlyInFastFind,
                      Named("onlyInTwoRuns") = onlyInTwoRuns,
                      Named("hasDisagreement") = hasDisagreement);
}


// [[Rcpp::export]]
List compareAllPipLevels(const List& dataList) {
  IntegerVector rawPIPs = as<IntegerVector>(dataList["PIPData"]);
  int maxPipLevel = rawPIPs.size();

  for (int pipLevel = 7; pipLevel <= maxPipLevel-1; ++pipLevel) {
    // Rcout << "\n=== Testing PIP level " << pipLevel << " ===" << std::endl;
    List result = compareAtPipLevel(dataList, pipLevel);
    bool hasDisagreement = as<bool>(result["hasDisagreement"]);
    if (hasDisagreement) {
      Rcout << "\n*** FIRST DISAGREEMENT FOUND at PIP level " << pipLevel << " ***" << std::endl;
      return result;
    }
  }

  Rcout << "\n*** NO DISAGREEMENTS FOUND across all PIP levels ***" << std::endl;
  return List::create(Named("message") = "No disagreements found");
}
