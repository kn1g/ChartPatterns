#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include <string>
using namespace Rcpp;

// Forward declarations
DataFrame twoRuns(const List& dataList);
Rcpp::List FastFindII_chaosRegin(IntegerVector PrePro_indexFilter,
                                 NumericVector Original_times,
                                 NumericVector Original_prices,
                                 bool debug = false);

#pragma GCC optimize("O3,unroll-loops,inline-functions")
#pragma GCC target("native")
#define LIKELY(x)   __builtin_expect(!!(x), 1)
#define UNLIKELY(x) __builtin_expect(!!(x), 0)

// [[Rcpp::export]]
DataFrame checkPipSubset(const List& dataList) {
  List ts             = dataList["TSData"];
  NumericVector times = ts["DATE"];
  NumericVector prices= ts["PRICE"];
  IntegerVector rawPIPs = dataList["PIPData"];

  int M = rawPIPs.size();
  std::vector<int> rawP(M);
  for (int i = 0; i < M; ++i) rawP[i] = rawPIPs[i] - 1;

  const double* __restrict pricesPtr = &prices[0];

  std::vector<int> activePIPs;
  activePIPs.reserve(M);
  activePIPs.push_back(rawP[0]);
  activePIPs.push_back(rawP[1]);

  for (int z = 2; z < M; ++z) {
    int newPipIndex = rawP[z];
    auto insertPos = std::lower_bound(activePIPs.begin(), activePIPs.end(), newPipIndex);
    int newPipPosition = insertPos - activePIPs.begin();
    activePIPs.insert(insertPos, newPipIndex);

    int activeSize = activePIPs.size();
    if (UNLIKELY(activeSize < 6)) continue;
    const int* __restrict activePipPtr = &activePIPs[0];

    auto skipFlatLeftmost = [&](int pos) {
      double v = pricesPtr[ activePipPtr[pos] ];
      while (pos > 0 && pricesPtr[ activePipPtr[pos - 1] ] == v) --pos;
      return pos;
    };

    auto isLocalExtremum = [&](int pos) {
      int left  = pos - 1;
      int right = pos + 1;
      if (left < 0 || right >= activeSize) return true;
      double price = pricesPtr[ activePipPtr[pos] ];
      double pleft = pricesPtr[ activePipPtr[left] ];
      double pright = pricesPtr[ activePipPtr[right] ];
      return (price > pleft && price > pright) || (price < pleft && price < pright);
    };

    int canonicalNewPos = skipFlatLeftmost(newPipPosition);
    if (canonicalNewPos != newPipPosition) continue;
    if (!isLocalExtremum(canonicalNewPos)) continue;

    std::vector<int> windowExtrema;
    windowExtrema.reserve(11);

    std::vector<int> leftExtrema;
    leftExtrema.reserve(5);
    for (int pos = canonicalNewPos - 1; pos >= 0 && (int)leftExtrema.size() < 5; --pos) {
      int canon = skipFlatLeftmost(pos);
      if (isLocalExtremum(canon)) leftExtrema.push_back(canon);
    }
    std::reverse(leftExtrema.begin(), leftExtrema.end());
    windowExtrema.insert(windowExtrema.end(), leftExtrema.begin(), leftExtrema.end());

    windowExtrema.push_back(canonicalNewPos);

    for (int pos = canonicalNewPos + 1; pos < activeSize && (int)windowExtrema.size() < 11; ++pos) {
      int canon = skipFlatLeftmost(pos);
      if (isLocalExtremum(canon)) windowExtrema.push_back(canon);
    }

    std::sort(windowExtrema.begin(), windowExtrema.end());
    windowExtrema.erase(std::unique(windowExtrema.begin(), windowExtrema.end()), windowExtrema.end());

    std::vector<int> origWindow;
    origWindow.reserve(windowExtrema.size());
    for (int w : windowExtrema) origWindow.push_back(activePIPs[w]);

    if (origWindow.size() >= 6) {
      IntegerVector windowVec(origWindow.begin(), origWindow.end());

      NumericVector queryTimes(origWindow.size());
      NumericVector queryPrices(origWindow.size());
      for (size_t i = 0; i < origWindow.size(); ++i) {
        queryTimes[i] = times[origWindow[i]];
        queryPrices[i] = prices[origWindow[i]];
      }

      List chaosResult = FastFindII_chaosRegin(windowVec, queryTimes, queryPrices);
      List chaosPatterns = chaosResult["patterns"];
      DataFrame twoRunResult = twoRuns(List::create(
        _["TSData"] = List::create(_["DATE"] = queryTimes, _["PRICE"] = queryPrices),
        _["PIPData"] = windowVec
      ));

      IntegerVector chaosFirst = chaosResult.containsElementNamed("firstIndexinOriginal") ?
        chaosResult["firstIndexinOriginal"] : IntegerVector();
      IntegerVector chaosBreak = chaosResult.containsElementNamed("breakoutIndexinOrig") ?
        chaosResult["breakoutIndexinOrig"] : IntegerVector();

      IntegerVector runFirst = twoRunResult["patternInfo.firstIndexinOriginal"];
      IntegerVector runBreak = twoRunResult["patternInfo.breakoutIndexinOrig"];

      Rcout << "PIP level " << z+1 << " — chaos vs twoRuns:\n";
      for (int i = 0; i < std::min(runFirst.size(), chaosFirst.size()); ++i) {
        Rcout << "  chaos: (" << chaosFirst[i] << ", " << chaosBreak[i] << ") | "
              << "twoRuns: (" << runFirst[i] << ", " << runBreak[i] << ")\n";
      }
    }
  }

  return DataFrame::create(Named("status") = "Completed");
}
