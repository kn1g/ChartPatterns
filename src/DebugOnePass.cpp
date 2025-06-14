// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <vector>
#include <deque>
#include <array>
#include <algorithm>
using namespace Rcpp;

struct PatternMeta {
    int    startIdx;   // zero-based index of PIP #1 in the window
    int    endIdx;     // zero-based index of PIP #6 in the window
    double slope,
           intercept;
    bool   isSHS;
    int    PIPlvl;     // 1-based PIP level when pattern formed
};


// [[Rcpp::export]]
List debug_incrementalOnePass(const List& dataList) {
    Rcout << "Unpack Data" << std::endl;

    IntegerVector PIPData = dataList["PIPData"];

    // **This is the fix**:
    List ts = dataList["TSData"];
    NumericVector date    = ts["DATE"];
    NumericVector price   = ts["PRICE"];

    Rcout << "Unpacking Done" << std::endl;

    int M = PIPData.size(),
        N = price.size();
    if (M < 6) return List::create();

    // Phase 1: scan zig-zag and record each 6-PIP window's metadata
    std::deque<int> zz;
    zz.push_back(PIPData[0] - 1);
    zz.push_back(PIPData[1] - 1);
    int trend = (price[zz[1]] > price[zz[0]] ? +1 : -1);

    std::vector<PatternMeta> metas;
    metas.reserve(M);

    Rcout << "Phase 1 Done" << std::endl;

        for (int k = 2; k < M; ++k) {
        int idx = PIPData[k] - 1;
        double p = price[idx];
        if ((trend > 0 && p < price[zz.back()]) ||
            (trend < 0 && p > price[zz.back()])) {
            zz.push_back(idx);
            trend = -trend;
        } else {
            zz.back() = idx;
        }

        if (zz.size() >= 6) {
            std::array<int,6> w = {{
                zz[zz.size()-6], zz[zz.size()-5],
                zz[zz.size()-4], zz[zz.size()-3],
                zz[zz.size()-2], zz[zz.size()-1]
            }};

            double t2 = date[w[2]], t4 = date[w[4]];
            double p2 = price[w[2]], p4 = price[w[4]];
            double slope     = (p4 - p2) / (t4 - t2);
            double intercept = p2 - slope * t2;

            // standard Head-&-Shoulders
            bool isSHS = 
                   price[w[0]] < price[w[1]]    // first valley below first peak
                && price[w[2]] < price[w[4]]    // middle trough below right trough
                && price[w[1]] < price[w[3]]    // left shoulder peak below head peak
                && price[w[5]] < price[w[3]]    // right shoulder peak below head peak
                // both shoulders above neckline, head below
                && price[w[1]] > slope * date[w[1]] + intercept
                && price[w[5]] > slope * date[w[5]] + intercept
                && price[w[2]] < slope * date[w[2]] + intercept;

            // inverse Head-&-Shoulders
            bool isInv =
                   price[w[0]] > price[w[1]]    // first peak above first valley
                && price[w[2]] > price[w[4]]    // middle peak above right peak
                && price[w[1]] > price[w[3]]    // left shoulder trough above head trough
                && price[w[5]] > price[w[3]]    // right shoulder trough above head trough
                // both shoulders below neckline, head above
                && price[w[1]] < slope * date[w[1]] + intercept
                && price[w[5]] < slope * date[w[5]] + intercept
                && price[w[2]] > slope * date[w[2]] + intercept;

            if (isSHS || isInv) {
                metas.push_back({ 
                    w[0], 
                    w[5], 
                    slope, 
                    intercept, 
                    /* isSHS */ isSHS, 
                    /* PIPlvl */ k + 1 
                });
            }
        }
    }

    // Phase 2: single pass to resolve breakouts/invalidation
    std::vector<PatternMeta> active;
    active.reserve(metas.size() / 4);

    // accumulate into homogeneous vectors
    std::vector<std::string> out_patternName;
    std::vector<int>         out_validPattern;
    std::vector<int>         out_firstIndexinPrePro;
    std::vector<int>         out_firstIndexinOriginal;
    std::vector<int>         out_breakoutIndexinOrig;
    std::vector<int>         out_PIPlvl;

    size_t nextMeta = 0;
    std::sort(metas.begin(), metas.end(),
              [](const PatternMeta &a, const PatternMeta &b){
                  return a.endIdx < b.endIdx;
              });

    Rcout << "Phase 2 Done" << std::endl;

        for (int j = 0; j < N; ++j) {
        // add newly formed patterns
        while (nextMeta < metas.size() && metas[nextMeta].endIdx == j) {
            active.push_back(metas[nextMeta++]);
        }
        // check all actives
        for (auto it = active.begin(); it != active.end(); ) {
            auto &pm = *it;
            bool resolved = false;
            double yval = pm.slope * date[j] + pm.intercept;

            // invalidation
            if ((pm.isSHS  && price[j] > price[pm.endIdx]) ||
                (!pm.isSHS && price[j] < price[pm.endIdx])) {
                resolved = true;
            }
            // breakout
            else if (j + 1 < N &&
                     ((pm.isSHS  && price[j] < yval && price[j+1] < price[pm.endIdx]) ||
                      (!pm.isSHS && price[j] > yval && price[j+1] > price[pm.endIdx]))) {

                out_patternName.push_back(pm.isSHS ? "SHS" : "iSHS");
                out_validPattern.push_back(1);
                out_firstIndexinPrePro.push_back(pm.PIPlvl - 6);
                out_firstIndexinOriginal.push_back(pm.startIdx + 1);
                out_breakoutIndexinOrig.push_back(j + 2);
                out_PIPlvl.push_back(pm.PIPlvl);
                resolved = true;
            }

            if (resolved) {
                it = active.erase(it);
            } else {
                ++it;
            }
        }
    }

    Rcout << "Phase 3 Done" << std::endl;

        Rcpp::Rcout 
  << "sizes: name="  << out_patternName.size()
  << " valid="      << out_validPattern.size()
  << " firstPP="    << out_firstIndexinPrePro.size()
  << " firstOrig="  << out_firstIndexinOriginal.size()
  << " breakout="   << out_breakoutIndexinOrig.size()
  << " PIPlvl="     << out_PIPlvl.size()
  << "\n";

    // now build the DataFrame, knowing all lengths match
    return DataFrame::create(
      Named("patternInfo.PatternName")         = out_patternName,
      Named("patternInfo.validPattern")        = out_validPattern,
      Named("patternInfo.firstIndexinPrePro")  = out_firstIndexinPrePro,
      Named("patternInfo.firstIndexinOriginal")= out_firstIndexinOriginal,
      Named("patternInfo.breakoutIndexinOrig") = out_breakoutIndexinOrig,
      Named("PIPlvl")                          = out_PIPlvl
    );

}
