// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <vector>
#include <deque>
#include <array>
#include <algorithm>
using namespace Rcpp;

struct PatternMeta {
    int startIdx;        // zero-based index of PIP #1
    int endIdx;          // zero-based index of PIP #6
    double slope, intercept;
    bool   isSHS;
    int    PIPlvl;       // 1-based PIP level when pattern formed
    int    outIndex;     // index in the output arrays
    bool   sawNeckline;  // has neckline been crossed yet?
};

// Helper: compute shape flags & neckline
inline bool computeShapeAndNeckline_bkp(
    const std::array<int,6>& w,
    const NumericVector& date,
    const NumericVector& price,
    double &slope,
    double &intercept,
    bool &isSHS
) {
    double t0 = date[w[0]], p0 = price[w[0]];
    double t1 = date[w[1]], p1 = price[w[1]];
    double t2 = date[w[2]], p2 = price[w[2]];
    double t3 = date[w[3]], p3 = price[w[3]];
    double t4 = date[w[4]], p4 = price[w[4]];
    double t5 = date[w[5]], p5 = price[w[5]];

    slope     = (p4 - p2) / (t4 - t2);
    intercept = p2 - slope * t2;

    bool goodSHS =
           p0 < p1 && p0 < p2
        && p1 < p3 && p5 < p3
        && p1 > slope*t1 + intercept
        && p5 > slope*t5 + intercept
        && p0 < slope*t0 + intercept;

    bool goodISHS =
           p0 > p1 && p0 > p2
        && p1 > p3 && p5 > p3
        && p1 < slope*t1 + intercept
        && p5 < slope*t5 + intercept
        && p0 > slope*t0 + intercept;

    if (goodSHS) {
        isSHS = true;
        return true;
    }
    if (goodISHS) {
        isSHS = false;
        return true;
    }
    return false;
}

// [[Rcpp::export]]
List incrementalOnePass_bkp(const List& dataList) {
    // unpack
    IntegerVector PIPData = dataList["PIPData"];
    List ts               = dataList["TSData"];
    NumericVector date    = ts["DATE"];
    NumericVector price   = ts["PRICE"];
    int M = PIPData.size(), N = price.size();
    if (M < 6) return List::create();

    // Phase 1: zig-zag to collect candidate windows
    std::deque<int> zz;
    zz.push_back(PIPData[0]-1);
    zz.push_back(PIPData[1]-1);
    int trend = price[zz[1]]>price[zz[0]] ? +1 : -1;

    std::vector<PatternMeta> metas;
    metas.reserve(M);
    for (int k=2; k<M; ++k) {
        int idx = PIPData[k]-1;
        double p = price[idx];
        if ((trend>0 && p<price[zz.back()]) ||
            (trend<0 && p>price[zz.back()])) {
            zz.push_back(idx);
            trend = -trend;
        } else {
            zz.back() = idx;
        }
        if (zz.size()>=6) {
            std::array<int,6> w = {{
                zz[zz.size()-6], zz[zz.size()-5],
                zz[zz.size()-4], zz[zz.size()-3],
                zz[zz.size()-2], zz[zz.size()-1]
            }};
            double slope, intercept;
            bool isSHS;
            if (computeShapeAndNeckline_bkp(w, date, price, slope, intercept, isSHS)) {
                metas.push_back({w[0], w[5], slope, intercept, isSHS, k+1, -1, false});
            }
        }
    }

    // Phase 2: one-pass breakout/invalidation
    std::sort(metas.begin(), metas.end(),
        [](const PatternMeta &a, const PatternMeta &b){
            return a.endIdx < b.endIdx;
        });

    std::vector<PatternMeta> active;
    active.reserve(metas.size()/4);

    std::vector<std::string> out_patternName;
    LogicalVector            out_validPattern;
    std::vector<int>         out_firstIndexinPrePro,
                             out_firstIndexinOriginal,
                             out_breakoutIndexinOrig,
                             out_PIPlvl;

    size_t nextMeta = 0;
    for (int j = 0; j < N; ++j) {
        // admit new candidates
        while (nextMeta < metas.size() && metas[nextMeta].endIdx == j) {
            PatternMeta pm = metas[nextMeta++];
            out_patternName       .push_back(pm.isSHS ? "SHS" : "iSHS");
            out_validPattern      .push_back(false);
            out_firstIndexinPrePro.push_back(pm.PIPlvl - 6);
            out_firstIndexinOriginal.push_back(pm.startIdx + 1);
            out_breakoutIndexinOrig.push_back(NA_INTEGER);
            out_PIPlvl            .push_back(pm.PIPlvl);
            pm.outIndex = out_patternName.size() - 1;
            active.push_back(pm);
        }
        // scan each active
        for (auto it = active.begin(); it != active.end(); ) {
            auto &pm = *it;
            bool kill = false;
            double y = pm.slope * date[j] + pm.intercept;

            // invalidation by shoulder breach
            if ((pm.isSHS && price[j] > price[pm.endIdx]) ||
                (!pm.isSHS && price[j] < price[pm.endIdx])) {
                kill = true;
            }
            // first neckline cross
            else if (!pm.sawNeckline &&
                     ((pm.isSHS && price[j] < y) ||
                      (!pm.isSHS && price[j] > y))) {
                pm.sawNeckline = true;
            }
            // after neckline, confirm shoulder cross => breakout
            else if (pm.sawNeckline &&
                     ((pm.isSHS && price[j] < price[pm.endIdx]) ||
                      (!pm.isSHS && price[j] > price[pm.endIdx]))) {
                out_validPattern[pm.outIndex]        = true;
                out_breakoutIndexinOrig[pm.outIndex] = j + 1;  // 1-based
                kill = true;
            }

            if (kill) {
                it = active.erase(it);
            } else {
                ++it;
            }
        }
    }

    // build & return
    return DataFrame::create(
      Named("patternInfo.PatternName")         = out_patternName,
      Named("patternInfo.validPattern")        = out_validPattern,
      Named("patternInfo.firstIndexinPrePro")  = out_firstIndexinPrePro,
      Named("patternInfo.firstIndexinOriginal")= out_firstIndexinOriginal,
      Named("patternInfo.breakoutIndexinOrig") = out_breakoutIndexinOrig,
      Named("PIPlvl")                          = out_PIPlvl
    );
}
