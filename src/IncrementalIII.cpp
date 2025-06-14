// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <vector>
#include <deque>
#include <array>
#include <algorithm>

using namespace Rcpp;

//------------------------------------------------------------------------------
// Helper: shape + neckline for a 6-pivot window (unchanged logic)
//------------------------------------------------------------------------------
inline bool computeShapeAndNeckline_incrementalSingleApproachIII(
    const std::array<int,6>& w,
    const NumericVector&     date,
    const NumericVector&     price,
    double&                  slope,
    double&                  intercept,
    bool&                    isSHS
) {
    double t0 = date[w[0]], p0 = price[w[0]];
    double t1 = date[w[1]], p1 = price[w[1]];
    double t2 = date[w[2]], p2 = price[w[2]];
    double t3 = date[w[3]], p3 = price[w[3]];
    double t4 = date[w[4]], p4 = price[w[4]];
    double t5 = date[w[5]], p5 = price[w[5]];

    slope     = (p4 - p2) / (t4 - t2);
    intercept = p2 - slope * t2;

    // standard H&S
    bool goodSHS = 
           p0 < p1 && p0 < p2
        && p1 < p3 && p5 < p3
        && p1 > slope*t1 + intercept
        && p5 > slope*t5 + intercept
        && p0 < slope*t0 + intercept;

    // inverse H&S
    bool goodISH = 
           p0 > p1 && p0 > p2
        && p1 > p3 && p5 > p3
        && p1 < slope*t1 + intercept
        && p5 < slope*t5 + intercept
        && p0 > slope*t0 + intercept;

    if (goodSHS) {
        isSHS = true;
        return true;
    }
    if (goodISH) {
        isSHS = false;
        return true;
    }
    return false;
}

//------------------------------------------------------------------------------
// Pattern metadata
//------------------------------------------------------------------------------
struct PatternMeta {
    int    startIdx;   // index of PIP1
    int    endIdx;     // index of PIP6
    double slope;
    double intercept;
    bool   isSHS;      // true => SHS, false => iSHS
    int    PIPlvl;     // 1-based pivot count when formed
};

//------------------------------------------------------------------------------
// One-pass SHS/iSHS detection (fixed iteration issues)
//------------------------------------------------------------------------------
 // [[Rcpp::export]]
List incrementalSingleApproachIII(const List& dataList) {
    IntegerVector PIPData = dataList["PIPData"];
    List         TS       = dataList["TSData"];
    NumericVector date    = TS["DATE"];
    NumericVector price   = TS["PRICE"];

    int M = PIPData.size(), N = price.size();
    if (M < 6) return List::create();

    std::deque<int>          zz;
    std::vector<PatternMeta> active;
    active.reserve(M/2);

    List   output;
    size_t pipPtr = 0;

    for (int j = 0; j < N; ++j) {
        // — 1) incorporate any new pivots at bar j
        while (pipPtr < (size_t)M && PIPData[pipPtr] - 1 == j) {
            int idx = PIPData[pipPtr++] - 1;

            if (zz.size() < 2) {
                zz.push_back(idx);
            } else {
                // update zig-zag
                int last = zz.back(), prev = zz[zz.size()-2];
                double p = price[idx];
                if ((price[last] > price[prev] && p < price[last]) ||
                    (price[last] < price[prev] && p > price[last])) {
                    zz.push_back(idx);
                } else {
                    zz.back() = idx;
                }
            }

            // **sliding window:** pop front if >6
            if (zz.size() > 6) {
                zz.pop_front();
            }

            // **record every time** we have exactly 6 pivots
            if (zz.size() == 6) {
                std::array<int,6> w = {{
                    zz[0], zz[1], zz[2],
                    zz[3], zz[4], zz[5]
                }};
                double slope, interc;
                bool   isSHS;
                if (computeShapeAndNeckline_incrementalSingleApproachIII(w, date, price, slope, interc, isSHS)) {
                    active.push_back({ w[0], w[5],
                                       slope, interc,
                                       isSHS,
                                       int(pipPtr) });
                }
            }
        }

        // — 2) evaluate & resolve all live patterns at bar j
        for (auto it = active.begin(); it != active.end(); ) {
            auto &pm = *it;

            // **only** skip bars *before* pivot#6; allow j==endIdx
            if (j < pm.endIdx) {
                ++it;
                continue;
            }

            double y = pm.slope * date[j] + pm.intercept;
            bool   done = false;

            // invalidation (unchanged)
            if ((pm.isSHS  && price[j] > price[pm.endIdx]) ||
                (!pm.isSHS && price[j] < price[pm.endIdx])) {
                done = true;
            }
            // breakout (exactly your two-bar test, unchanged)
            else if (j+1 < N &&
                     ((pm.isSHS  && price[j] <  y && price[j+1] < price[pm.endIdx]) ||
                      (!pm.isSHS && price[j] >  y && price[j+1] > price[pm.endIdx]))) {
                DataFrame df = DataFrame::create(
                  Named("patternInfo.PatternName")        = std::vector<std::string>{ pm.isSHS ? "SHS" : "iSHS" },
                  Named("patternInfo.validPattern")       = std::vector<bool>{ true },
                  Named("patternInfo.firstIndexinPrePro") = std::vector<int>{ pm.PIPlvl - 6 },
                  Named("patternInfo.firstIndexinOriginal") = std::vector<int>{ pm.startIdx + 1 },
                  Named("patternInfo.breakoutIndexinOrig")  = std::vector<int>{ j + 2 }
                );
                df["PIPlvl"] = IntegerVector::create(pm.PIPlvl);
                output.push_back(df);
                done = true;
            }

            if (done) {
                it = active.erase(it);
            } else {
                ++it;
            }
        }
    }

    return output;
}
