// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <vector>
#include <deque>
#include <array>
#include <algorithm>

using namespace Rcpp;

//------------------------------------------------------------------------------
// Helper: compute shape flags and neckline parameters for a 6-pivot window
//------------------------------------------------------------------------------
inline bool computeShapeAndNeckline_incrementalSingleApproachII(
    const std::array<int,6>& idx6,
    const NumericVector&     date,
    const NumericVector&     price,
    double&                  out_slope,
    double&                  out_intercept,
    bool&                    out_isSHS,
    bool&                    out_isISHS
) {
    double t0 = date[idx6[0]], p0 = price[idx6[0]];
    double t1 = date[idx6[1]], p1 = price[idx6[1]];
    double t2 = date[idx6[2]], p2 = price[idx6[2]];
    double p3 = price[idx6[3]];
    double t4 = date[idx6[4]], p4 = price[idx6[4]];
    double t5 = date[idx6[5]], p5 = price[idx6[5]];

    out_slope     = (p4 - p2) / (t4 - t2);
    out_intercept = p2 - out_slope * t2;

    // standard Head-&-Shoulders
    out_isSHS =
           p0 < p1 && p0 < p2    // first trough below shoulders
        && p1 < p3              // left shoulder peak below head
        && p5 < p3              // right shoulder peak below head
        && p1 > out_slope * t1 + out_intercept
        && p5 > out_slope * t5 + out_intercept
        && p0 < out_slope * t0 + out_intercept;

    // inverse Head-&-Shoulders
    out_isISHS =
           p0 > p1 && p0 > p2    // first peak above shoulders
        && p1 > p3              // left shoulder trough above head trough
        && p5 > p3              // right shoulder trough above head trough
        && p1 < out_slope * t1 + out_intercept
        && p5 < out_slope * t5 + out_intercept
        && p0 > out_slope * t0 + out_intercept;

    return (out_isSHS || out_isISHS);
}

//------------------------------------------------------------------------------
// Metadata for each 6-pivot window
//------------------------------------------------------------------------------
struct PatternMeta {
    int    startIdx;
    int    endIdx;
    double slope;
    double intercept;
    bool   isSHS;
    int    PIPlvl;
};

//------------------------------------------------------------------------------
// incrementalSingleApproachII: true one-pass SHS/iSHS detection (O(N+M))
//------------------------------------------------------------------------------
// [[Rcpp::export]]
List incrementalSingleApproachII(const List& dataList) {
    IntegerVector PIPData = dataList["PIPData"];
    List ts                = dataList["TSData"];
    NumericVector date     = ts["DATE"];
    NumericVector price    = ts["PRICE"];

    int M = PIPData.size(), N = price.size();
    if (M < 6) return List::create();

    size_t pipPtr = 0;
    std::deque<int> zz;
    std::vector<PatternMeta> active;
    active.reserve(M / 2);

    List output;

    for (int j = 0; j < N; ++j) {
        // 1) incorporate any new PIPs at this index
        while (pipPtr < (size_t)M && PIPData[pipPtr] - 1 == j) {
            int idx = PIPData[pipPtr++] - 1;
            if (zz.size() < 2) {
                zz.push_back(idx);
            } else {
                double p    = price[idx];
                int last    = zz.back();
                int prev    = zz[zz.size() - 2];
                // update zig-zag
                if ((price[last] > price[prev] && p < price[last]) ||
                    (price[last] < price[prev] && p > price[last])) {
                    zz.push_back(idx);
                } else {
                    zz.back() = idx;
                }
            }
            // if a new 6-pivot window forms, compute its metadata
            if (zz.size() >= 6) {
                std::array<int,6> w = {{
                    zz[zz.size()-6], zz[zz.size()-5],
                    zz[zz.size()-4], zz[zz.size()-3],
                    zz[zz.size()-2], zz[zz.size()-1]
                }};
                double slope, interc;
                bool isSHS, isISHS;
                if (computeShapeAndNeckline_incrementalSingleApproachII(
                        w, date, price,
                        slope, interc,
                        isSHS, isISHS)) {
                    // only track true SHS or iSHS
                    active.push_back({ w[0], w[5], slope, interc,
                                       isSHS, (int)pipPtr });
                }
            }
        }

        // 2) evaluate & resolve all active patterns at tick j
        for (auto it = active.begin(); it != active.end();) {
            auto &pm = *it;
            bool resolved = false;
            double y = pm.slope * date[j] + pm.intercept;

            // invalidation
            if ((pm.isSHS  && price[j] > price[pm.endIdx]) ||
                (!pm.isSHS && price[j] < price[pm.endIdx])) {
                resolved = true;
            }
            // breakout
            else if (j+1 < N &&
                     ((pm.isSHS  && price[j] < y && price[j+1] < price[pm.endIdx]) ||
                      (!pm.isSHS && price[j] > y && price[j+1] > price[pm.endIdx]))) {
                DataFrame df = DataFrame::create(
                    Named("patternInfo.PatternName")        = std::vector<std::string>{ pm.isSHS ? "SHS" : "iSHS" },
                    Named("patternInfo.validPattern")       = std::vector<bool>{ true },
                    Named("patternInfo.firstIndexinPrePro") = std::vector<int>{ pm.PIPlvl - 6 },
                    Named("patternInfo.firstIndexinOriginal") = std::vector<int>{ pm.startIdx + 1 },
                    Named("patternInfo.breakoutIndexinOrig")  = std::vector<int>{ j + 2 }
                );
                df["PIPlvl"] = IntegerVector::create(pm.PIPlvl);
                output.push_back(df);
                resolved = true;
            }

            if (resolved) {
                it = active.erase(it);
            } else {
                ++it;
            }
        }
    }

    return output;
}
