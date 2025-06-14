// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <vector>
#include <array>
#include <algorithm>
#include <cstring>  // for memmove

using namespace Rcpp;

// metadata for each pattern candidate
struct PatternMeta {
    int startIdx, endIdx;
    double slope, intercept;
    bool   isSHS;
    int    PIPlvl, outIndex;
    bool   sawNeckline;
};

// compute SHS / iSHS shape + neckline
static inline bool computeShapeAndNeckline(
    const int w[6],
    const double *datePtr,
    const double *pricePtr,
    double &slope,
    double &intercept,
    bool &isSHS
) {
    double p0 = pricePtr[w[0]];
    double p1 = pricePtr[w[1]];
    double p2 = pricePtr[w[2]];
    double p3 = pricePtr[w[3]];
    double p4 = pricePtr[w[4]];
    double p5 = pricePtr[w[5]];

    double t2 = datePtr[w[2]];
    double t4 = datePtr[w[4]];
    slope     = (p4 - p2) / (t4 - t2);
    intercept = p2 - slope * t2;

    bool goodSHS =
           p0 < p1 && p0 < p2
        && p1 < p3 && p5 < p3
        && p1 > slope*datePtr[w[1]] + intercept
        && p5 > slope*datePtr[w[5]] + intercept
        && p0 < slope*datePtr[w[0]] + intercept;

    bool goodISHS =
           p0 > p1 && p0 > p2
        && p1 > p3 && p5 > p3
        && p1 < slope*datePtr[w[1]] + intercept
        && p5 < slope*datePtr[w[5]] + intercept
        && p0 > slope*datePtr[w[0]] + intercept;

    if (goodSHS)      { isSHS = true;  return true; }
    if (goodISHS)     { isSHS = false; return true; }
    return false;
}

// [[Rcpp::export]]
List incrementalOnePass(const List& dataList) {
    IntegerVector PIPData = dataList["PIPData"];
    List ts               = dataList["TSData"];
    NumericVector date    = ts["DATE"];
    NumericVector price   = ts["PRICE"];
    int M = PIPData.size(), N = price.size();
    if (M < 6) return List::create();

    const double *datePtr  = &date[0];
    const double *pricePtr = &price[0];

    // Phase 1: fixed-size zig-zag buffer
    int zzArr[6];
    int zzSize = 2;
    zzArr[0] = PIPData[0] - 1;
    zzArr[1] = PIPData[1] - 1;
    int trend = pricePtr[zzArr[1]] > pricePtr[zzArr[0]] ? +1 : -1;

    std::vector<PatternMeta> metas;
    metas.reserve(M);

    for (int k = 2; k < M; ++k) {
        int idx = PIPData[k] - 1;
        double p = pricePtr[idx];
        bool flip = (trend > 0 && p < pricePtr[zzArr[zzSize-1]])
                 || (trend < 0 && p > pricePtr[zzArr[zzSize-1]]);

        if (flip) {
            if (zzSize < 6) {
                zzArr[zzSize++] = idx;
            } else {
                std::memmove(zzArr, zzArr+1, 5 * sizeof(int));
                zzArr[5] = idx;
            }
            trend = -trend;
        } else {
            if (zzSize < 6) {
                zzArr[zzSize-1] = idx;
            } else {
                zzArr[5] = idx;
            }
        }

        if (zzSize >= 6) {
            int w[6];
            std::memcpy(w, zzArr, 6 * sizeof(int));
            double slope, intercept;
            bool isSHS;
            if (computeShapeAndNeckline(w, datePtr, pricePtr, slope, intercept, isSHS)) {
                metas.emplace_back(PatternMeta{w[0], w[5], slope, intercept, isSHS, k+1, -1, false});
            }
        }
    }

    // Phase 2: sort and scan
    std::sort(metas.begin(), metas.end(),
              [](auto &a, auto &b){ return a.endIdx < b.endIdx; });

    size_t nextMeta = 0;
    std::vector<PatternMeta> active;
    active.reserve(metas.size()/4);

    // output buffers
    std::vector<std::string> out_patternName; out_patternName.reserve(metas.size());
    std::vector<int>         out_firstPre;    out_firstPre.reserve(metas.size());
    std::vector<int>         out_firstOrig;   out_firstOrig.reserve(metas.size());
    std::vector<int>         out_breakIdx;    out_breakIdx.reserve(metas.size());
    std::vector<int>         out_PIPlvl;      out_PIPlvl.reserve(metas.size());
    std::vector<char>        validFlag;       validFlag.reserve(metas.size());

    for (int j = 0; j < N; ++j) {
        double t = datePtr[j];
        // admit new
        while (nextMeta < metas.size() && metas[nextMeta].endIdx == j) {
            auto pm = metas[nextMeta++];
            out_patternName.emplace_back(pm.isSHS ? "SHS" : "iSHS");
            validFlag.push_back(0);
            out_firstPre.push_back(pm.PIPlvl - 6);
            out_firstOrig.push_back(pm.startIdx + 1);
            out_breakIdx.push_back(NA_INTEGER);
            out_PIPlvl.push_back(pm.PIPlvl);
            pm.outIndex = (int)out_patternName.size() - 1;
            active.push_back(pm);
        }

        // single-sweep removal
        int write = 0;
        for (int read = 0; read < (int)active.size(); ++read) {
            auto &pm = active[read];
            bool kill = false;
            double y = pm.slope * t + pm.intercept;
            double currP = pricePtr[j];

            if ((pm.isSHS && currP > pricePtr[pm.endIdx]) ||
                (!pm.isSHS && currP < pricePtr[pm.endIdx])) {
                kill = true;
            }
            else if (!pm.sawNeckline &&
                     ((pm.isSHS && currP < y) ||
                      (!pm.isSHS && currP > y))) {
                pm.sawNeckline = true;
            }
            else if (pm.sawNeckline &&
                     ((pm.isSHS && currP < pricePtr[pm.endIdx]) ||
                      (!pm.isSHS && currP > pricePtr[pm.endIdx]))) {
                validFlag[pm.outIndex] = 1;
                out_breakIdx[pm.outIndex] = j + 1;
                kill = true;
            }

            if (!kill) active[write++] = pm;
        }
        active.resize(write);
    }

    // convert validFlag to LogicalVector
    LogicalVector out_valid(validFlag.size());
    for (size_t i = 0; i < validFlag.size(); ++i)
        out_valid[i] = validFlag[i];

    return DataFrame::create(
        Named("patternInfo.PatternName")          = out_patternName,
        Named("patternInfo.validPattern")         = out_valid,
        Named("patternInfo.firstIndexinPrePro")   = out_firstPre,
        Named("patternInfo.firstIndexinOriginal") = out_firstOrig,
        Named("patternInfo.breakoutIndexinOrig")  = out_breakIdx,
        Named("PIPlvl")                           = out_PIPlvl
    );
}
