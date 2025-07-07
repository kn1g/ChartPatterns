// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include <cstring>
using namespace Rcpp;

// Structure to hold admitted pattern metadata
struct PatternMeta {
    int startIdx;       // 0-based first pivot in original series
    int endIdx;         // 0-based last pivot
    double slope;
    double intercept;
    bool   isSHS;
    int    PIPlvl;      // creation level (number of PIPs consumed)
    int    outIndex;    // index in output arrays
};

// Check if 6 pivots in w[] form SHS or inverse, compute neckline
static inline bool computeShapeAndNeckline_fastPatternRexOptimized(
    const int w[6], const double *datePtr, const double *pricePtr,
    double &slope, double &intercept, bool &isSHS
) {
    double p0 = pricePtr[w[0]], p1 = pricePtr[w[1]], p2 = pricePtr[w[2]],
           p3 = pricePtr[w[3]], p4 = pricePtr[w[4]], p5 = pricePtr[w[5]];
    double t2 = datePtr[w[2]], t4 = datePtr[w[4]];
    slope     = (p4 - p2) / (t4 - t2);
    intercept = p2 - slope * t2;
    bool goodSHS =
           p0 < p1 && p0 < p2 && p1 < p3 && p5 < p3
        && p1 > slope * datePtr[w[1]] + intercept
        && p5 > slope * datePtr[w[5]] + intercept
        && p0 < slope * datePtr[w[0]] + intercept;
    bool goodISHS =
           p0 > p1 && p0 > p2 && p1 > p3 && p5 > p3
        && p1 < slope * datePtr[w[1]] + intercept
        && p5 < slope * datePtr[w[5]] + intercept
        && p0 > slope * datePtr[w[0]] + intercept;
    if (goodSHS) { isSHS = true; return true; }
    if (goodISHS) { isSHS = false; return true; }
    return false;
}

// [[Rcpp::export]]
List fastPatternRexOptimized_bkp(const List& dataList) {
    // Unpack inputs
    IntegerVector PIP1 = dataList["PIPData"];    // 1-based discovery order
    List ts            = dataList["TSData"];
    NumericVector date = ts["DATE"];
    NumericVector price= ts["PRICE"];
    int M = PIP1.size(), N = price.size();
    if (M < 6) return DataFrame::create();

    // Map each 0-based pivot index to its 1-based creation level
    std::vector<int> creationLevel(N, -1);
    for (int lvl = 0; lvl < M; ++lvl) {
        int idx0 = PIP1[lvl] - 1;
        creationLevel[idx0] = lvl + 1;
    }

    // Phase A: admit patterns upon arrival of each new pivot
    std::vector<int> sortedPrefix;
    sortedPrefix.reserve(M);
    std::vector<PatternMeta> candidates;
    candidates.reserve(M);

    const double *datePtr  = &date[0];
    const double *pricePtr = &price[0];
    int outCount = 0;

    for (int lvl = 0; lvl < M; ++lvl) {
        // Insert new pivot into sortedPrefix
        int idx = PIP1[lvl] - 1;
        auto it = std::lower_bound(sortedPrefix.begin(), sortedPrefix.end(), idx);
        sortedPrefix.insert(it, idx);
        // Only admit windows once we have at least 6 pivots
        if ((int)sortedPrefix.size() >= 6) {
            int k = it - sortedPrefix.begin();  // position of new pivot
            // Generate all 6-pivot windows ending at k
            for (int s = std::max(0, k - 5); s <= k; ++s) {
                if (s + 5 >= (int)sortedPrefix.size()) break;
                int w[6];
                for (int i = 0; i < 6; ++i) w[i] = sortedPrefix[s + i];
                double sl, ic; bool isSH;
                if (computeShapeAndNeckline_fastPatternRexOptimized(w, datePtr, pricePtr, sl, ic, isSH)) {
                    // Admit candidate
                    PatternMeta pm = { w[0], w[5], sl, ic, isSH, lvl + 1, outCount };
                    candidates.push_back(pm);
                    outCount++;
                }
            }
        }
    }

    // Prepare outputs
    int P = candidates.size();
    std::vector<std::string> name(P);
    std::vector<int> prePro(P), orig(P), breakout(P, NA_INTEGER), level(P);
    std::vector<char> valid(P, 0);

    for (int i = 0; i < P; ++i) {
        name[i]    = candidates[i].isSHS ? "SHS" : "iSHS";
        prePro[i]  = creationLevel[candidates[i].startIdx];
        orig[i]    = candidates[i].startIdx + 1;
        level[i]   = candidates[i].PIPlvl;
    }

    // Phase B: single sweep for breakouts/invalidation
    for (int j = 0; j < N; ++j) {
        double t = datePtr[j], p = pricePtr[j];
        for (auto &pm : candidates) {
            if (pm.outIndex < 0) continue;  // already processed
            if (j < pm.endIdx) continue;
            double y = pm.slope * t + pm.intercept;
            // breakout
            if ((pm.isSHS  && p <  y) ||
                (!pm.isSHS && p >  y)) {
                valid[pm.outIndex]     = 1;
                breakout[pm.outIndex]  = j + 1;
                pm.outIndex = -1;
            }
            // invalidation
            else if ((pm.isSHS  && p >  pricePtr[pm.endIdx]) ||
                     (!pm.isSHS && p <  pricePtr[pm.endIdx])) {
                valid[pm.outIndex]     = 0;
                breakout[pm.outIndex]  = NA_INTEGER;
                pm.outIndex = -1;
            }
        }
    }

    // Build DataFrame
    LogicalVector validLV(P);
    for (int i = 0; i < P; ++i) validLV[i] = valid[i];

    return DataFrame::create(
        Named("patternInfo.PatternName")          = name,
        Named("patternInfo.validPattern")         = validLV,
        Named("patternInfo.firstIndexinPrePro")   = prePro,
        Named("patternInfo.firstIndexinOriginal") = orig,
        Named("patternInfo.breakoutIndexinOrig")  = breakout,
        Named("PIPlvl")                           = level
    );
}
