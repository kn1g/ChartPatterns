#include <Rcpp.h>
#include <vector>
#include <string>
#include <algorithm>
#include <iostream>

using namespace Rcpp;

static inline bool computeSHS(
    const int w[6],
    const double* time,
    const double* price,
    double& slope,
    double& intercept,
    bool& isSHS
) {
    double p0 = price[w[0]], p1 = price[w[1]],
           p2 = price[w[2]], p3 = price[w[3]],
           p4 = price[w[4]], p5 = price[w[5]];

    double t2 = time[w[2]], t4 = time[w[4]];
    if (t2 == t4) return false;

    slope     = (p4 - p2) / (t4 - t2);
    intercept = p2 - slope * t2;

    bool SHS  = p0 < p1 && p0 < p2 && p1 < p3 && p5 < p3 &&
                p1 > (slope * time[w[1]] + intercept) &&
                p5 > (slope * time[w[5]] + intercept) &&
                p0 < (slope * time[w[0]] + intercept);

    bool iSHS = p0 > p1 && p0 > p2 && p1 > p3 && p5 > p3 &&
                p1 < (slope * time[w[1]] + intercept) &&
                p5 < (slope * time[w[5]] + intercept) &&
                p0 > (slope * time[w[0]] + intercept);

    if (SHS) { isSHS = true; return true; }
    if (iSHS) { isSHS = false; return true; }

    return false;
}

// [[Rcpp::export]]
DataFrame detectSHSPatterns_111(List dataList) {

    IntegerVector PIP = dataList["PIPData"];
    List ts = dataList["TSData"];
    NumericVector date = ts["DATE"];
    NumericVector price = ts["PRICE"];

    int N = price.size(), M = PIP.size();
    if (M < 6) return DataFrame::create();

    std::vector<int> pipSorted(M);
    for (int i = 0; i < M; ++i) pipSorted[i] = PIP[i] - 1;
    std::sort(pipSorted.begin(), pipSorted.end());

    const double* datePtr  = REAL(date);
    const double* pricePtr = REAL(price);

    std::vector<std::string> name;
    std::vector<int> idx_pre, idx_orig, idx_break, lvl;
    std::vector<char> valid;
    std::vector<int> rt, rl, ft, fl;

    int lastAccepted = -10;

    for (int i = 0; i + 5 < M; ++i) {
        int w[6];
        for (int j = 0; j < 6; ++j) w[j] = pipSorted[i + j];

        double slope, intercept; bool isSHS;
        if (!computeSHS(w, datePtr, pricePtr, slope, intercept, isSHS)) continue;

        if (w[0] <= lastAccepted) continue;
        lastAccepted = w[5];

        int breakout = NA_INTEGER;
        for (int j = w[5] + 1; j < N; ++j) {
            double y = slope * datePtr[j] + intercept;
            if ((isSHS && pricePtr[j] < y) || (!isSHS && pricePtr[j] > y)) {
                breakout = j + 1;
                break;
            }
        }

        name.push_back(isSHS ? "SHS" : "iSHS");
        valid.push_back(breakout != NA_INTEGER ? 1 : 0);
        idx_pre.push_back(i + 1);
        idx_orig.push_back(w[0] + 1);
        idx_break.push_back(breakout);
        lvl.push_back(M);
        rt.push_back(0);
        rl.push_back(0);
        ft.push_back(0);
        fl.push_back(0);
    }

    return DataFrame::create(
        Named("patternInfo.PatternName")        = name,
        Named("patternInfo.validPattern")       = LogicalVector(valid.begin(), valid.end()),
        Named("patternInfo.firstIndexinPrePro") = idx_pre,
        Named("patternInfo.firstIndexinOriginal") = idx_orig,
        Named("patternInfo.breakoutIndexinOrig") = idx_break,
        Named("PIPlvl")                         = lvl,
        Named("patternInfo.risingTops")         = rt,
        Named("patternInfo.risingLows")         = rl,
        Named("patternInfo.fallingTops")        = ft,
        Named("patternInfo.fallingLows")        = fl
    );
}
