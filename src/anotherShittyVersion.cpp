// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include <iostream>

using namespace Rcpp;

struct PatternMeta {
    int startIdx, endIdx;
    double slope, intercept;
    bool isSHS;
    int PIPlvl;
    int outIndex;
    int risingTops, risingLows, fallingTops, fallingLows;
};

static inline bool anotherShittyVersion_computeShapeAndNeckline_test(
    const int w[6],
    const double* datePtr,
    const double* pricePtr,
    double &slope,
    double &intercept,
    bool &isSHS
) {
    double p0 = pricePtr[w[0]], p1 = pricePtr[w[1]],
           p2 = pricePtr[w[2]], p3 = pricePtr[w[3]],
           p4 = pricePtr[w[4]], p5 = pricePtr[w[5]];

    double t2 = datePtr[w[2]], t4 = datePtr[w[4]];
    slope = (p4 - p2) / (t4 - t2);
    intercept = p2 - slope * t2;

    bool goodSHS = p0 < p1 && p0 < p2 && p1 < p3 && p5 < p3
        && p1 > slope * datePtr[w[1]] + intercept
        && p5 > slope * datePtr[w[5]] + intercept
        && p0 < slope * datePtr[w[0]] + intercept;

    bool goodISHS = p0 > p1 && p0 > p2 && p1 > p3 && p5 > p3
        && p1 < slope * datePtr[w[1]] + intercept
        && p5 < slope * datePtr[w[5]] + intercept
        && p0 > slope * datePtr[w[0]] + intercept;

    if (goodSHS) { isSHS = true; return true; }
    if (goodISHS) { isSHS = false; return true; }
    return false;
}

// [[Rcpp::export]]
List anotherShittyVersion(const List& dataList) {
    IntegerVector PIPData = dataList["PIPData"];
    List ts = dataList["TSData"];
    NumericVector date = ts["DATE"];
    NumericVector price = ts["PRICE"];

    int M = PIPData.size();
    int N = price.size();
    if (M < 6) return List::create();

    const double* datePtr = &date[0];
    const double* pricePtr = &price[0];

    std::vector<std::string> out_name;
    std::vector<int> out_pre, out_orig, out_break, out_lvl;
    std::vector<char> out_valid;
    std::vector<int> out_rt, out_rl, out_ft, out_fl;

    for (int lvl = 6; lvl <= M; ++lvl) {
        std::vector<int> pipSub(PIPData.begin(), PIPData.begin() + lvl);
        std::sort(pipSub.begin(), pipSub.end());

        for (int i = 0; i + 6 <= lvl; ++i) {
            int w[6];
            for (int k = 0; k < 6; ++k) w[k] = pipSub[i + k] - 1;

            double sl, ic; bool isSH;
            if (anotherShittyVersion_computeShapeAndNeckline_test(w, datePtr, pricePtr, sl, ic, isSH)) {
                // std::cout << "Pattern: ";
                // for (int k = 0; k < 6; ++k)
                //     std::cout << "(" << w[k] << ":" << price[w[k]] << ") ";
                // std::cout << std::endl;

                int breakoutPos = NA_INTEGER;
                for (int j = w[5] + 1; j < N; ++j) {
                    double y = sl * datePtr[j] + ic;
                    double p = pricePtr[j];
                    if ((isSH && p < y) || (!isSH && p > y)) {
                        breakoutPos = j + 1;
                        break;
                    }
                }

                out_name.push_back(isSH ? "SHS" : "iSHS");
                out_valid.push_back(breakoutPos != NA_INTEGER ? 1 : 0);
                out_pre.push_back(i + 1);  // Index into pipSub
                out_orig.push_back(w[0] + 1);
                out_break.push_back(breakoutPos);
                out_lvl.push_back(lvl);
                out_rt.push_back(0);
                out_rl.push_back(0);
                out_ft.push_back(0);
                out_fl.push_back(0);
            }
        }
    }

    LogicalVector valid(out_valid.begin(), out_valid.end());

    return DataFrame::create(
        Named("patternInfo.PatternName") = out_name,
        Named("patternInfo.validPattern") = valid,
        Named("patternInfo.firstIndexinPrePro") = out_pre,
        Named("patternInfo.firstIndexinOriginal") = out_orig,
        Named("patternInfo.breakoutIndexinOrig") = out_break,
        Named("PIPlvl") = out_lvl,
        Named("patternInfo.risingTops") = out_rt,
        Named("patternInfo.risingLows") = out_rl,
        Named("patternInfo.fallingTops") = out_ft,
        Named("patternInfo.fallingLows") = out_fl
    );
}
