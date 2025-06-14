#include <Rcpp.h>
#include <vector>
#include <deque>
#include <array>

using namespace Rcpp;

/**
 * @brief Detect SHS/iSHS pattern in a single 6-point window
 * @param idx6 Array of 6 PIP indices (0-based) in the original price series
 * @param date Full date vector
 * @param price Full price vector
 * @return DataFrame with 5 columns; 1 row if pattern found, 0 rows otherwise
 */
DataFrame detectSingleSHSiSHS(const std::array<int,6>& idx6,
                             const NumericVector& date,
                             const NumericVector& price) {
    // Prepare output vectors
    std::vector<std::string> PatternName;
    std::vector<bool>      validPattern;
    std::vector<int>       firstIndexinPrePro;
    std::vector<int>       firstIndexinOriginal;
    std::vector<int>       breakoutIndexinOrig;

    // Extract the 6 points
    double t0 = date[idx6[0]], p0 = price[idx6[0]];
    double t1 = date[idx6[1]], p1 = price[idx6[1]];
    double t2 = date[idx6[2]], p2 = price[idx6[2]];
    double t3 = date[idx6[3]], p3 = price[idx6[3]];
    double t4 = date[idx6[4]], p4 = price[idx6[4]];
    double t5 = date[idx6[5]], p5 = price[idx6[5]];
    
    // Compute neckline: y = slope * x + intercept
    double slope     = (p4 - p2) / (t4 - t2);
    double intercept = p2 - slope * t2;
    
    // SHS shape test
    bool isSHS =
        p0 < p1 && p0 < p2 &&
        p1 < p3 && p5 < p3 &&
        p5 > slope * t5 + intercept &&
        p1 > slope * t1 + intercept &&
        p0 < slope * t0 + intercept;
    
    // iSHS shape test
    bool isISHS =
        p0 > p1 && p0 > p2 &&
        p1 > p3 && p5 > p3 &&
        p5 < slope * t5 + intercept &&
        p1 < slope * t1 + intercept &&
        p0 > slope * t0 + intercept;
    
    if (!isSHS && !isISHS) {
        // No pattern: return empty 0-row, 5-column DataFrame
        return DataFrame::create(
            Named("patternInfo.PatternName")          = PatternName,
            Named("patternInfo.validPattern")         = validPattern,
            Named("patternInfo.firstIndexinPrePro")   = firstIndexinPrePro,
            Named("patternInfo.firstIndexinOriginal") = firstIndexinOriginal,
            Named("patternInfo.breakoutIndexinOrig")  = breakoutIndexinOrig
        );
    }
    
    // Found a candidate: scan for breakout
    int orig5 = idx6[5];
    int bo = -1;
    int N  = price.size();
    for (int j = orig5 + 1; j + 1 < N; ++j) {
        double yval = slope * date[j] + intercept;
        // Invalidation
        if ((isSHS  && price[j] > p5) ||
            (isISHS && price[j] < p5)) {
            break;
        }
        // Breakout check
        if ((isSHS  && price[j] < yval && price[j+1] < p5) ||
            (isISHS && price[j] > yval && price[j+1] > p5)) {
            bo = j;
            break;
        }
    }
    
    // Populate output vectors for the single row
    PatternName.push_back(isSHS ? "SHS" : "iSHS");
    validPattern.push_back(bo >= 0);
    firstIndexinPrePro.push_back(NA_INTEGER);  // to be set by caller if needed
    firstIndexinOriginal.push_back(idx6[0] + 1); // R 1-based
    breakoutIndexinOrig.push_back( bo >= 0 ? bo + 1 : NA_INTEGER );

    return DataFrame::create(
        Named("patternInfo.PatternName")          = PatternName,
        Named("patternInfo.validPattern")         = validPattern,
        Named("patternInfo.firstIndexinPrePro")   = firstIndexinPrePro,
        Named("patternInfo.firstIndexinOriginal") = firstIndexinOriginal,
        Named("patternInfo.breakoutIndexinOrig")  = breakoutIndexinOrig
    );
}


// [[Rcpp::export]]
List incrementalPatternRex(const List& dataList) {
    List TSData = dataList["TSData"];
    IntegerVector PIPData = as<IntegerVector>(dataList["PIPData"]);
    NumericVector date = as<NumericVector>(TSData["DATE"]);
    NumericVector price = as<NumericVector>(TSData["PRICE"]);
    int M = PIPData.size();
    
    if (M < 6) return List::create();

    // Initialize zig-zag with the first two PIPs
    std::deque<int> zz;
    zz.push_back(PIPData[0] - 1);
    zz.push_back(PIPData[1] - 1);
    int trend = (price[zz[1]] > price[zz[0]]) ? +1 : -1;

    List SHSFormations;
    
    // Process each new PIP exactly once
    for (int k = 2; k < M; ++k) {
        int newIdx = PIPData[k] - 1;
        double newP = price[newIdx];
        
        // 1) O(1) update of zig-zag
        if ((trend > 0 && newP < price[zz.back()]) ||
            (trend < 0 && newP > price[zz.back()])) {
            zz.push_back(newIdx);
            trend = -trend;
        } else {
            zz.back() = newIdx;
        }
        
        // 2) test the one new 6-point window
        if (zz.size() >= 6) {
            std::array<int,6> win = {
                zz[zz.size()-6], zz[zz.size()-5], zz[zz.size()-4],
                zz[zz.size()-3], zz[zz.size()-2], zz[zz.size()-1]
            };
            DataFrame single = detectSingleSHSiSHS(win, date, price);
            if (single.nrows() == 1) {
                // set the preprocessing index (k-5) and PIP level
                single["patternInfo.firstIndexinPrePro"]   = k - 4;
                single["PIPlvl"]               = k + 1; // 1-based level
                SHSFormations.push_back(single);
            }
        }
    }

    return SHSFormations;
}

