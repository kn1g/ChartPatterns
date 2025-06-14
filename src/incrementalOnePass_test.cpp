// [[Rcpp::plugins(cpp11)]]
// One-pass SHS/iSHS detection with zigzag metrics and breakout tracking.
// Merged pivot scanning, shape detection, and breakout/invalidation into a single time-series pass.
// __Optimizations & Structure__:
// 1. **Unified loop**: iterate once over timestamps (j=0..N-1), handling pivots and active patterns inline.
// 2. **On-the-fly admission**: when j matches the next pivot index, update zigzag and immediately
//    form new candidates, eliminating separate pivot loop and sorting step.
// 3. **Fixed-size buffer**: 6-element on-stack array `zzArr` for zigzag points, no heap deque.
// 4. **Raw pointers**: `datePtr`/`pricePtr` bypass Rcpp accessors for speed.
// 5. **In-place filter**: single read/write sweep to remove inactive patterns.
// 6. **Pre-reserved outputs**: all vectors reserve once to avoid reallocations.

#include <Rcpp.h>
#include <vector>
#include <cstring>
#include <algorithm>
using namespace Rcpp;

/**
 * @struct PatternMeta
 * @brief Stores a candidate pattern's endpoints, neckline, type, metrics, and output index.
 */
struct PatternMeta {
    int startIdx, endIdx;
    double slope, intercept;
    bool   isSHS;
    int    PIPlvl;
    int    outIndex;
    bool   sawNeckline;
    int    risingTops, risingLows;
    int    fallingTops, fallingLows;
};

/**
 * @brief Compute if six pivots w[] form SHS or iSHS, return neckline params.
 */
static inline bool computeShapeAndNeckline_test(
    const int w[6], const double *datePtr, const double *pricePtr,
    double &slope, double &intercept, bool &isSHS
) {
    double p0=pricePtr[w[0]], p1=pricePtr[w[1]], p2=pricePtr[w[2]];
    double p3=pricePtr[w[3]], p4=pricePtr[w[4]], p5=pricePtr[w[5]];
    double t2=datePtr[w[2]], t4=datePtr[w[4]];
    slope=(p4-p2)/(t4-t2);
    intercept=p2-slope*t2;
    bool goodSHS =
           p0<p1 && p0<p2 && p1<p3 && p5<p3
        && p1> slope*datePtr[w[1]]+intercept
        && p5> slope*datePtr[w[5]]+intercept
        && p0< slope*datePtr[w[0]]+intercept;
    bool goodISHS=
           p0>p1 && p0>p2 && p1>p3 && p5>p3
        && p1< slope*datePtr[w[1]]+intercept
        && p5< slope*datePtr[w[5]]+intercept
        && p0> slope*datePtr[w[0]]+intercept;


    if(goodSHS){isSHS=true;
        // Debug log: print window values and flags
    // Rcpp::Rcout << "DEBUG computeShapeAndNeckline: w=[";
    // for(int i=0;i<6;++i) Rcpp::Rcout << w[i] << (i<5?"," : "] ");
    // Rcpp::Rcout << "prices=[";
    // Rcpp::Rcout << "p0=" << p0 << " p1=" << p1 << " p2=" << p2 << " p3=" << p3 << " p4=" << p4 << " p5=" << p5;
    // Rcpp::Rcout << " slope=" << slope << " intercept=" << intercept;
    // Rcpp::Rcout << " goodSHS=" << goodSHS << " goodISHS=" << goodISHS << "\n";
    return true;} 
    if(goodISHS){isSHS=false;
        // Debug log: print window values and flags
    // Rcpp::Rcout << "DEBUG computeShapeAndNeckline: w=[";
    // for(int i=0;i<6;++i) Rcpp::Rcout << w[i] << (i<5?"," : "] ");
    // Rcpp::Rcout << "prices=[";
    // Rcpp::Rcout << "p0=" << p0 << " p1=" << p1 << " p2=" << p2 << " p3=" << p3 << " p4=" << p4 << " p5=" << p5;
    // Rcpp::Rcout << " slope=" << slope << " intercept=" << intercept;
    // Rcpp::Rcout << " goodSHS=" << goodSHS << " goodISHS=" << goodISHS << "\n";
    return true;} 
    return false;
}

// [[Rcpp::export]]
List incrementalOnePass_test(const List& dataList) {
    // Unpack inputs
    IntegerVector PIPData = dataList["PIPData"];
    List ts               = dataList["TSData"];
    NumericVector date    = ts["DATE"];
    NumericVector price   = ts["PRICE"];
    int N=price.size();
    if(M<6) return List::create();

    // Unpack your “creation‐order” pip list (1‐based R → 0‐based C++)
    IntegerVector pipOrder = dataList["PIPData"];
    int M = pipOrder.size();

    // Build a time‐sorted copy (0‐based)
    std::vector<int> pipSorted(M);
    for(int i = 0; i < M; ++i) {
        pipSorted[i] = pipOrder[i] - 1;
    }
    std::sort(pipSorted.begin(), pipSorted.end());

    // And a reverse‐lookup: for each time index, what was its creation‐order level?
    std::vector<int> creationLevel(N, -1);
    for(int lvl = 0; lvl < M; ++lvl) {
        creationLevel[ pipOrder[lvl] - 1 ] = lvl + 1;  // store 1‐based PIPlvl
    }

    // Replace your old `size_t pipPtr = 2;` with:
    size_t sortedPtr = 2;  // next pivot in chronological order (skip first two)

    // Raw pointers
    const double *datePtr=&date[0], *pricePtr=&price[0];

    // Zigzag init: first two PIPs
    int zzArr[6]; zzArr[0]=PIPData[0]-1; zzArr[1]=PIPData[1]-1;
    int zzSize=2;
    int trend = pricePtr[zzArr[1]]>pricePtr[zzArr[0]]?+1:-1;
    double lastTop=pricePtr[zzArr[1]], lastLow=pricePtr[zzArr[0]];
    int risingTops=0, fallingTops=0, risingLows=0, fallingLows=0;

    size_t pipPtr=2;  // index in PIPData for next pivot
    std::vector<PatternMeta> active;
    active.reserve(M/4);

    // Prepare output containers
    std::vector<std::string> out_name; out_name.reserve(M);
    std::vector<int> out_pre, out_orig, out_break, out_lvl;
    out_pre.reserve(M); out_orig.reserve(M); out_break.reserve(M); out_lvl.reserve(M);
    std::vector<char> out_valid; out_valid.reserve(M);
    std::vector<int> out_rt, out_rl, out_ft, out_fl;
    out_rt.reserve(M); out_rl.reserve(M); out_ft.reserve(M); out_fl.reserve(M);

    // Main single pass over time series
    for(int j=0;j<N;++j){
        // A) Check if current index is next pivot
        if (sortedPtr < pipSorted.size() && j == pipSorted[sortedPtr]) {
            // Determine its PIPlvl from the reverse‐lookup table:
            int thisPIPlvl = creationLevel[j];

            double p=pricePtr[j];
            bool flip=(trend>0 && p<pricePtr[zzArr[zzSize-1]])
                     ||(trend<0 && p>pricePtr[zzArr[zzSize-1]]);
            if(flip){
                // update zigzag metrics
                bool isTop = p>pricePtr[zzArr[zzSize-1]];
                if(isTop){
                    if(p>lastTop){risingTops++;fallingTops=0;} else{fallingTops++;risingTops=0;}
                    lastTop=p;
                } else {
                    if(p>lastLow){risingLows++;fallingLows=0;} else{fallingLows++;risingLows=0;}
                    lastLow=p;
                }
                // update buffer
                if(zzSize<6) zzArr[zzSize++]=j;
                else{ std::memmove(zzArr,zzArr+1,5*sizeof(int)); zzArr[5]=j; }
                trend=-trend;
                // shape test if buffer full
                if(zzSize>=6){ int w[6]; std::memcpy(w,zzArr,6*sizeof(int));
                    double sl,ic; bool isSH;
                    if(computeShapeAndNeckline_test(w,datePtr,pricePtr,sl,ic,isSH)){
                        // admit new candidate
                        PatternMeta pm = {
                            w[0], w[5], sl, ic, isSH,
                            thisPIPlvl,   // PIPlvl: number of pivots used
                            -1, false,
                            risingTops, risingLows,
                            fallingTops, fallingLows
                        };
                        // stash into active list
                        active.push_back(pm);
                        // initialize its output slot
                        out_name.push_back(pm.isSHS?"SHS":"iSHS");
                        out_valid.push_back(0);

                        out_pre.push_back((pm.PIPlvl - 6) + 1);
                        out_orig.push_back(pm.startIdx+1);
                        out_break.push_back(NA_INTEGER);
                        out_lvl.push_back(pm.PIPlvl);

                        out_rt.push_back(pm.risingTops);
                        out_rl.push_back(pm.risingLows);
                        out_ft.push_back(pm.fallingTops);
                        out_fl.push_back(pm.fallingLows);

                        active.back().outIndex = (int)out_name.size()-1;

                        sortedPtr++;
                    }
                }
            } else {
                // update last pivot without flipping
                if(zzSize<6) zzArr[zzSize-1]=j;
                else zzArr[5]=j;
            }
            pipPtr++;
        }

        // B) Scan active patterns for invalidation or breakout
        int write=0;
        for(int i=0;i<(int)active.size();++i){ auto &pm=active[i]; bool kill=false;
            double y=pm.slope*datePtr[j]+pm.intercept;
            double cur=pricePtr[j];
            if((pm.isSHS && cur>pricePtr[pm.endIdx]) ||
               (!pm.isSHS && cur<pricePtr[pm.endIdx])){
                kill=true;
            } else if(!pm.sawNeckline &&
                      ((pm.isSHS && cur<y) || (!pm.isSHS && cur>y))){
                pm.sawNeckline=true;
            } else if(pm.sawNeckline &&
                      ((pm.isSHS && cur<pricePtr[pm.endIdx]) ||
                       (!pm.isSHS && cur>pricePtr[pm.endIdx]))){
                out_valid[pm.outIndex]=1;
                out_break[pm.outIndex]=j+1;
                kill=true;
            }
            if(!kill) active[write++]=pm;
        }
        active.resize(write);
    }

    // Convert valid flags and return DataFrame
    LogicalVector valid(out_valid.size());
    for(size_t i=0;i<out_valid.size();++i) valid[i]=out_valid[i];
    return DataFrame::create(
        Named("patternInfo.PatternName")          = out_name,
        Named("patternInfo.validPattern")         = valid,
        Named("patternInfo.firstIndexinPrePro")   = out_pre,
        Named("patternInfo.firstIndexinOriginal") = out_orig,
        Named("patternInfo.breakoutIndexinOrig")  = out_break,
        Named("PIPlvl")                           = out_lvl,
        Named("patternInfo.risingTops")           = out_rt,
        Named("patternInfo.risingLows")           = out_rl,
        Named("patternInfo.fallingTops")          = out_ft,
        Named("patternInfo.fallingLows")          = out_fl
    );
}
