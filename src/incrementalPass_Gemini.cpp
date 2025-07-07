// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <vector>
#include <cstring>   // For memcpy and memmove
#include <algorithm> // For std::sort
#include <deque>     // For std::deque (zigzag buffer)

// Define NA_REAL for double type and NA_INTEGER for int type for R compatibility
#ifndef NA_REAL
#define NA_REAL R_NaReal
#endif
#ifndef NA_INTEGER
#define NA_INTEGER R_NaInt
#endif

// ---------------------------------------------------------------------------------
// Structure to hold metadata for each active SHS/iSHS candidate pattern
// ---------------------------------------------------------------------------------
struct PatternMeta {
    int startIdx, endIdx;      // 0-based indices of first (p0) and last (p5) pivot in original series
    double slope, intercept;   // Neckline line: y = slope * x + intercept
    bool   isSHS;              // true if Shoulder-Head-Shoulder, false if inverse SHS
    int    PIPlvl;             // Abstraction level (creation order) of the newest pivot (p5)
    int    outIndex;           // Position in output vectors where this pattern's data is stored
    bool   sawNeckline;        // Flag: true if price has crossed the neckline at least once
    // Zigzag metrics at the point of pattern admission
    int    risingTops;
    int    risingLows;
    int    fallingTops;
    int    fallingLows;
};

// ---------------------------------------------------------------------------------
// computeShapeAndNeckline_test:
// Determines if six given pivot indices form a valid SHS or iSHS pattern.
// Calculates and returns the neckline parameters (slope, intercept) and pattern type (isSHS).
// Returns true if a valid pattern is found, false otherwise.
// ---------------------------------------------------------------------------------
static inline bool computeShapeAndNeckline_test(
    const int w[6],            // Array of 6 chronological pivot indices (0-based)
    const double *datePtr,     // Pointer to the original time series DATE data
    const double *pricePtr,    // Pointer to the original time series PRICE data
    double &slope,             // Output: calculated neckline slope
    double &intercept,         // Output: calculated neckline intercept
    bool &isSHS                // Output: true if SHS, false if iSHS
) {
    // Load the six pivot prices for easier reference using the provided indices
    double p0 = pricePtr[w[0]]; // leftmost pivot
    double p1 = pricePtr[w[1]]; // Left Shoulder
    double p2 = pricePtr[w[2]]; // Left Neckline Point
    double p3 = pricePtr[w[3]]; // Head
    double p4 = pricePtr[w[4]]; // Right Neckline Point
    double p5 = pricePtr[w[5]]; // Right Shoulder

    // Load dates for the two neckline endpoints (p2 and p4)
    double t2 = datePtr[w[2]];
    double t4 = datePtr[w[4]];

    // Ensure neckline points are distinct in time to avoid division by zero
    if (t4 == t2) {
        return false; // Cannot form a valid neckline
    }

    // Compute slope and intercept of the neckline (line passing through (t2,p2) and (t4,p4))
    slope = (p4 - p2) / (t4 - t2);
    intercept = p2 - slope * t2; // intercept such that line(t2)=p2

    // Calculate neckline values at the times of p0, p1, and p5 for pattern criteria checks
    double neckline_at_p0 = slope * datePtr[w[0]] + intercept;
    double neckline_at_p1 = slope * datePtr[w[1]] + intercept;
    double neckline_at_p5 = slope * datePtr[w[5]] + intercept;

    // SHS (bearish) pattern criteria checks:
    bool goodSHS =
           p0 < p1 &&     // p0 (pattern start) is a low before p1 (left shoulder peak)
           p0 < p2 &&     // p0 is below p2 (left neckline trough)
           p1 < p3 &&     // p1 (left shoulder) is lower than p3 (head peak)
           p5 < p3 &&     // p5 (right shoulder) is lower than p3 (head peak)
           p1 > neckline_at_p1 && // Left shoulder must be above the neckline
           p5 > neckline_at_p5 && // Right shoulder must be above the neckline
           p0 < neckline_at_p0 && // Pattern start (p0) must be below the neckline
           p5 < p1;       // Right shoulder must be lower than the left shoulder

    // iSHS (bullish inverse) pattern criteria checks (mirror of SHS):
    bool goodISHS =
           p0 > p1 &&     // p0 (pattern start) is a high before p1 (left shoulder trough)
           p0 > p2 &&     // p0 is above p2 (left neckline peak)
           p1 > p3 &&     // p1 (left shoulder) is higher than p3 (head trough)
           p5 > p3 &&     // p5 (right shoulder) is higher than p3 (head trough)
           p1 < neckline_at_p1 && // Left shoulder must be below the neckline
           p5 < neckline_at_p5 && // Right shoulder must be below the neckline
           p0 > neckline_at_p0 && // Pattern start (p0) must be above the neckline
           p5 > p1;       // Right shoulder must be higher than the left shoulder

    if (goodSHS) {
        isSHS = true;           // Mark pattern type as SHS
        return true;            // Valid SHS found
    }
    if (goodISHS) {
        isSHS = false;          // Mark pattern type as iSHS
        return true;            // Valid iSHS found
    }
    return false;               // No pattern found matching criteria
}

// ---------------------------------------------------------------------------------
// incrementalOnePass_test:
// Main exported function for one-pass detection of SHS/iSHS patterns.
// It scans the time series once, updating a fixed-size zigzag buffer and
// tracking active pattern candidates for breakout.
// ---------------------------------------------------------------------------------
// [[Rcpp::export]]
Rcpp::List incrementalOnePass_test(const Rcpp::List& dataList) { // Changed List to Rcpp::List
    // Unpack inputs from R's list
    // PIPData is assumed to be 0-based and in creation order (unsorted)
    // from findPIPSelective (e.g., c(1, 4857, 60, ...))
    Rcpp::IntegerVector PIPData = dataList["PIPData"]; // Changed IntegerVector to Rcpp::IntegerVector

    Rcpp::List ts               = dataList["TSData"]; // Changed List to Rcpp::List
    Rcpp::NumericVector date    = ts["DATE"];   // Original time series dates // Changed NumericVector to Rcpp::NumericVector
    Rcpp::NumericVector price   = ts["PRICE"];  // Original time series prices // Changed NumericVector to Rcpp::NumericVector

    int M = PIPData.size();               // Number of PIPs generated
    int N = price.size();                 // Length of original time series

    // A pattern requires at least 6 distinct pivots.
    if (M < 6) {
        return Rcpp::DataFrame::create(); // Return an empty DataFrame if not enough PIPs
    }

    // 1. Build chronological PIPs and reverse lookup for creation level
    // pipSorted: Contains 0-based PIP indices, sorted by their chronological time.
    std::vector<int> pipSorted = Rcpp::as<std::vector<int>>(PIPData);
    std::sort(pipSorted.begin(), pipSorted.end());

    // creationLevel: Maps each original series index to its 1-based PIP creation level.
    // -1 for non-pivot points.
    std::vector<int> creationLevel(N, -1);
    for (int lvl = 0; lvl < M; ++lvl) {
        int idx0 = PIPData[lvl]; // Pivot position (0-based) in original series
        if (idx0 >= 0 && idx0 < N) {
            creationLevel[idx0] = lvl + 1; // Store 1-based creation level
        }
    }

    // Pointers for efficient direct access to date and price data
    const double *datePtr  = &date[0];
    const double *pricePtr = &price[0];

    // 2. Zigzag buffer initialization
    // zzArr: Stores the 0-based indices of the last 6 "trend-flipping" pivots.
    std::deque<int> zzArr;
    
    // Populate with the first two PIPs (which are always the start and end of the series)
    // These are from PIPData in creation order, not necessarily chronological.
    // Need to ensure the first two *chronological* PIPs are used to establish initial trend.
    // Use pipSorted[0] and pipSorted[1] for the initial two points in the zigzag.
    if (pipSorted.size() >= 2) {
        zzArr.push_back(pipSorted[0]);
        zzArr.push_back(pipSorted[1]);
    } else {
        // This case should be handled by M < 6 check, but defensive programming
        return Rcpp::DataFrame::create();
    }

    // Determine initial trend direction from the first two chronological PIPs
    // Trend: +1 for uptrend, -1 for downtrend
    int current_trend = (pricePtr[zzArr[1]] > pricePtr[zzArr[0]]) ? 1 : -1;

    // Pointers to track position in pipSorted for pivot arrival detection
    size_t pipSortedPtr = 2; // Start from the 3rd PIP in chronological order

    // Zigzag metrics for pattern metadata
    int risingTops_count = 0, fallingTops_count = 0;
    int risingLows_count = 0, fallingLows_count = 0;

    // Initialize lastTop and lastLow based on the first two pivots to begin tracking
    double lastTop_price = (pricePtr[zzArr[1]] > pricePtr[zzArr[0]]) ? pricePtr[zzArr[1]] : pricePtr[zzArr[0]];
    double lastLow_price = (pricePtr[zzArr[1]] < pricePtr[zzArr[0]]) ? pricePtr[zzArr[1]] : pricePtr[zzArr[0]];


    // 3. Container for active pattern candidates
    std::vector<PatternMeta> active_patterns;
    // Heuristic reserve for performance, avoiding frequent reallocations
    active_patterns.reserve(M / 4);

    // 4. Prepare output containers (vectors for each column)
    // Reserve based on heuristic to limit reallocations
    std::vector<std::string> out_name;    out_name.reserve(M / 4);
    std::vector<char> out_valid_char;     out_valid_char.reserve(M / 4); // Use char for internal bool storage
    std::vector<int> out_pre;             out_pre.reserve(M / 4);
    std::vector<int> out_orig;            out_orig.reserve(M / 4);
    std::vector<int> out_break;           out_break.reserve(M / 4);
    std::vector<int> out_lvl;             out_lvl.reserve(M / 4);
    std::vector<int> out_rt;              out_rt.reserve(M / 4);
    std::vector<int> out_rl;              out_rl.reserve(M / 4);
    std::vector<int> out_ft;              out_ft.reserve(M / 4);
    std::vector<int> out_fl;              out_fl.reserve(M / 4);

    // ---------------------------------------------------------------------------------
    // Main Pass: Iterate through each point 'j' in the original time series (0 to N-1)
    // ---------------------------------------------------------------------------------
    for (int j = 0; j < N; ++j) {
        double current_price = pricePtr[j];

        // A) Pivot Event Handling: Check if the current index 'j' is the next chronological PIP
        if (pipSortedPtr < pipSorted.size() && j == pipSorted[pipSortedPtr]) {
            int current_pivot_idx = j;
            double current_pivot_price = current_price;

            // Determine if the new pivot causes a trend flip in the zigzag
            // A flip occurs if the price moves against the established trend from the last zigzag point
            bool flip_detected = false;
            if (zzArr.size() >= 2) { // Ensure there are at least two pivots to define a trend
                double last_zz_price = pricePtr[zzArr.back()];
                if (current_trend == 1 && current_pivot_price < last_zz_price) { // Uptrend, but price fell
                    flip_detected = true;
                } else if (current_trend == -1 && current_pivot_price > last_zz_price) { // Downtrend, but price rose
                    flip_detected = true;
                }
            } else if (zzArr.size() < 2) { // Special case for initial pivots where trend is not yet defined
                // This branch should ideally not be hit if initial zzArr setup is correct.
                // For safety, consider any new pivot a potential start/extension.
                // For a robust start, we already added 2 pivots, so this part should be mostly irrelevant.
            }
            

            if (flip_detected) {
                // Update zigzag metrics (rising/falling tops/lows)
                if (current_trend == 1) { // Was uptrend, now reversed to downtrend: previous point was a top
                    if (pricePtr[zzArr.back()] > lastTop_price) {
                        risingTops_count++;
                        fallingTops_count = 0;
                    } else {
                        fallingTops_count++;
                        risingTops_count = 0;
                    }
                    lastTop_price = pricePtr[zzArr.back()]; // Update last recorded top

                    // New pivot is a new trough (start of new downtrend segment)
                    if (current_pivot_price < lastLow_price) { // Lower low
                        fallingLows_count++;
                        risingLows_count = 0;
                    } else { // Higher low
                        risingLows_count++;
                        fallingLows_count = 0;
                    }
                    lastLow_price = current_pivot_price; // Update last recorded low

                } else { // Was downtrend, now reversed to uptrend: previous point was a trough
                    if (pricePtr[zzArr.back()] < lastLow_price) {
                        fallingLows_count++;
                        risingLows_count = 0;
                    } else {
                        risingLows_count++;
                        fallingLows_count = 0;
                    }
                    lastLow_price = pricePtr[zzArr.back()]; // Update last recorded low

                    // New pivot is a new peak (start of new uptrend segment)
                    if (current_pivot_price > lastTop_price) { // Higher high
                        risingTops_count++;
                        fallingTops_count = 0;
                    } else { // Lower high
                        fallingTops_count++;
                        risingTops_count = 0;
                    }
                    lastTop_price = current_pivot_price; // Update last recorded top
                }

                // Push new pivot into buffer, pop oldest if size exceeds 6
                zzArr.push_back(current_pivot_idx);
                if (zzArr.size() > 6) {
                    zzArr.pop_front();
                }

                // Flip trend direction
                current_trend = -current_trend;

            } else { // No trend flip: current pivot extends the last segment or overwrites the last pivot
                // If the new pivot is 'better' (e.g., higher high in uptrend, lower low in downtrend), overwrite last.
                // This keeps the "extremes" in the buffer.
                if (zzArr.size() > 0) { // Ensure there's a last pivot to overwrite
                    if ((current_trend == 1 && current_pivot_price > pricePtr[zzArr.back()]) || // Higher high
                        (current_trend == -1 && current_pivot_price < pricePtr[zzArr.back()])) { // Lower low
                        zzArr.back() = current_pivot_idx; // Overwrite last pivot with new, more extreme one
                    } else {
                        // If it's not a better extreme, it extends a flat segment or is an inside bar.
                        // For simplicity in a zigzag, we generally just update the last point if it's not a flip.
                        // Or, we can just append if it's truly new, but the spec suggests overwrite.
                        // The existing logic of just overwriting `zzArr[zzSize-1] = j` if no flip is generally used.
                        // With deque, it means overwriting `zzArr.back()`.
                        if (zzArr.size() < 6) { // If buffer not full, simply add it if it's an extension
                             zzArr.push_back(current_pivot_idx);
                        } else { // If buffer is full and no flip, overwrite the last one
                             zzArr.back() = current_pivot_idx;
                        }
                    }
                }
            }

            // If the zigzag buffer now contains 6 pivots, test for SHS/iSHS shape
            if (zzArr.size() == 6) {
                // Copy current 6 pivots to a temporary array for sorting by date
                std::vector<int> wvec(zzArr.begin(), zzArr.end());
                // Sort the 6 pivot indices chronologically (by their dates)
                std::sort(wvec.begin(), wvec.end(),
                          [&](int a, int b){ return datePtr[a] < datePtr[b]; });

                // Copy back to a C-style array for computeShapeAndNeckline_test
                int w_chrono[6];
                for (int k = 0; k < 6; ++k) w_chrono[k] = wvec[k];

                double sl, ic; bool isSH;
                // Run the shape check on the chronologically ordered 6 pivots
                if (computeShapeAndNeckline_test(w_chrono, datePtr, pricePtr, sl, ic, isSH)) {
                    // Pattern detected: Admit as a new candidate
                    PatternMeta pm;
                    pm.startIdx = w_chrono[0]; // 0-based index of p0
                    pm.endIdx = w_chrono[5];   // 0-based index of p5 (rightmost pivot)
                    pm.slope = sl;
                    pm.intercept = ic;
                    pm.isSHS = isSH;
                    // PIPlvl: 1-based creation level of the newest pivot (p5) in the pattern
                    pm.PIPlvl = creationLevel[w_chrono[5]];
                    pm.sawNeckline = false; // Not yet crossed
                    pm.risingTops = risingTops_count;
                    pm.risingLows = risingLows_count;
                    pm.fallingTops = fallingTops_count;
                    pm.fallingLows = fallingLows_count;

                    active_patterns.push_back(pm); // Add to active candidates

                    // Initialize its output entry and link it back via outIndex
                    out_name.push_back(pm.isSHS ? "SHS" : "iSHS");
                    out_valid_char.push_back(0); // Not yet validated (false)
                    out_pre.push_back(creationLevel[pm.startIdx]); // Creation level of p0
                    out_orig.push_back(pm.startIdx + 1); // 1-based index of p0
                    out_break.push_back(NA_INTEGER); // To be filled on breakout
                    out_lvl.push_back(pm.PIPlvl);
                    out_rt.push_back(pm.risingTops);
                    out_rl.push_back(pm.risingLows);
                    out_ft.push_back(pm.fallingTops);
                    out_fl.push_back(pm.fallingLows);

                    active_patterns.back().outIndex = out_name.size() - 1; // Link to its output row
                }
            }
            pipSortedPtr++; // Advance to the next chronological PIP
        } // End of Pivot Event handling

        // B) Process all active pattern candidates for invalidation or breakout
        // This loop uses a "write" pointer to efficiently filter out killed patterns in-place.
        int write_idx = 0; // Index for writing active patterns that remain
        for (size_t i = 0; i < active_patterns.size(); ++i) {
            PatternMeta &pm = active_patterns[i];
            bool kill_pattern = false; // Flag to determine if this pattern should be removed

            // Compute current neckline y-value at current time 'j'
            double neckline_val_at_j = pm.slope * datePtr[j] + pm.intercept;

            // --- Invalidation Check (only if neckline not yet seen) ---
            // If price breaks above/below the right shoulder *before* neckline crossing
            if (!pm.sawNeckline) {
                if ((pm.isSHS && current_price > pricePtr[pm.endIdx]) || // SHS: price goes above right shoulder
                    (!pm.isSHS && current_price < pricePtr[pm.endIdx])) { // iSHS: price goes below right shoulder
                    // Pattern invalidated before breakout
                    out_valid_char[pm.outIndex] = 0; // Explicitly set to FALSE
                    out_break[pm.outIndex] = NA_INTEGER; // No breakout
                    kill_pattern = true; // Mark for removal
                }
            }

            // --- Breakout Logic (only if pattern not already invalidated) ---
            if (!kill_pattern) {
                // 1. Mark 'sawNeckline' on the first neckline crossing
                if (!pm.sawNeckline) {
                    if ((pm.isSHS && current_price < neckline_val_at_j) || // SHS: price falls below neckline
                        (!pm.isSHS && current_price > neckline_val_at_j)) { // iSHS: price rises above neckline
                        pm.sawNeckline = true; // Neckline crossed for the first time
                    }
                } else { // Neckline has been seen (pm.sawNeckline is true)
                    // 2. Check for confirmed breakout: price is past neckline AND past shoulder
                    bool breakout_condition_met = false;
                    if (pm.isSHS) { // SHS (bearish): price is below neckline AND below right shoulder
                        if (current_price < neckline_val_at_j && current_price < pricePtr[pm.endIdx]) {
                            breakout_condition_met = true;
                        }
                    } else { // iSHS (bullish): price is above neckline AND above right shoulder
                        if (current_price > neckline_val_at_j && current_price > pricePtr[pm.endIdx]) {
                            breakout_condition_met = true;
                        }
                    }

                    if (breakout_condition_met) {
                        out_valid_char[pm.outIndex] = 1;       // Mark as valid (TRUE)
                        out_break[pm.outIndex] = j + 1;        // Record 1-based breakout index
                        kill_pattern = true;                   // Breakout confirmed, mark for removal
                    }
                }
            }

            // If the pattern is not killed, keep it in the active list
            if (!kill_pattern) {
                active_patterns[write_idx++] = pm;
            }
        }
        active_patterns.resize(write_idx); // Shrink the vector to remove killed patterns
    } // End of main time series loop

    // 5. Finalizing: Any remaining active patterns at the end of the series
    // have not had a valid breakout. Their 'out_valid_char' is already 0 (false).
    // No further processing is needed for them as they are already recorded in output.

    // 6. Convert internal char vector to R logical vector for output
    Rcpp::LogicalVector valid_output(out_valid_char.size()); // Changed LogicalVector to Rcpp::LogicalVector
    for (size_t i = 0; i < out_valid_char.size(); ++i) {
        valid_output[i] = (out_valid_char[i] == 1); // Convert char (0/1) to logical (FALSE/TRUE)
    }

    // 7. Return the final Rcpp::DataFrame
    return Rcpp::DataFrame::create(
        Rcpp::Named("patternInfo.PatternName")          = out_name,
        Rcpp::Named("patternInfo.validPattern")         = valid_output,
        Rcpp::Named("patternInfo.firstIndexinPrePro")   = out_pre,
        Rcpp::Named("patternInfo.firstIndexinOriginal") = out_orig,
        Rcpp::Named("patternInfo.breakoutIndexinOrig")  = out_break,
        Rcpp::Named("PIPlvl")                           = out_lvl,
        Rcpp::Named("patternInfo.risingTops")           = out_rt,
        Rcpp::Named("patternInfo.risingLows")           = out_rl,
        Rcpp::Named("patternInfo.fallingTops")          = out_ft,
        Rcpp::Named("patternInfo.fallingLows")          = out_fl
    );
}

