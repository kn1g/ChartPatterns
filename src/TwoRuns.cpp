#include <Rcpp.h>
using namespace Rcpp;

#include <vector>
#include <algorithm>
#include <string>

// Performance-critical compiler optimizations
#pragma GCC optimize("O3,unroll-loops,inline-functions")
#pragma GCC target("native")

// Performance macros
#define LIKELY(x)   __builtin_expect(!!(x), 1)
#define UNLIKELY(x) __builtin_expect(!!(x), 0)

//————————————————————————————————————————————————————————————————————
// A candidate 6-pivot pattern structure
// Stores information about a potential SHS or iSHS pattern found in the data
struct Candidate {
  int piv[6];           // 0-based indices into original time series (stored in temporal order)
                        // [pre-point, left_shoulder, left_trough, head, right_trough, right_shoulder]
  int discoveryLevel;   // How many PIPs were processed when this pattern was discovered (1-based)
                        // This tracks the "PIP level" - useful for comparing pattern significance
  int firstPipIndex;    // Index of first pivot in time-sorted activePIPs buffer (1-based for R compatibility)
  double slope, intercept;          // Neckline equation coefficients: price = slope * time + intercept
                        // Neckline connects the two troughs (left_trough and right_trough)
  bool inverse;         // Pattern type: false = SHS (bearish), true = iSHS (bullish)
};

// Active pattern structure for breakout detection sweep
// Keeps track of patterns that are "waiting" for breakout confirmation
struct Active { Candidate *c; };

//————————————————————————————————————————————————————————————————————
// Main algorithm: Efficient incremental pattern detection
// 
// CORE IDEA: Instead of re-scanning all data whenever PIPs change, we process
// PIPs incrementally in discovery order. For each newly added PIP, we only
// check windows that could contain new patterns involving that PIP.
//
// OPTIMIZATION: We use zigzag validation to skip unnecessary processing when
// a new PIP doesn't extend the zigzag pattern (which is required for SHS/iSHS).
//
// INPUT: dataList containing time series (DATE, PRICE) and PIPs in discovery order
// OUTPUT: List of detected patterns with validity and breakout information
// [[Rcpp::export]]
List twoRuns(const List& dataList, bool debug = false) {
  
  //——————————————————————————————————————————————————————————————————————————————
  // STEP 1: INPUT VALIDATION AND PREPARATION
  //——————————————————————————————————————————————————————————————————————————————
  
  // Unpack input data structures
  List ts            = dataList["TSData"];     // Time series data container
  NumericVector times = ts["DATE"];           // Timestamps (must be in chronological order)
  NumericVector prices= ts["PRICE"];          // Price values corresponding to timestamps
  IntegerVector rawPIPs = dataList["PIPData"]; // PIPs in discovery order (1-based R indices)
  
  int M = rawPIPs.size(), N = times.size();   // M = number of PIPs, N = total data points
  
  // Convert PIP indices from R's 1-based to C++'s 0-based indexing
  // This is crucial because R arrays start at 1, C++ arrays start at 0
  std::vector<int> rawP(M);
  for(int i=0; i<M; ++i) rawP[i] = rawPIPs[i] - 1;
  
  // Performance optimization: cache frequently accessed pointers
  const double* __restrict timesPtr = &times[0];
  const double* __restrict pricesPtr = &prices[0];
  
  // buffer of all pattern candidates
  std::vector<Candidate> buf;
  buf.reserve(M / 2); // Performance: estimate ~50% of PIPs will form patterns
  
  // Active PIP buffer - keeps PIPs sorted by time (value) at all times
  std::vector<int> activePIPs;
  activePIPs.reserve(M); // Performance: avoid reallocations
  
  // Safety check: need at least 6 PIPs for any pattern detection
  if (UNLIKELY(M < 6)) {
    if (debug) {
      Rcout << "\n=== STARTING twoRuns PATTERN DETECTION ===" << std::endl;
      Rcout << "Algorithm: Incremental pattern detection with efficient breakout sweep" << std::endl;
      Rcout << "Warning: Not enough PIPs for pattern detection (need at least 6, got " << M << ")" << std::endl;
      Rcout << "====================================================" << std::endl;
    }
    return List::create(
      _["patternInfo.PatternName"]          = std::vector<std::string>(),
      _["patternInfo.validPattern"]         = std::vector<bool>(),
      _["patternInfo.firstIndexinPrePro"]   = std::vector<int>(),
      _["patternInfo.firstIndexinOriginal"] = std::vector<int>(),
      _["patternInfo.breakoutIndexinOrig"]  = std::vector<int>(),
      _["PIPlvl"]                           = std::vector<int>()
    );
  }
  
  if (debug) {
    Rcout << "\n=== STARTING twoRuns PATTERN DETECTION ===" << std::endl;
    Rcout << "Algorithm: Incremental pattern detection with efficient breakout sweep" << std::endl;
    Rcout << "Total PIPs available (M): " << M << std::endl;
    Rcout << "Original series length (N): " << N << std::endl;
    Rcout << "Processing range: z = 2 to " << (M-1) << " (incremental)" << std::endl;
    
    Rcout << "\nPIP Management Strategy:" << std::endl;
    Rcout << "  1. PIPs provided in discovery order (1-based R indices)" << std::endl;
    Rcout << "  2. Convert to 0-based for C++ processing" << std::endl;
    Rcout << "  3. Maintain activePIPs buffer sorted by time" << std::endl;
    Rcout << "  4. Incremental insertion with zigzag validation" << std::endl;
    Rcout << "  5. Pattern detection in sliding windows within activePIPs" << std::endl;
    
    Rcout << "\nPIP discovery order (0-based, first 10): ";
    for (int k = 0; k < std::min(10, M); k++) {
      Rcout << "[" << rawP[k] << "," << timesPtr[rawP[k]] << "," << pricesPtr[rawP[k]] << "] ";
    }
    Rcout << std::endl;
    
    Rcout << "\nInitial activePIPs buffer: [" << rawP[0] << ", " << rawP[1] << "]" << std::endl;
    Rcout << "Initial activePIPs times: [" << timesPtr[rawP[0]] << ", " << timesPtr[rawP[1]] << "]" << std::endl;
    Rcout << "Initial activePIPs prices: [" << pricesPtr[rawP[0]] << ", " << pricesPtr[rawP[1]] << "]" << std::endl;
    Rcout << "====================================================" << std::endl;
  }
  
  // We know and MUST start with the two first PIP already in the active buffer
  activePIPs.push_back(rawP[0]);
  activePIPs.push_back(rawP[1]);
  
  //——————————————————————————————————————————————————————————————————————————————
  // STEP 2: INCREMENTAL PATTERN DETECTION
  //——————————————————————————————————————————————————————————————————————————————
  
  // Process PIPs in discovery order (the order they were identified by the PIP algorithm)
  // WHY DISCOVERY ORDER: This allows us to incrementally build patterns as more
  // significant points are discovered, rather than re-scanning everything
  for(int z = 2; z < M; ++z) { // Process all PIPs starting from third
    
    // Add the next PIP from discovery order to our active buffer (maintaining sorted order)
    int newPipIndex = rawP[z];
    
    // Find insertion position using binary search to maintain sorted order
    auto insertPos = std::lower_bound(activePIPs.begin(), activePIPs.end(), newPipIndex);
    int newPipPosition = insertPos - activePIPs.begin();
    
    // Insert the new PIP at the correct position to maintain sorted order
    activePIPs.insert(insertPos, newPipIndex);

    // PERFORMANCE-CRITICAL VERSION:
    int activeSize = activePIPs.size();
    
    //————————————————————————————————————————————————————————————————————————————
    // STEP 2A: ZIGZAG VALIDATION (PERFORMANCE OPTIMIZATION)
    //————————————————————————————————————————————————————————————————————————————
    // Check if newly added PIP creates a valid zigzag extension within the active buffer
    // RATIONALE: SHS/iSHS patterns are based on zigzag structures. If a new PIP
    // doesn't extend the zigzag, it cannot create new meaningful patterns.
    // READABLE VERSION (commented out for reference):
    // if (newPipPosition == 0) {
    //     isValidZigzag = (newPrice != prices[activePIPs[1]]);
    // } else if (newPipPosition == activeSize - 1) {
    //     isValidZigzag = (newPrice != prices[activePIPs[activeSize - 2]]);
    // } else {
    //     double prevPrice = prices[activePIPs[newPipPosition - 1]];
    //     double nextPrice = prices[activePIPs[newPipPosition + 1]];
    //     isValidZigzag = (newPrice > prevPrice && newPrice > nextPrice) ||
    //                     (newPrice < prevPrice && newPrice < nextPrice);
    // }
    

    // Need at least 6 PIPs in active buffer for any pattern detection
    if (UNLIKELY(activeSize < 6)) continue;  // Combined both checks for efficiency
    
    // Cache frequently accessed values
    const int* __restrict activePipPtr = &activePIPs[0];  // Direct array access
    int newIdx = activePipPtr[newPipPosition];
    double newPrice = pricesPtr[newIdx];
    
    // Branchless zigzag validation using bit manipulation tricks
    bool isValidZigzag;
    if (UNLIKELY(newPipPosition == 0)) {  // Branch prediction hint: edge cases are rare
        // First position: valid if different from next
        isValidZigzag = (newPrice != pricesPtr[activePipPtr[1]]);
    } else if (UNLIKELY(newPipPosition == activeSize - 1)) {  // Edge case hint
        // Last position: valid if different from previous  
        isValidZigzag = (newPrice != pricesPtr[activePipPtr[newPipPosition - 1]]);
    } else {
        // Middle position: local extremum check (most common case)
        double prevPrice = pricesPtr[activePipPtr[newPipPosition - 1]];
        double nextPrice = pricesPtr[activePipPtr[newPipPosition + 1]];
        
        // Branchless local extremum check
        // True if: (newPrice > both prev and next) OR (newPrice < both prev and next)
        bool greaterThanBoth = (newPrice > prevPrice) & (newPrice > nextPrice);
        bool lessThanBoth = (newPrice < prevPrice) & (newPrice < nextPrice);
        isValidZigzag = greaterThanBoth | lessThanBoth;
    }
    
    if (UNLIKELY(!isValidZigzag)) {
      if (debug) {
        Rcout << "ZIGZAG VALIDATION FAILED at z=" << z << " (PIP index " << newPipIndex << ")" << std::endl;
        Rcout << "  Position in active buffer: " << newPipPosition << "/" << activeSize << std::endl;
        Rcout << "  New PIP price: " << newPrice << std::endl;
        if (newPipPosition > 0 && newPipPosition < activeSize - 1) {
          double prevPrice = pricesPtr[activePipPtr[newPipPosition - 1]];
          double nextPrice = pricesPtr[activePipPtr[newPipPosition + 1]];
          Rcout << "  Previous price: " << prevPrice << ", Next price: " << nextPrice << std::endl;
          Rcout << "  Validation check: (" << newPrice << " > " << prevPrice << " && " << newPrice << " > " << nextPrice << ") = " 
                << (newPrice > prevPrice && newPrice > nextPrice) << std::endl;
          Rcout << "  Validation check: (" << newPrice << " < " << prevPrice << " && " << newPrice << " < " << nextPrice << ") = " 
                << (newPrice < prevPrice && newPrice < nextPrice) << std::endl;
          
          // NEW: Detailed equal value analysis
          if (newPrice == prevPrice || newPrice == nextPrice) {
            Rcout << "  *** EQUAL VALUE DETECTED ***" << std::endl;
            Rcout << "  newPrice == prevPrice: " << (newPrice == prevPrice) << std::endl;
            Rcout << "  newPrice == nextPrice: " << (newPrice == nextPrice) << std::endl;
            Rcout << "  This is why zigzag validation failed!" << std::endl;
          }
        } else if (newPipPosition == 0) {
          double nextPrice = pricesPtr[activePipPtr[1]];
          Rcout << "  At start position, next price: " << nextPrice << std::endl;
          Rcout << "  Validation check: " << newPrice << " != " << nextPrice << " = " << (newPrice != nextPrice) << std::endl;
          if (newPrice == nextPrice) {
            Rcout << "  *** EQUAL VALUE AT START POSITION ***" << std::endl;
          }
        } else {
          double prevPrice = pricesPtr[activePipPtr[newPipPosition - 1]];
          Rcout << "  At end position, previous price: " << prevPrice << std::endl;
          Rcout << "  Validation check: " << newPrice << " != " << prevPrice << " = " << (newPrice != prevPrice) << std::endl;
          if (newPrice == prevPrice) {
            Rcout << "  *** EQUAL VALUE AT END POSITION ***" << std::endl;
          }
        }
        Rcout << "  Active PIPs: ";
        for (int k = 0; k < activeSize; k++) {
          Rcout << activePipPtr[k] << " ";
        }
        Rcout << std::endl;
        Rcout << "  Active PIP prices: ";
        for (int k = 0; k < activeSize; k++) {
          Rcout << pricesPtr[activePipPtr[k]] << " ";
        }
        Rcout << std::endl;
      }
      continue;  // Hint: most PIPs pass validation
    }
    
    if (debug) {
      Rcout << "*** ZIGZAG VALIDATION PASSED at z=" << z << " ***" << std::endl;
      Rcout << "  New PIP index: " << newPipIndex << " (position " << newPipPosition << "/" << activeSize << ")" << std::endl;
      Rcout << "  Discovery order: PIP #" << (z+1) << " of " << M << std::endl;
      Rcout << "  New PIP time: " << timesPtr[newPipIndex] << ", price: " << pricesPtr[newPipIndex] << std::endl;
      
      // NEW: Show detailed validation success
      if (newPipPosition > 0 && newPipPosition < activeSize - 1) {
        double prevPrice = pricesPtr[activePipPtr[newPipPosition - 1]];
        double nextPrice = pricesPtr[activePipPtr[newPipPosition + 1]];
        Rcout << "  Validation success: Price " << newPrice << " vs neighbors [" << prevPrice << ", " << nextPrice << "]" << std::endl;
        if (newPrice > prevPrice && newPrice > nextPrice) {
          Rcout << "  Local maximum: " << newPrice << " > both neighbors" << std::endl;
        } else if (newPrice < prevPrice && newPrice < nextPrice) {
          Rcout << "  Local minimum: " << newPrice << " < both neighbors" << std::endl;
        }
      } else if (newPipPosition == 0) {
        double nextPrice = pricesPtr[activePipPtr[1]];
        Rcout << "  Edge validation: " << newPrice << " != " << nextPrice << " (different from next)" << std::endl;
      } else {
        double prevPrice = pricesPtr[activePipPtr[newPipPosition - 1]];
        Rcout << "  Edge validation: " << newPrice << " != " << prevPrice << " (different from previous)" << std::endl;
      }
      
      Rcout << "  Active PIPs now (" << activeSize << " total): ";
      for (int k = 0; k < activeSize; k++) {
        Rcout << activePipPtr[k] << " ";
      }
      Rcout << std::endl;
      Rcout << "  Active PIPs times: ";
      for (int k = 0; k < activeSize; k++) {
        Rcout << timesPtr[activePipPtr[k]] << " ";
      }
      Rcout << std::endl;
      Rcout << "  Active PIPs prices: ";
      for (int k = 0; k < activeSize; k++) {
        Rcout << pricesPtr[activePipPtr[k]] << " ";
      }
      Rcout << std::endl;
    }
    
    //————————————————————————————————————————————————————————————————————————————
    // STEP 2B: WINDOW CONSTRUCTION WITHIN ACTIVE BUFFER
    //————————————————————————————————————————————————————————————————————————————
    
    // Create a window of up to 5 PIPs before and 5 PIPs after the newly added PIP
    // Since activePIPs is already sorted, we can directly extract the window
    int windowStart = std::max(0, newPipPosition - 5);           // At most 5 PIPs before
    int windowEnd = std::min(newPipPosition + 5, activeSize - 1); // At most 5 PIPs after
    int windowSize = windowEnd - windowStart + 1;
    
    // Skip if window is too small to contain a 6-point pattern
    if (UNLIKELY(windowSize < 6)) continue;
    
    // Position of newly added PIP in this window
    int windowNewPipPosition = newPipPosition - windowStart;
    
    //————————————————————————————————————————————————————————————————————————————
    // STEP 2C: PATTERN SEARCH OPTIMIZATION
    //————————————————————————————————————————————————————————————————————————————
    
    // Determine which 6-consecutive-PIP windows to check
    // We only check windows that INCLUDE the newly added PIP (otherwise we'd
    // re-detect patterns we already found in previous iterations)
    int maxStart = std::min(windowNewPipPosition, windowSize - 6);
    int minStart = std::max(0, windowNewPipPosition - 5);
    
    // Early exit if no valid windows exist
    if (UNLIKELY(maxStart < minStart)) continue;
    
    //————————————————————————————————————————————————————————————————————————————
    // STEP 2D: PATTERN DETECTION LOOP
    //————————————————————————————————————————————————————————————————————————————
    
    // Performance optimization: enter critical section
    #pragma GCC push_options
    #pragma GCC optimize("O3,fast-math,unroll-loops")
    
    // Check each possible 6-consecutive-PIP window for valid SHS/iSHS patterns
    for(int start = minStart; start <= maxStart; ++start) {
      
      // Calculate actual indices in activePIPs array (avoid window vector allocation)
      int actualStart = windowStart + start;
      
      // Extract the 6 consecutive PIPs directly from activePIPs (these are now in TIME order)
      int w0 = activePipPtr[actualStart];     // pre-point (earliest time)
      int w1 = activePipPtr[actualStart + 1]; // left shoulder  
      int w2 = activePipPtr[actualStart + 2]; // left trough
      int w3 = activePipPtr[actualStart + 3]; // head (peak or valley)
      int w4 = activePipPtr[actualStart + 4]; // right trough
      int w5 = activePipPtr[actualStart + 5]; // right shoulder (latest time)
      
      //——————————————————————————————————————————————————————————————————————————
      // STEP 2E1: NECKLINE CALCULATION
      //——————————————————————————————————————————————————————————————————————————
      
      // Cache coordinates for neckline calculation (points 2 and 4)
      double t2 = timesPtr[w2], p2 = pricesPtr[w2];  // left trough coordinates
      double t4 = timesPtr[w4], p4 = pricesPtr[w4];  // right trough coordinates
      
      // Optimized neckline calculation
      double dt = t4 - t2;                     // time difference
      double priceDiff = p4 - p2;              // price difference
      
      double slope, yIntercept;
      if (UNLIKELY(priceDiff == 0.0)) {        // Horizontal neckline (rare case)
        slope = 0.0;
        yIntercept = p2;
      } else if (UNLIKELY(dt == 0.0)) {        // CRITICAL FIX: Prevent division by zero
        // Same time points - this should not happen in valid data, skip pattern
        if (debug) {
          Rcout << "Warning: Invalid pattern - same time points for neckline calculation" << std::endl;
        }
        continue;
      } else {
        // Calculate linear neckline: price = slope * time + intercept
        slope = priceDiff / dt;               // slope
        yIntercept = p2 - slope * t2;         // y-intercept
      }
      
      //——————————————————————————————————————————————————————————————————————————
      // STEP 2E2: EXTRACT PRICE VALUES (CACHED)
      //——————————————————————————————————————————————————————————————————————————
      
      // Cache all price values for efficiency
      double y0 = pricesPtr[w0], y1 = pricesPtr[w1], y2 = p2,  // p2 already cached
             y3 = pricesPtr[w3], y4 = p4, y5 = pricesPtr[w5];  // p4 already cached
      
      // Cache time values for neckline calculations
      double t0 = timesPtr[w0], t1 = timesPtr[w1], t5 = timesPtr[w5];
      
      // Calculate neckline values at key points for pattern validation
      double neck0 = slope * t0 + yIntercept;  // neckline at pre-point
      double neck1 = slope * t1 + yIntercept;  // neckline at left shoulder
      double neck5 = slope * t5 + yIntercept;  // neckline at right shoulder
      
      //——————————————————————————————————————————————————————————————————————————
      // STEP 2E3: PATTERN RECOGNITION (OPTIMIZED)
      //——————————————————————————————————————————————————————————————————————————
      
      // Pre-compute common comparisons for both patterns
      bool y0_lt_y1 = (y0 < y1), y0_lt_y2 = (y0 < y2), y0_gt_y1 = (y0 > y1), y0_gt_y2 = (y0 > y2);
      bool y1_lt_y3 = (y1 < y3), y5_lt_y3 = (y5 < y3), y1_gt_y3 = (y1 > y3), y5_gt_y3 = (y5 > y3);
      bool y5_gt_neck5 = (y5 > neck5), y1_gt_neck1 = (y1 > neck1), y0_lt_neck0 = (y0 < neck0);
      bool y5_lt_neck5 = (y5 < neck5), y1_lt_neck1 = (y1 < neck1), y0_gt_neck0 = (y0 > neck0);
      
      // Test for SHS (Head and Shoulders) pattern - BEARISH REVERSAL
      // PATTERN STRUCTURE: Rising to peak (head) then falling
      // REQUIREMENTS:
      // 1. Pre-point below both left shoulder and left trough
      // 2. Both shoulders below the head (peak)
      // 3. Shoulders above neckline (support level)
      // 4. Pre-point below neckline
      // Use bit operations for boolean logic (performance optimization)
      bool shs = y0_lt_y1 & y0_lt_y2 &     // pre-point below left shoulder and trough
                 y1_lt_y3 & y5_lt_y3 &     // both shoulders below head (head is highest)
                 y5_gt_neck5 &             // right shoulder above neckline
                 y1_gt_neck1 &             // left shoulder above neckline  
                 y0_lt_neck0;              // pre-point below neckline
      
      // Test for iSHS (inverse Head and Shoulders) pattern - BULLISH REVERSAL
      // PATTERN STRUCTURE: Falling to trough (head) then rising
      // REQUIREMENTS:
      // 1. Pre-point above both left shoulder and left peak
      // 2. Both shoulders above the head (trough) 
      // 3. Shoulders below neckline (resistance level)
      // 4. Pre-point above neckline
      // Use bit operations for boolean logic (performance optimization)
      bool ish = y0_gt_y1 & y0_gt_y2 &     // pre-point above left shoulder and peak
                 y1_gt_y3 & y5_gt_y3 &     // both shoulders above head (head is lowest)
                 y5_lt_neck5 &             // right shoulder below neckline
                 y1_lt_neck1 &             // left shoulder below neckline
                 y0_gt_neck0;              // pre-point above neckline
      
      // Skip if neither pattern is detected
      if (LIKELY(!(shs | ish))) continue;
      
      //——————————————————————————————————————————————————————————————————————————
      // STEP 2E5: CANDIDATE CREATION (PERFORMANCE OPTIMIZED)
      //——————————————————————————————————————————————————————————————————————————
      
      // Create and store pattern candidate for later breakout detection
      Candidate C;
      C.piv[0] = w0; C.piv[1] = w1; C.piv[2] = w2;   // Store all 6 pivot indices
      C.piv[3] = w3; C.piv[4] = w4; C.piv[5] = w5;   // (in temporal order)
      C.discoveryLevel = activeSize;                 // Number of PIPs in active buffer
      
      // Calculate firstIndexinPrePro: position of pattern start in time-sorted activePIPs buffer
      // This is correct for the two-step reconstruction strategy:
      // 1. PIPlvl recreates the exact subset used during detection
      // 2. firstIndexinPrePro indexes into that chronologically sorted subset
      C.firstPipIndex = actualStart + 1;  // Convert to 1-based index
      
      C.slope = slope; C.intercept = yIntercept;     // Store neckline equation
      C.inverse = ish;                               // Store pattern type
      
      // DEBUG OUTPUT: Pattern Detection Details
      if (debug) {
        Rcout << "\n=== PATTERN DETECTED ===" << std::endl;
        Rcout << "Pattern Type: " << (ish ? "iSHS" : "SHS") << std::endl;
        Rcout << "Discovery Level: " << C.discoveryLevel << " (activePIPs size when detected)" << std::endl;
        Rcout << "Discovery Context: Triggered by PIP #" << (z+1) << " (index " << newPipIndex << ")" << std::endl;
        Rcout << "First PIP Index in time-sorted activePIPs buffer: " << C.firstPipIndex << std::endl;
        
        Rcout << "\nActivePIPs buffer state at detection:" << std::endl;
        Rcout << "  Size: " << activeSize << std::endl;
        Rcout << "  Indices: ";
        for (int k = 0; k < activeSize; k++) {
          Rcout << activePIPs[k] << " ";
        }
        Rcout << std::endl;
        Rcout << "  Times: ";
        for (int k = 0; k < activeSize; k++) {
          Rcout << timesPtr[activePIPs[k]] << " ";
        }
        Rcout << std::endl;
        
        // Verify pattern reconstruction for debugging
        Rcout << "\nPattern reconstruction check:" << std::endl;
        for (int k = 0; k < 6; k++) {
          int expected_pip_index = C.firstPipIndex - 1 + k; // Convert to 0-based and add offset
          if (expected_pip_index < activeSize) {
            int expected_original_index = activePIPs[expected_pip_index];
            int actual_original_index = C.piv[k];
            Rcout << "  Point " << (k+1) << ": Expected activePIPs[" << expected_pip_index << "]=" << expected_original_index << ", Actual=" << actual_original_index;
            if (expected_original_index == actual_original_index) {
              Rcout << " ✓" << std::endl;
            } else {
              Rcout << " ✗" << std::endl;
            }
          }
        }
        
        Rcout << "\nPattern Points (Index, Time, Price):" << std::endl;
        Rcout << "  1. Pre-point:    [" << w0 << ", " << t0 << ", " << y0 << "]" << std::endl;
        Rcout << "  2. L.Shoulder:   [" << w1 << ", " << t1 << ", " << y1 << "]" << std::endl;
        Rcout << "  3. L.Trough:     [" << w2 << ", " << t2 << ", " << y2 << "]" << std::endl;
        Rcout << "  4. Head:         [" << w3 << ", " << timesPtr[w3] << ", " << y3 << "]" << std::endl;
        Rcout << "  5. R.Trough:     [" << w4 << ", " << t4 << ", " << y4 << "]" << std::endl;
        Rcout << "  6. R.Shoulder:   [" << w5 << ", " << t5 << ", " << y5 << "]" << std::endl;
        
        Rcout << "\nNeckline Details:" << std::endl;
        Rcout << "  Connects points 3 and 5 (troughs)" << std::endl;
        Rcout << "  Point 3: [" << t2 << ", " << y2 << "]" << std::endl;
        Rcout << "  Point 5: [" << t4 << ", " << y4 << "]" << std::endl;
        Rcout << "  Slope: " << slope << std::endl;
        Rcout << "  Y-Intercept: " << yIntercept << std::endl;
        Rcout << "  Equation: Price = " << slope << " * Time + " << yIntercept << std::endl;
        
        Rcout << "\nNeckline Values at Pattern Points:" << std::endl;
        Rcout << "  At Pre-point (t=" << t0 << "): " << neck0 << std::endl;
        Rcout << "  At L.Shoulder (t=" << t1 << "): " << neck1 << std::endl;
        Rcout << "  At R.Shoulder (t=" << t5 << "): " << neck5 << std::endl;
        
        if (!ish) {
          Rcout << "\nSHS Pattern Validation:" << std::endl;
          Rcout << "  Pre-point < L.Shoulder: " << y0 << " < " << y1 << " = " << (y0_lt_y1 ? "TRUE" : "FALSE") << std::endl;
          Rcout << "  Pre-point < L.Trough: " << y0 << " < " << y2 << " = " << (y0_lt_y2 ? "TRUE" : "FALSE") << std::endl;
          Rcout << "  L.Shoulder < Head: " << y1 << " < " << y3 << " = " << (y1_lt_y3 ? "TRUE" : "FALSE") << std::endl;
          Rcout << "  R.Shoulder < Head: " << y5 << " < " << y3 << " = " << (y5_lt_y3 ? "TRUE" : "FALSE") << std::endl;
          Rcout << "  R.Shoulder > Neckline: " << y5 << " > " << neck5 << " = " << (y5_gt_neck5 ? "TRUE" : "FALSE") << std::endl;
          Rcout << "  L.Shoulder > Neckline: " << y1 << " > " << neck1 << " = " << (y1_gt_neck1 ? "TRUE" : "FALSE") << std::endl;
          Rcout << "  Pre-point < Neckline: " << y0 << " < " << neck0 << " = " << (y0_lt_neck0 ? "TRUE" : "FALSE") << std::endl;
        } else {
          Rcout << "\niSHS Pattern Validation:" << std::endl;
          Rcout << "  Pre-point > L.Shoulder: " << y0 << " > " << y1 << " = " << (y0_gt_y1 ? "TRUE" : "FALSE") << std::endl;
          Rcout << "  Pre-point > L.Peak: " << y0 << " > " << y2 << " = " << (y0_gt_y2 ? "TRUE" : "FALSE") << std::endl;
          Rcout << "  L.Shoulder > Head: " << y1 << " > " << y3 << " = " << (y1_gt_y3 ? "TRUE" : "FALSE") << std::endl;
          Rcout << "  R.Shoulder > Head: " << y5 << " > " << y3 << " = " << (y5_gt_y3 ? "TRUE" : "FALSE") << std::endl;
          Rcout << "  R.Shoulder < Neckline: " << y5 << " < " << neck5 << " = " << (y5_lt_neck5 ? "TRUE" : "FALSE") << std::endl;
          Rcout << "  L.Shoulder < Neckline: " << y1 << " < " << neck1 << " = " << (y1_lt_neck1 ? "TRUE" : "FALSE") << std::endl;
          Rcout << "  Pre-point > Neckline: " << y0 << " > " << neck0 << " = " << (y0_gt_neck0 ? "TRUE" : "FALSE") << std::endl;
        }
      }
      
      buf.push_back(C);                              // Add to candidate buffer
    }
    
    #pragma GCC pop_options  // End critical section
  }

  // Output the number of patterns found for debugging
  if (debug) {
    Rcout << "Number of patterns found: " << buf.size() << std::endl;
  }
  
  //——————————————————————————————————————————————————————————————————————————————
  // STEP 3: BREAKOUT DETECTION PREPARATION
  //——————————————————————————————————————————————————————————————————————————————
  
  // Sort all pattern candidates by their rightmost (latest) pivot point
  // WHY: We want to activate patterns for breakout detection when we reach
  // their completion point (the rightmost pivot) in the time series
  std::sort(buf.begin(), buf.end(),
    [&](const Candidate &A, const Candidate &B) {
      return A.piv[5] < B.piv[5];  // Sort by rightmost pivot index
    });
  
  // Prepare data structures for the activation sweep
  std::vector<Active> active;           // Currently active patterns awaiting breakout
  active.reserve(buf.size());
  size_t nextAct = 0;                   // Index of next pattern to activate
  
  // Output vectors to store results
  std::vector<std::string> out_name;    // Pattern names ("SHS" or "iSHS")
  std::vector<bool>        out_valid;   // Whether pattern had valid breakout
  std::vector<int>         out_firstPrePro; // First pivot index in PIP array (1-based)
  std::vector<int>         out_firstOrig; // First pivot index in original time series (1-based)
  std::vector<int>         out_break;   // Breakout index (1-based, or NA)
  std::vector<int>         out_lvl;     // PIP discovery level
  
  //——————————————————————————————————————————————————————————————————————————————
  // STEP 4: BREAKOUT DETECTION SWEEP
  //——————————————————————————————————————————————————————————————————————————————
  
  // Sweep through the entire time series to detect pattern breakouts
  // WHY FULL SWEEP: Breakouts can occur anywhere after pattern completion,
  // so we need to check every subsequent data point
  if (debug) {
    Rcout << "\n=== STARTING BREAKOUT DETECTION SWEEP ===" << std::endl;
    Rcout << "Time series length (N): " << N << std::endl;
    Rcout << "Sweep range: j = 0 to " << (N-1) << std::endl;
    Rcout << "Patterns to activate: " << buf.size() << std::endl;
    for (size_t i = 0; i < buf.size(); i++) {
      Rcout << "  Pattern " << (i+1) << ": Right shoulder at index " << buf[i].piv[5] << std::endl;
    }
  }
  
  for(int j = 0; j < N; ++j) {
    
    //————————————————————————————————————————————————————————————————————————————
    // STEP 4A: PATTERN ACTIVATION
    //————————————————————————————————————————————————————————————————————————————
    
    // Activate patterns whose rightmost pivot occurs at current position
    // Once a pattern is "complete" (all 6 pivots identified), we start monitoring for breakouts
    while(nextAct < buf.size() && buf[nextAct].piv[5] == j) {
      active.push_back({ &buf[nextAct++] });
      // DEBUG: Pattern activation
      if (debug) {
        Rcout << "\n--- PATTERN ACTIVATED at j=" << j << " ---" << std::endl;
        Rcout << "Pattern: " << (buf[nextAct-1].inverse ? "iSHS" : "SHS") << std::endl;
        Rcout << "Right shoulder at index " << buf[nextAct-1].piv[5] << " (time=" << timesPtr[buf[nextAct-1].piv[5]] << ", price=" << pricesPtr[buf[nextAct-1].piv[5]] << ")" << std::endl;
        Rcout << "Active patterns count: " << active.size() << std::endl;
      }
    }
    
    // DEBUG: Show progress occasionally
    if (debug && (j % 1000 == 0 || j == N-1)) {
      Rcout << "\nSweep progress: j=" << j << "/" << (N-1) << ", nextAct=" << nextAct << "/" << buf.size() << ", active=" << active.size() << std::endl;
    }
    
    // Get current price and time for breakout calculations
    double pj = pricesPtr[j];   // Current price
    double t = timesPtr[j];     // Current time
    
    //————————————————————————————————————————————————————————————————————————————
    // STEP 4B: BREAKOUT/INVALIDATION CHECK FOR EACH ACTIVE PATTERN
    //————————————————————————————————————————————————————————————————————————————
    
    // Check each currently active pattern for breakout or invalidation
    for(auto it = active.begin(); it != active.end(); ) {
      Candidate *C = it->c;
      
      // Calculate neckline value at current time
      double neckline = C->slope * t + C->intercept;
      
      // Get right shoulder price for invalidation checks
      double rightShoulder = pricesPtr[C->piv[5]]; 
      bool done = false;  // Flag to remove pattern from active list
      
      // DEBUG: Current state for each active pattern
      if (debug && active.size() > 0 && j % 10 == 0) { // Print every 10th step to avoid spam
        Rcout << "\n  Checking pattern at j=" << j << " (time=" << t << ", price=" << pj << ")" << std::endl;
        Rcout << "    Pattern: " << (C->inverse ? "iSHS" : "SHS") << std::endl;
        Rcout << "    Neckline at current time: " << neckline << std::endl;
        Rcout << "    Right shoulder price: " << rightShoulder << std::endl;
      }
      
      if (!C->inverse) { 
        //——————————————————————————————————————————————————————————————————————
        // SHS PATTERN BREAKOUT LOGIC (BEARISH)
        //——————————————————————————————————————————————————————————————————————
        
        // INVALIDATION: Price rises above right shoulder (except at shoulder itself)
        // WHY: SHS predicts downward breakout. If price goes up significantly, pattern fails
        if (pj > rightShoulder && j != C->piv[5]) {
          if (debug) {
            Rcout << "\n*** SHS PATTERN INVALIDATED at j=" << j << " ***" << std::endl;
            Rcout << "  Current price (" << pj << ") > Right shoulder (" << rightShoulder << ")" << std::endl;
            Rcout << "  Time: " << t << ", Index: " << j << std::endl;
          }
          
          // Record invalidated pattern in output
          out_name.push_back("SHS");
          out_valid.push_back(false);                  // Pattern invalidated
          out_firstPrePro.push_back(C->firstPipIndex); // Use first PIP index
          out_firstOrig.push_back(C->piv[0] + 1);     // Convert to 1-based
          out_break.push_back(NA_INTEGER);            // No breakout occurred
          out_lvl.push_back(C->discoveryLevel);
          
          done = true; // Mark for removal (invalidated)
        }
        // CONFIRMATION: Price breaks below neckline AND next price below shoulder
        // WHY: Need both conditions to avoid false breakouts from temporary dips
        else if (pj < neckline && j + 1 < N && pricesPtr[j + 1] < rightShoulder) {
          // Valid bearish breakout confirmed
          if (debug) {
            Rcout << "\n*** SHS BREAKOUT CONFIRMED at j=" << j << " ***" << std::endl;
            Rcout << "  Current price: " << pj << " < Neckline: " << neckline << std::endl;
            Rcout << "  Next price: " << pricesPtr[j + 1] << " < Right shoulder: " << rightShoulder << std::endl;
            Rcout << "  Breakout time: " << timesPtr[j + 1] << ", Breakout index: " << (j + 1) << std::endl;
            Rcout << "  Pattern points:" << std::endl;
            for (int k = 0; k < 6; k++) {
              Rcout << "    Point " << (k+1) << ": [" << C->piv[k] << ", " << timesPtr[C->piv[k]] << ", " << pricesPtr[C->piv[k]] << "]" << std::endl;
            }
          }
          
          out_name.push_back("SHS");
          out_valid.push_back(true);
          out_firstPrePro.push_back(C->firstPipIndex); // Use first PIP index
          out_firstOrig.push_back(C->piv[0] + 1); // Convert to 1-based
          out_break.push_back(j + 1);             // 1-based breakout position
          out_lvl.push_back(C->discoveryLevel);
          done = true; // Mark for removal (completed)
        }
      } else { 
        //——————————————————————————————————————————————————————————————————————
        // iSHS PATTERN BREAKOUT LOGIC (BULLISH)
        //——————————————————————————————————————————————————————————————————————
        
        // INVALIDATION: Price falls below right shoulder
        // WHY: iSHS predicts upward breakout. If price goes down significantly, pattern fails
        if (pj < rightShoulder && j != C->piv[5]) {
          if (debug) {
            Rcout << "\n*** iSHS PATTERN INVALIDATED at j=" << j << " ***" << std::endl;
            Rcout << "  Current price (" << pj << ") < Right shoulder (" << rightShoulder << ")" << std::endl;
            Rcout << "  Time: " << t << ", Index: " << j << std::endl;
          }
          
          // Record invalidated pattern in output
          out_name.push_back("iSHS");
          out_valid.push_back(false);                  // Pattern invalidated
          out_firstPrePro.push_back(C->firstPipIndex); // Use first PIP index
          out_firstOrig.push_back(C->piv[0] + 1);     // Convert to 1-based
          out_break.push_back(NA_INTEGER);            // No breakout occurred
          out_lvl.push_back(C->discoveryLevel);
          
          done = true; // Mark for removal (invalidated)
        }
        // CONFIRMATION: Price breaks above neckline AND next price above shoulder  
        // WHY: Need both conditions to avoid false breakouts from temporary spikes
        else if (pj > neckline && j + 1 < N && pricesPtr[j + 1] > rightShoulder) {
          // Valid bullish breakout confirmed
          if (debug) {
            Rcout << "\n*** iSHS BREAKOUT CONFIRMED at j=" << j << " ***" << std::endl;
            Rcout << "  Current price: " << pj << " > Neckline: " << neckline << std::endl;
            Rcout << "  Next price: " << pricesPtr[j + 1] << " > Right shoulder: " << rightShoulder << std::endl;
            Rcout << "  Breakout time: " << timesPtr[j + 1] << ", Breakout index: " << (j + 1) << std::endl;
            Rcout << "  Pattern points:" << std::endl;
            for (int k = 0; k < 6; k++) {
              Rcout << "    Point " << (k+1) << ": [" << C->piv[k] << ", " << timesPtr[C->piv[k]] << ", " << pricesPtr[C->piv[k]] << "]" << std::endl;
            }
          }
          
          out_name.push_back("iSHS");
          out_valid.push_back(true);
          out_firstPrePro.push_back(C->firstPipIndex); // Use first PIP index
          out_firstOrig.push_back(C->piv[0] + 1); // Convert to 1-based
          out_break.push_back(j + 1);             // 1-based breakout position  
          out_lvl.push_back(C->discoveryLevel);
          done = true; // Mark for removal (completed)
        }
      }
      
      // Remove completed or invalidated patterns from active list
      if (done) it = active.erase(it);
      else      ++it;
    }
  }
  
  //——————————————————————————————————————————————————————————————————————————————
  // STEP 5: HANDLE INCOMPLETE PATTERNS
  //——————————————————————————————————————————————————————————————————————————————
  
  // Mark remaining active patterns as invalid (no breakout occurred)
  // These are patterns that were detected but never had a confirmed breakout
  if (debug) {
    Rcout << "\n=== HANDLING INCOMPLETE PATTERNS ===" << std::endl;
    Rcout << "Remaining active patterns: " << active.size() << std::endl;
  }
  
  for(auto &act : active) {
    Candidate *C = act.c;
    
    if (debug) {
      Rcout << "\nIncomplete pattern:" << std::endl;
      Rcout << "  Type: " << (C->inverse ? "iSHS" : "SHS") << std::endl;
      Rcout << "  Discovery level: " << C->discoveryLevel << std::endl;
      Rcout << "  Right shoulder: [" << C->piv[5] << ", " << timesPtr[C->piv[5]] << ", " << pricesPtr[C->piv[5]] << "]" << std::endl;
      Rcout << "  Pattern points:" << std::endl;
      for (int k = 0; k < 6; k++) {
        Rcout << "    Point " << (k+1) << ": [" << C->piv[k] << ", " << timesPtr[C->piv[k]] << ", " << pricesPtr[C->piv[k]] << "]" << std::endl;
      }
    }
    
    out_name.push_back(C->inverse ? "iSHS" : "SHS");
    out_valid.push_back(false);                      // No valid breakout
    out_firstPrePro.push_back(C->firstPipIndex);    // First PIP index in PIP array (1-based)
    out_firstOrig.push_back(C->piv[0] + 1);         // Convert to 1-based
    out_break.push_back(NA_INTEGER);                // No breakout occurred
    out_lvl.push_back(C->discoveryLevel);
  }
  
  //——————————————————————————————————————————————————————————————————————————————
  // STEP 6: FINAL SUMMARY
  //——————————————————————————————————————————————————————————————————————————————
  
  if (debug) {
    Rcout << "\n=== twoRuns FINAL SUMMARY ===" << std::endl;
    Rcout << "Algorithm: Incremental pattern detection with efficient breakout sweep" << std::endl;
    Rcout << "Total patterns detected: " << buf.size() << std::endl;
    
    // Count patterns by type and validity
    int validSHS = 0, invalidSHS = 0, validISHS = 0, invalidISHS = 0;
    for (size_t p = 0; p < out_name.size(); p++) {
      if (out_name[p] == "SHS") {
        if (out_valid[p]) validSHS++; else invalidSHS++;
      } else if (out_name[p] == "iSHS") {
        if (out_valid[p]) validISHS++; else invalidISHS++;
      }
    }
    
    Rcout << "Pattern breakdown:" << std::endl;
    Rcout << "  Total patterns found: " << out_name.size() << std::endl;
    Rcout << "  Valid patterns: " << std::count(out_valid.begin(), out_valid.end(), true) << std::endl;
    Rcout << "  Invalid patterns: " << std::count(out_valid.begin(), out_valid.end(), false) << std::endl;
    Rcout << "  SHS patterns: " << std::count(out_name.begin(), out_name.end(), std::string("SHS")) << " (Valid: " << validSHS << ", Invalid: " << invalidSHS << ")" << std::endl;
    Rcout << "  iSHS patterns: " << std::count(out_name.begin(), out_name.end(), std::string("iSHS")) << " (Valid: " << validISHS << ", Invalid: " << invalidISHS << ")" << std::endl;
    if (out_name.size() > 0) {
      Rcout << "  Overall valid rate: " << (std::count(out_valid.begin(), out_valid.end(), true) * 100.0 / out_name.size()) << "%" << std::endl;
    }
    
    if (out_name.size() > 0) {
      Rcout << "\nFirst few patterns:" << std::endl;
      for (size_t p = 0; p < std::min(5, (int)out_name.size()); p++) {
        Rcout << "  " << (p+1) << ". " << out_name[p] << " at position " << out_firstPrePro[p] 
              << " (" << (out_valid[p] ? "VALID" : "INVALID") << ")";
        if (out_valid[p] && out_break[p] != NA_INTEGER) {
          Rcout << " Breakout: " << out_break[p];
        }
        Rcout << std::endl;
      }
    }
    
    Rcout << "====================================================" << std::endl;
  }
  
  //——————————————————————————————————————————————————————————————————————————————
  // STEP 7: RETURN RESULTS
  //——————————————————————————————————————————————————————————————————————————————
  
  // Package results in R-compatible format
  return List::create(
    _["patternInfo.PatternName"]          = out_name,      // "SHS" or "iSHS"
    _["patternInfo.validPattern"]         = out_valid,     // true/false
    _["patternInfo.firstIndexinPrePro"]   = out_firstPrePro, // First pivot index in time-sorted activePIPs buffer (1-based)
    _["patternInfo.firstIndexinOriginal"] = out_firstOrig, // First pivot index in original time series (1-based)
    _["patternInfo.breakoutIndexinOrig"]  = out_break,     // 1-based breakout index (or NA)
    _["PIPlvl"]                           = out_lvl        // PIP discovery level
  );
}
