#include <Rcpp.h>
#include <vector>
#include <algorithm>
using namespace Rcpp;

// forward‐declare your TP finder (returns 1-based indices)
IntegerVector FindTurningPoints(NumericVector data);

// [[Rcpp::export]]
List checkWindowCreationDiff(const List& dataList) {
  
  // 0) Unpack inputs
  List          TSData   = dataList["TSData"];
  IntegerVector PIPData  = dataList["PIPData"];      // raw PIP positions (1-based)
  NumericVector price    = TSData["PRICE"];          // full price series
  int           num_PIP  = PIPData.size();           // how many raw PIPs total
  
  // will hold the last level’s “true” pivots, in 0-based form
  std::vector<int> recentIndices;
  
  // output: only levels where something changed outside ±5 positions
  List bigDiffLevels;
  
  // Only start once we have at least 8 raw pivots
  if (num_PIP > 7) {
    // For each new PIP arrival (levels 8 .. num_PIP-1)
    for (int i = 7; i < num_PIP - 1; ++i) {
      
      // 1) Build the first (i+1) raw‐PIP indices, convert to 0-based & sort
      IntegerVector indices = PIPData[Rcpp::Range(0, i)] - 1;
      std::sort(indices.begin(), indices.end());
      
      // 2) Find the “true” turning‐point pivots in that sub-series
      IntegerVector tp = FindTurningPoints(price[indices]) - 1;
      indices = indices[tp];   // keep only those positions
      
      // 3) Copy into a std::vector<int> and sort (for easy find/compare)
      std::vector<int> currIndices(indices.size());
      for (int k = 0; k < (int)indices.size(); ++k)
        currIndices[k] = indices[k];
      std::sort(currIndices.begin(), currIndices.end());
      
      if (i == 7) {
        // first time: just initialize recentIndices
        recentIndices = currIndices;
      }
      else {
        // which raw‐PIP was just added?  (1-based in PIPData)
        int samePip1b = PIPData[i];
        // convert to 0-based to locate in currIndices
        int samePip0b = samePip1b - 1;
        
        // 4) Determine which pivots appear/disappear
        std::vector<int> added, removed;
        for (int x : currIndices) {
          if (std::find(recentIndices.begin(), recentIndices.end(), x)
              == recentIndices.end())
            added.push_back(x);
        }
        for (int x : recentIndices) {
          if (std::find(currIndices.begin(), currIndices.end(), x)
              == currIndices.end())
            removed.push_back(x);
        }
        
        // 5) Find where the new PIP sits in the sorted current pivot list
        int centerPos = std::distance(
          currIndices.begin(),
          std::find(currIndices.begin(), currIndices.end(), samePip0b)
        );
        
        // 6) Check if any added/removed pivot lies >5 slots away from centerPos
        bool anyBigDiff = false;
        for (int x : added) {
          int pos = std::distance(
            currIndices.begin(),
            std::find(currIndices.begin(), currIndices.end(), x)
          );
          if (std::abs(pos - centerPos) > 5) { anyBigDiff = true; break; }
        }
        if (!anyBigDiff) {
          for (int x : removed) {
            int pos = std::distance(
              recentIndices.begin(),
              std::find(recentIndices.begin(), recentIndices.end(), x)
            );
            if (std::abs(pos - centerPos) > 5) { anyBigDiff = true; break; }
          }
        }
        
        // 7) If any pivot change is outside ±5, record this entire level
        if (anyBigDiff) {
          List levelData;
          levelData["level"]          = i + 1;       // R‐style 1-based level
          levelData["samePip"]        = samePip1b;   // which raw PIP triggered it
          levelData["added"]          = added;       // new true pivots
          levelData["removed"]        = removed;     // lost true pivots
          levelData["currentPipSet"]  = currIndices; // this level’s true pivots
          levelData["previousPipSet"] = recentIndices; 
          bigDiffLevels.push_back(levelData);
        }
        
        // 8) Slide window: this becomes the reference for the next iteration
        recentIndices = currIndices;
      }
    }
  }
  
  // Return only the cases where an out-of-window change happened
  return bigDiffLevels;
}
