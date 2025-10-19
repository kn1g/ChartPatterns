#include <Rcpp.h>
#include <vector>
using namespace Rcpp;


//' @name FindTurningPoints
//' @title FindTurningPoints
//' @description Filters the turningpoints in a dataset
//' @param data The dataset
//' @return Returns a vector with indizes with turningpoints. Is it the index or index + 1?
//' @examples
//' c(1:10)
//'
//' @export
// [[Rcpp::export]]
IntegerVector FindTurningPoints(NumericVector data) {

  std::vector<int> results(data.size());
  double a = 0, b = 0, c = 0;
  int k = 0, j = 0;

  results[0] = 1;


   for(int i = 1; i < (data.size()-1); ++i){
     a = data[i-1];
     b = data[i];
     c = data[i+1];
     k = 1;
     k = 1;

      // advance k while the *next* element equals b, but never read past the end
      while ((i + k) < (int)data.size() && data[i + k] == b) {
        ++k;
      }
      // c is the first non-equal after the plateau, or b itself if we ran off the end
      c = ((i + k) < (int)data.size()) ? data[i + k] : b;


     if((a < b && b > c) || (a > b && b < c)){
       ++j;
       results[j] = i+1;
     }
   }
   if(data.size() > 1){
   results[j+1] = data.size();
   results.resize(j+2);
   }else{
     Function warning("warning");
     warning("You can not find turninpoints in a vector with one element.");
   }

   return wrap(results);
}

