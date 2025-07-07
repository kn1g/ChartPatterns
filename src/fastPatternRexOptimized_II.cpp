// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include <cstring>
using namespace Rcpp;

//——— small structs ———

// Holds one 6-pivot window candidate
struct Candidate {
  int pipIdx[6];   // 0-based indices into the ORIGINAL series
  int start;       // 0-based index in the PIP list where this window began
  int level;       // = start + 6, the PIPlvl at detection
  double a, b;     // neckline line:  price ≈ a * time + b
  bool inverse;    // false=SHS, true=iSHS
};

// While scanning the full series we keep pointers to active candidates
struct Active { Candidate *c; };

//——— export ———

// [[Rcpp::export]]
List fastPatternRexOptimized(const List& dataList) {
  // 1) unpack inputs
  List ts            = dataList["TSData"];
  NumericVector times = ts["DATE"];
  NumericVector prices= ts["PRICE"];
  IntegerVector pivRaw  = dataList["PIPData"];      //  assumed to be 0-based 
  
  int M = pivRaw.size(), N = times.size();
  
  // 2) one pass over the PIPs: collect every 6-pivot SHS/iSHS
  std::vector<Candidate> cand;
  cand.reserve(std::max(0, M - 5));
  
  for(int i = 0; i + 5 < M; ++i) {
    // compute neckline through pivRaw i+2 and i+4
    double t2 = times[pivRaw[i+2]], p2 = prices[pivRaw[i+2]];
    double t4 = times[pivRaw[i+4]], p4 = prices[pivRaw[i+4]];
        // the six pivot‐prices
    double p0 = prices[pivRaw[i  ]],
           p1 = prices[pivRaw[i+1]],
           p3 = prices[pivRaw[i+3]],
           p5 = prices[pivRaw[i+5]];

    double dt = t4 - t2;
    double pt = p4 - p2;
    double a, b;
    if (dt == 0.0 | pt == 0.0){
        a = 0;
        b = p2;
    } else{
        a = pt / dt;
        b = p2 - a * t2;
    }     
    
    // — SHS test —
    bool isSHS =
      (p0 < p1 && p0 < p2 &&
       p1 < p3 && p5 < p3 &&
       p5 > a * times[pivRaw[i+5]] + b &&
       p1 > a * times[pivRaw[i+1]] + b &&
       p0 < a * times[pivRaw[i  ]] + b);
    
    if (isSHS) {
      Candidate C;
      for(int k = 0; k < 6; ++k) C.pipIdx[k] = pivRaw[i+k];
      C.start   = i;
      C.level   = i + 6;
      C.a       = a; 
      C.b       = b;
      C.inverse = false;
      cand.push_back(C);
    }
    
    // — inverse SHS test —
    bool isInv =
      (p0 > p1 && p0 > p2 &&
       p1 > p3 && p5 > p3 &&
       p5 < a * times[pivRaw[i+5]] + b &&
       p1 < a * times[pivRaw[i+1]] + b &&
       p0 > a * times[pivRaw[i  ]] + b);
    
    if (isInv) {
      Candidate C;
      for(int k = 0; k < 6; ++k) C.pipIdx[k] = pivRaw[i+k];
      C.start   = i;
      C.level   = i + 6;
      C.a       = a; 
      C.b       = b;
      C.inverse = true;
      cand.push_back(C);
    }
  }
  
  // 3) sort by activation point (the 6th pivot index)
  std::sort(cand.begin(), cand.end(),
            [&](Candidate const &A, Candidate const &B){
              return A.pipIdx[5] < B.pipIdx[5];
            });
  
  // 4) sweep the full series once, checking every active candidate
  std::vector<Active> active;
  active.reserve(cand.size());
  size_t nextToActivate = 0;
  
  // outputs
  std::vector<std::string> out_name;
  std::vector<bool>        out_valid;
  std::vector<int>         out_pre, out_orig, out_break, out_lvl;
  
  for(int j = 0; j + 1 < N; ++j) {
    // enqueue newly‐activated candidates
    while(nextToActivate < cand.size() &&
          cand[nextToActivate].pipIdx[5] == j)
    {
      active.push_back({ &cand[nextToActivate++] });
    }
    
    double t  = times[j],
           pj = prices[j];
    
    // scan actives
    for(auto it = active.begin(); it != active.end(); ) {
      Candidate *C = it->c;
      double neckline = C->a * t + C->b;
      double shoulder = prices[C->pipIdx[5]];
      bool done = false;
      
      if (!C->inverse) {
        // SHS invalidation
        if (pj > shoulder && j != C->pipIdx[5]) {
          done = true;
        }
        // SHS breakout
        else if (pj < neckline && prices[j+1] < shoulder) {
          out_name .push_back("SHS");
          out_valid.push_back(true);
          out_pre  .push_back(C->start + 1);
          out_orig .push_back(C->pipIdx[0] + 1);
          out_break.push_back(j + 1);
          out_lvl  .push_back(C->level);
          done = true;
        }
      } else {
        // inverse‐SHS invalidation
        if (pj < shoulder && j != C->pipIdx[5]) {
          done = true;
        }
        // inverse‐SHS breakout
        else if (pj > neckline && prices[j+1] > shoulder) {
          out_name .push_back("iSHS");
          out_valid.push_back(true);
          out_pre  .push_back(C->start + 1);
          out_orig .push_back(C->pipIdx[0] + 1);
          out_break.push_back(j + 1);
          out_lvl  .push_back(C->level);
          done = true;
        }
      }
      
      if (done) it = active.erase(it);
      else      ++it;
    }
  }
  
  // 5) any survivors never broke out → mark invalid
  for(auto &act : active) {
    Candidate *C = act.c;
    out_name .push_back( C->inverse ? "iSHS" : "SHS" );
    out_valid.push_back(false);
    out_pre  .push_back(C->start + 1);
    out_orig .push_back(C->pipIdx[0] + 1);
    out_break.push_back(NA_INTEGER);
    out_lvl  .push_back(C->level);
  }
  
  // 6) return exactly your six fields
  return List::create(
    _["patternInfo.PatternName"]          = out_name,
    _["patternInfo.validPattern"]         = out_valid,
    _["patternInfo.firstIndexinPrePro"]   = out_pre,
    _["patternInfo.firstIndexinOriginal"] = out_orig,
    _["patternInfo.breakoutIndexinOrig"]  = out_break,
    _["PIPlvl"]                           = out_lvl
  );
}
