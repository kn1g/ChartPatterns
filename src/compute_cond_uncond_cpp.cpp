#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
List compute_cond_uncond_cpp(
    NumericVector prices,         // length N
    IntegerVector subper_idx,     // length N (fixed 5y bin ids per obs)
    IntegerVector breakouts,      // vector of tb (1-based) after dedup
    IntegerVector horizons,       // vector of H
    int d                         // d-lag
) {
  int N = prices.size();
  int E = breakouts.size();
  int Hn = horizons.size();

  // We'll accumulate into vectors, reserve rough capacity
  std::vector<int>   cond_subper;
  std::vector<int>   cond_h;
  std::vector<double> cond_ret;

  std::vector<int>   uncond_subper;
  std::vector<int>   uncond_h;
  std::vector<double> uncond_ret;

  cond_subper.reserve( (size_t)E * (size_t)Hn );
  cond_h.reserve(      (size_t)E * (size_t)Hn );
  cond_ret.reserve(    (size_t)E * (size_t)Hn );

  // For unconditional we roughly reserve N/H avg
  uncond_subper.reserve( (size_t)N );
  uncond_h.reserve(      (size_t)N );
  uncond_ret.reserve(    (size_t)N );

  // ---- Conditional: for each event and each horizon ----
  for (int ei = 0; ei < E; ++ei) {
    int tb = breakouts[ei]; // 1-based
    int entry = tb + d;
    if (entry < 1 || entry > N) continue; // guard

    for (int hi = 0; hi < Hn; ++hi) {
      int H = horizons[hi];
      int exit = entry + H;
      if (exit <= N) {
        double r = std::log(prices[exit-1] / prices[entry-1]); // -1 for 0-based C++
        cond_subper.push_back(subper_idx[entry-1]);
        cond_h.push_back(H);
        cond_ret.push_back(r);
      }
    }
  }

  // ---- Unconditional: non-overlapping blocks per horizon ----
  for (int hi = 0; hi < Hn; ++hi) {
    int H = horizons[hi];
    if (N <= H) continue;
    // starts: 1, 1+H, 1+2H, ...
    for (int s = 1; s + H <= N; s += H) {
      double r = std::log(prices[s+H-1] / prices[s-1]);
      uncond_subper.push_back(subper_idx[s-1]);
      uncond_h.push_back(H);
      uncond_ret.push_back(r);
    }
  }

  // Wrap into data.frames (tibbles can be made in R)
  DataFrame cond = DataFrame::create(
    _["subper_id"] = cond_subper,
    _["horizon"]   = cond_h,
    _["Rcond"]     = cond_ret,
    _["stringsAsFactors"] = false
  );

  DataFrame uncond = DataFrame::create(
    _["subper_id"] = uncond_subper,
    _["horizon"]   = uncond_h,
    _["Runcond"]   = uncond_ret,
    _["stringsAsFactors"] = false
  );

  return List::create(_["cond"] = cond, _["uncond"] = uncond);
}





// # 1) (Optional strict Lo) forward-fill to daily before this step
// #    Otherwise, keep your current PRICE/DATE and be consistent about interpretation.

// ids <- names(USAll_withPIPs)
// horizons <- c(1)  # Lo headline; or c(1,3,5,10,30)
// d <- 3

// # prepare a list of per-id cond/uncond quickly
// library(dplyr)

// out_list <- lapply(ids, function(id) {
//   ts <- USAll_withPIPs[[id]]$TSData
//   prices <- ts$PRICE
//   # subperiod id vector (fixed 5y bins)
//   subper_id <- fixed_five_year_bin_id(ts$DATE, anchor_year = 1962L)

//   # dedup events for this id (one per day, lowest PIPlvl)
//   ev_id <- results_twoRuns_ext %>%
//     filter(id == !!id, patternInfo.validPattern, !is.na(patternInfo.breakoutIndexinOrig)) %>%
//     group_by(id, tb = patternInfo.breakoutIndexinOrig) %>% slice_min(order_by = PIPlvl, n=1, with_ties = FALSE) %>%
//     ungroup()

//   if (nrow(ev_id) == 0) {
//     return(list(cond = tibble(id=character(), subper_id=integer(), horizon=integer(), Rcond=double()),
//                 uncond = tibble(id=character(), subper_id=integer(), horizon=integer(), Runcond=double())))
//   }

//   # Call C++
//   res_cpp <- compute_cond_uncond_cpp(
//     prices              = prices,
//     subper_idx          = subper_id,
//     breakouts           = as.integer(ev_id$tb),
//     horizons            = as.integer(horizons),
//     d                   = as.integer(d)
//   )

//   # Bind id and map subper labels later
//   cond   <- tibble(id = id) %>% bind_cols(as_tibble(res_cpp$cond))
//   uncond <- tibble(id = id) %>% bind_cols(as_tibble(res_cpp$uncond))
//   list(cond = cond, uncond = uncond)
// })

// cond_df   <- bind_rows(lapply(out_list, `[[`, "cond"))   %>%
//   mutate(subper = bin_label(subper_id, anchor_year = 1962L)) %>%
//   select(id, subper, horizon, Rcond)

// uncond_df <- bind_rows(lapply(out_list, `[[`, "uncond")) %>%
//   mutate(subper = bin_label(subper_id, anchor_year = 1962L)) %>%
//   select(id, subper, horizon, Runcond)
