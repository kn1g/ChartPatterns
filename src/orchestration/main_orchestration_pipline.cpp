// [[Rcpp::plugins(openmp)]]
// [[Rcpp::depends(RcppEigen)]]
#include <Rcpp.h>
using namespace Rcpp;

//------------------------------------------------------------------------------
// Forward‐Deklarationen für eure bestehenden C++‐Hooks
//------------------------------------------------------------------------------
// Detektiere Perceptually Important Points (PIPs)
//   price: Vektor simulierter Preise
//   returns: Indizes der PIPs
//------------------------------------------------------------------------------ 
IntegerVector detect_PIPs_cpp(const NumericVector& price);

//------------------------------------------------------------------------------
// Detektiere Head‐and‐Shoulders‐Muster anhand der PIPs
//   pip_idx: Indizes der PIPs
//   price, date: Vektoren simulierte Preise und Daten
//   returns: DataFrame mit Spalten `first_idx`, `breakout_idx`, `pattern_name`
//------------------------------------------------------------------------------
DataFrame detect_patterns_cpp(const IntegerVector& pip_idx,
                              const NumericVector& price,
                              const NumericVector& date);

//------------------------------------------------------------------------------
// Berechne Net‐Returns für alle Muster in einem Pfad
//   price, pip_idx, patterns: wie oben
//   sigma: historische Volatilität
//   cutoffs: Vektor aller Cutoff‐Multiplikatoren
//   commission: Transaktionskosten pro Seite
//   returns: Vektor net returns pro Muster
//------------------------------------------------------------------------------
NumericVector compute_returns_cpp(const NumericVector& price,
                                  const IntegerVector& pip_idx,
                                  const DataFrame& patterns,
                                  double sigma,
                                  const NumericVector& cutoffs,
                                  double commission);

//------------------------------------------------------------------------------
// Simulationstyp‐Enums
//------------------------------------------------------------------------------
enum SimType { BOOTSTRAP=1, RANDOMWALK=2, AR1=3, GARCH11=4 };

//------------------------------------------------------------------------------
// Simulations‐Funktionen
//------------------------------------------------------------------------------
// 1) Bootstrap‐Resampling: Ziehe mit Zurücklegen aus hist. log‐Renditen
//------------------------------------------------------------------------------
void simulate_bootstrap(const NumericVector& hist_lr,
                        NumericVector& sim_ret) {
  int Tm1 = hist_lr.size();
  for (int t = 0; t < Tm1; ++t) {
    int idx = floor(R::runif(0.0, double(Tm1)));
    sim_ret[t] = hist_lr[idx];
  }
}

//------------------------------------------------------------------------------
// 2) Random Walk (Normalverteilung mit µ,σ aus hist. Daten)
//------------------------------------------------------------------------------
void simulate_randomwalk(const NumericVector& hist_lr,
                         NumericVector& sim_ret) {
  double mu    = mean(hist_lr);
  double sigma = sd(hist_lr);
  int Tm1      = hist_lr.size();
  for (int t = 0; t < Tm1; ++t) {
    sim_ret[t] = R::rnorm(mu, sigma);
  }
}

//------------------------------------------------------------------------------
// 3) AR(1)‐Simulation: r_t = µ + φ (r_{t-1}-µ) + ε_t
//------------------------------------------------------------------------------
void simulate_ar1(const NumericVector& hist_lr,
                  NumericVector& sim_ret) {
  int Tm1 = hist_lr.size();
  // φ‐Schätzer via einfacher Regression
  NumericVector x = hist_lr[ Range(0, Tm1-2) ];
  NumericVector y = hist_lr[ Range(1, Tm1-1) ];
  double phi      = sum((x - mean(x)) * (y - mean(y))) /
                    sum((x - mean(x)) * (x - mean(x)));
  double mu       = mean(hist_lr);
  // ε‐Varianz
  NumericVector resid = y - (mu + phi*(x - mu));
  double sigma_eps    = sd(resid);
  // simulate
  sim_ret[0] = hist_lr[0];
  for (int t = 1; t < Tm1; ++t) {
    sim_ret[t] = mu + phi*(sim_ret[t-1] - mu) + R::rnorm(0.0, sigma_eps);
  }
}

//------------------------------------------------------------------------------
// 4) GARCH(1,1) ist aufwändiger: in Rcpp nicht trivial ohne externe Libs.
//    Ihr könnt stattdessen in R via rugarch simulieren und dann hier nur laden.
//------------------------------------------------------------------------------
void simulate_garch11(const NumericVector& /*hist_lr*/,
                      NumericVector& /*sim_ret*/) {
  stop("GARCH(1,1)‐Simulation bitte in R vorab durchführen oder eigene C++‐Lib einbinden.");
}

//------------------------------------------------------------------------------
// Hilfsfunktion: Rekonstruiere Preis‐Pfad aus Log‐Renditen
//------------------------------------------------------------------------------
void build_price_path(const NumericVector& hist_price,
                      const NumericVector& sim_ret,
                      NumericVector& price_out) {
  int T = hist_price.size();
  price_out[0] = hist_price[0];
  for (int t = 1; t < T; ++t) {
    price_out[t] = price_out[t-1] * std::exp(sim_ret[t-1]);
  }
}

//------------------------------------------------------------------------------
// Hauptfunktion: vollständige, modulare Pipeline in C++
//------------------------------------------------------------------------------
// [[Rcpp::export]]
List runHSPipeline_cpp(List Stock_Data,         // List of stocks with their data
                       // Simulation parameters
                       int sim_no,              // Number of simulations PER datasets
                       int sim_type,            // Holds the Simulation function
                       NumericVector cutoffs,   // Cutoffs for the Bender et al study
                       IntegerVector seeds
                       double commission,       // Commission for the returns calculations for the Bender study
                       ) {

  // First we differentiate between real datasets that only need the pip pipline, Pattern recognition, returns calculations and tests
  // versus we need to simulate from the data first and then run the same pipeline

  // 1) Real datasets
  if (sim_type == 0) {
    // Check if PIPs already exist and if not run PIP detection
    // PIPs are stored in the Stock_Data[[i]]$PIPData
    // We will iterate over all stocks and check if the vector is present
    for (int i = 0; i < Stock_Data.size(); ++i) {
      if (Stock_Data[i]["PIPData"].isNULL()) {
        // PIPs do not exist, run PIP detection and print a warning
        Rcout << "PIPs do not exist for stock " << i << ", running PIP detection" << std::endl;
        // Run PIP detection (we can run every Filter algorithm like cut-off filter etc. as long as they return only indices and we can mask the original data with the indices)
        // index_preprocessing is simply a wrapper funktion that can contain different filters and return the indices
        IntegerVector pip_idx = index_preprocessing(Stock_Data[i]["PRICE"], filter_type);
        // Store PIPs in Stock_Data[[i]]$PIPData
        Stock_Data[i]["PIPData"] = pip_idx;
      } 

    // We now should have pre-processed data that we can use for the pattern recognition and returns calculations
    // We will iterate over all stocks and run the pattern recognition and returns calculations
    for (int i = 0; i < Stock_Data.size(); ++i) {
      // Pattern recognition
      DataFrame patterns = detect_patterns_cpp(Stock_Data[i]["PIPData"], Stock_Data[i]["PRICE"], Stock_Data[i]["DATE"]);
      // Returns calculations
    }

  }
}  

  // 2) Simulated datasets




  int N = Stock_Data.size();
  // 1) Vorberechne hist. Log‐Renditen und Sigma pro Firma
  std::vector< NumericVector > hist_lr(N);
  std::vector< double >        sigmas(N);
  for (int i = 0; i < N; ++i) {
    NumericVector P  = Stock_Data[i]["PRICE"];
    int T            = P.size();
    NumericVector lr(T-1);
    for (int t = 1; t < T; ++t) {
      lr[t-1] = std::log(P[t]/P[t-1]);
    }
    hist_lr[i] = lr;
    sigmas[i]  = sd(lr);
  }

  // 2) Container für Ergebnisse
  NumericMatrix global_means(sim_no,1);
  NumericMatrix firm_means(sim_no,N);

  // 3) Parallel‐Bootstrap über b=0..sim_no-1
  #pragma omp parallel for
  for (int b = 0; b < sim_no; ++b) {
    RNGScope scope;
    R::GetRNGstate();
    R::set_seed(seeds[b]);
    R::PutRNGstate();

    std::vector<int> counts(N,0);

    // 3a) pro Firma
    for (int i = 0; i < N; ++i) {
      DataFrame df        = Stock_Data[i];
      NumericVector P_hist = df["PRICE"];
      NumericVector D     = df["DATE"];
      int T               = P_hist.size();

      // 3a.i) simulate log‐returns
      NumericVector sim_ret(T-1);
      switch(sim_type) {
        case BOOTSTRAP:   simulate_bootstrap(hist_lr[i], sim_ret); break;
        case RANDOMWALK:  simulate_randomwalk(hist_lr[i], sim_ret); break;
        case AR1:         simulate_ar1(hist_lr[i], sim_ret); break;
        case GARCH11:     simulate_garch11(hist_lr[i], sim_ret); break;
        default:          Rf_error("Unknown sim_type");
      }

      // 3a.ii) price path
      NumericVector P_sim(T);
      build_price_path(P_hist, sim_ret, P_sim);

      // 3a.iii) PIP & Pattern
      IntegerVector pip_idx = detect_PIPs_cpp(P_sim);
      DataFrame patterns   = detect_patterns_cpp(pip_idx, P_sim, D);

      // 3a.iv) compute net returns
      NumericVector Rn = compute_returns_cpp(P_sim, pip_idx, patterns,
                                             sigmas[i], cutoffs, commission);

      // 3a.v) Mittelwert pro Firma
      double sum_r = 0.0; int cnt = 0;
      for (int j=0; j < Rn.size(); ++j) {
        if (!NumericVector::is_na(Rn[j])) { sum_r+=Rn[j]; ++cnt; }
      }
      counts[i]        = cnt;
      firm_means(b,i)  = (cnt>0 ? sum_r/cnt : NA_REAL);
    }

    // 3b) globaler Mittelwert
    double tot = 0.0; int totc = 0;
    for (int i=0; i<N; ++i) {
      if (counts[i]>0) { tot += firm_means(b,i)*counts[i]; totc += counts[i]; }
    }
    global_means(b,0) = (totc>0 ? tot/totc : NA_REAL);
  }

  return List::create(
    Named("global_means") = global_means,
    Named("firm_means")   = firm_means
  );
}
