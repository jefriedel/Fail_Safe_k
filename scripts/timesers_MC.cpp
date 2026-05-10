#include <Rcpp.h>

#include <algorithm>
#include <complex>
// #include <random> //needed for C++ random
#include <vector>

using namespace Rcpp;

// [[Rcpp::export]]
List ts_MC(int n_a, int n_b, List phase_a, List phase_b, int total_runs = 1) {
  // NumericVector ts_MC(int n, double intercept_point, double intercept_sd,
  //                     double slope_point, double slope_sd, double
  //                     autocor_point, double autocor_sd, double
  //                     residuals_point, double residuals_sd) {
  if (n_a < 2 || n_b < 2) {
    return List::create(_["error"] = "Sample size too small");
  }

  // Pull in variables into C++ for simplicity
  int n = n_a + n_b;

  double intercept_point_a = phase_a["intercept_point"];
  double intercept_sd_a = phase_a["intercept_sd"];
  double slope_point_a = phase_a["slope_point"];
  double slope_sd_a = phase_a["slope_sd"];
  double autocor_point = phase_a["autocor_point"];
  double autocor_sd = phase_a["autocor_sd"];
  double residuals_point_a = phase_a["residuals_point"];
  double residuals_sd_a = phase_a["residuals_sd"];

  double curr_intercept_a;
  double curr_slope_a;
  double curr_residual_a;

  double intercept_point_b = phase_b["intercept_point"];
  double intercept_sd_b = phase_b["intercept_sd"];
  double slope_point_b = phase_b["slope_point"];
  double slope_sd_b = phase_b["slope_sd"];
  double residuals_point_b = phase_b["residuals_point"];
  double residuals_sd_b = phase_b["residuals_sd"];

  double curr_intercept_b;
  double curr_slope_b;
  double curr_residual_b;

  /* Need to lose the first 25 data points in autoregression.
   Common statistical practice to ensure that the autoregressive
   process stabalizes*/
  short burn_in = 25;
  std::vector<double> ts_burn_data(n + burn_in);

  NumericVector ts_data(n);
  NumericVector ts_output_m(total_runs);
  NumericVector ts_output_sd(total_runs);
  // ////For C++ random values
  // static std::mt19937 gen(std::random_device{}());
  //  std::normal_distribution<double> dist_noise(0.0, 1.0);
  //  std::normal_distribution<double> dist_phi(autocor_point, autocor_sd);

  // Pull random seed from R
  RNGScope scope;
  for (int r = 0; r <= total_runs - 1; r++) {
    // Starting with standard autoregressive error
    double phi = R::rnorm(autocor_point, autocor_sd);

    if (phi >= 1.0) {  // Per Gemini, need 1.0 for floating point precision
      phi = 0.999;
    } else if (phi <= -1.0) {
      phi = -0.999;
    }

    // Initial residual
    ts_burn_data[0] = R::rnorm(0, 1);

    // Loop for autocorrelated residuals
    for (int i = 1; i < n + burn_in; i++) {
      double new_error = R::rnorm(0, 1);
      ts_burn_data[i] = (ts_burn_data[i - 1] * phi) + new_error;
    }

    // Get rid of burned data
    for (int i = 0; i < n; i++) {
      ts_data[i] = ts_burn_data[i + burn_in];
    }

    // Standardize using computational identity
    double sum_ts = 0.0;
    double ss_ts = 0.0;

    for (int i = 0; i < n; i++) {
      sum_ts += ts_data[i];
      ss_ts += ts_data[i] * ts_data[i];
    }

    double m = sum_ts / n;
    double s = (ss_ts - (sum_ts * sum_ts / n));

    s = std::sqrt(std::max(0.0, s / (n - 1)));

    if (s > 1e-10) {
      for (int i = 0; i < n; i++) {
        ts_data[i] = (ts_data[i] - m) / s;
      }
    } else {
      for (int i = 0; i < n; i++) {
        ts_data[i] = 0.0;
      }
    }

    curr_intercept_a = R::rnorm(intercept_point_a, intercept_sd_a);
    curr_slope_a = R::rnorm(slope_point_a, slope_sd_a);
    curr_residual_a = R::rnorm(residuals_point_a, residuals_sd_a);

    curr_intercept_b = R::rnorm(intercept_point_b, intercept_sd_b);
    curr_slope_b = R::rnorm(slope_point_b, slope_sd_b);
    curr_residual_b = R::rnorm(residuals_point_b, residuals_sd_b);

    for (int i = 0; i < n; i++) {
      if (i + 1 <= n - n_b) {
        ts_data[i] = curr_intercept_a + (curr_slope_a * (i + 1)) +
                     (ts_data[i] * curr_residual_a);
      } else {
        ts_data[i] = curr_intercept_b + (curr_slope_b * (i + 1 - n_a)) +
                     (ts_data[i] * curr_residual_b);
      }
    }
    double sum_MC = 0.0;
    double ss_MC = 0.0;

    for (int i = 0; i < n; i++) {
      sum_MC += ts_data[i];
      ss_MC += ts_data[i] * ts_data[i];
    }

    double m_MC = sum_MC / n;
    double s_MC = (ss_MC - (sum_MC * sum_MC / n));

    s_MC = std::sqrt(std::max(0.0, s_MC / (n - 1)));

    ts_output_m[r] = m_MC;
    ts_output_sd[r] = s_MC;
  }

  return List::create(_["MC_mean"] = ts_output_m, _["MC_sd"] = ts_output_sd);
}