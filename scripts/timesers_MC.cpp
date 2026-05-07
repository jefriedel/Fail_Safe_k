#include <Rcpp.h>

#include <algorithm>
#include <complex>
// #include <random> //needed for C++ random
#include <vector>

using namespace Rcpp;

// [[Rcpp::export]]
NumericVector ts_MC(int n, double intercept_point, double intercept_sd,
                    double slope_point, double slope_sd, double autocor_point,
                    double autocor_sd, double residuals_point,
                    double residuals_sd) {
  if (n < 2) {
    return NumericVector::create(_["error"] = NA_REAL);
  }

  /* Need to lose the first 25 data points as common statistical practice
  to ensure that the autoregressive process stabalizes*/
  short burn_in = 25;
  std::vector<double> ts_burn_data(n + burn_in);

  // ////For C++ random values
  // static std::mt19937 gen(std::random_device{}());
  //  std::normal_distribution<double> dist_noise(0.0, 1.0);
  //  std::normal_distribution<double> dist_phi(autocor_point, autocor_sd);

  RNGScope scope;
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

  NumericVector ts_data(n);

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
  return ts_data;
}