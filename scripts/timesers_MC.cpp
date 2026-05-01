#include <Rcpp.h>

#include <algorithm>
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

  NumericVector ts_data(n);

  for (int i = 0; i < n; i++) {
    ts_data[i] = (R::rnorm(residuals_point, residuals_sd));
  }

  return ts_data;
}