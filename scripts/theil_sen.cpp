// #include <Rcpp.h>

// #include <algorithm>
// #include <vector>

// using namespace Rcpp;

// // [[Rcpp::export]]
// NumericVector theil_sen_cpp(NumericVector x, NumericVector y) {
//   // Check if vectors are <= 1
//   int n = y.size();

//   if (n < 2) {
//     return NumericVector::create(_["intercept"] = NA_REAL,
//                                  _["slope"] = NA_REAL);
//   }

//   // Calculate all pairwise slopes******
//   // Create vector, create correct number of rows
//   std::vector<double> slopes;
//   slopes.reserve(n * (n - 1) / 2);

//   // Calculate slopes - Loop through data points
//   for (int i = 0; i < n; i++) {
//     for (int j = i + 1; j < n; j++) {
//       double dx = x[j] - x[i];
//       double dy = y[j] - y[i];

//       // Catch divide by zero
//       if (dx != 0) {
//         slopes.push_back(dy / dx);
//       }
//     }
//   }

//   // Median Slopes

//   // If slopes empty for some reason
//   if (slopes.empty()) {
//     return NumericVector::create(_["intercept"] = y[0], _["slope"] = 0.0);
//   }

//   std::sort(slopes.begin(), slopes.end());

//   // Calculate median
//   double b;
//   int slope_count = slopes.size();
//   if (slope_count % 2 == 0) {
//     b = (slopes[slope_count / 2] + slopes[slope_count / 2 - 1]) / 2.0;
//   } else {
//     b = slopes[slope_count / 2];
//   }

//   // Calculate intercept via Wilcox (2001)

//   // Sort original data
//   std::vector<double> y_sorted = as<std::vector<double>>(y);
//   std::vector<double> x_sorted = as<std::vector<double>>(x);

//   std::sort(y_sorted.begin(), y_sorted.end());
//   std::sort(x_sorted.begin(), x_sorted.end());

//   // Calculate medians
//   double y_med, x_med;  // Created variables
//   if (n % 2 == 0) {
//     y_med = (y_sorted[n / 2] + y_sorted[n / 2 - 1]) / 2.0;
//     x_med = (x_sorted[n / 2] + x_sorted[n / 2 - 1]) / 2.0;
//   } else {
//     y_med = y_sorted[n / 2];
//     x_med = x_sorted[n / 2];
//   }

//   // Create intercept variable, calculate
//   double a = y_med - b * x_med;

//   // Return as a named vector for R
//   return NumericVector::create(_["intercept"] = a, _["slope"] = b);
// }
