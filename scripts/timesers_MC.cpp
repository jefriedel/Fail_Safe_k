// #include <Rcpp.h>

// #include <algorithm>
// // #include <complex>
// //  #include <random> //needed for C++ random
// #include <vector>

// using namespace Rcpp;

// // [[Rcpp::export]]
// List ts_MC(int n_a, int n_b, List phase_a, List phase_b, int total_runs = 1) {
//   // NumericVector ts_MC(int n, double intercept_point, double intercept_sd,
//   //                     double slope_point, double slope_sd, double
//   //                     autocor_point, double autocor_sd, double
//   //                     residuals_point, double residuals_sd) {
//   if (n_a < 2 || n_b < 2) {
//     return List::create(_["error"] = "Sample size too small");
//   }

//   double intercept_point_a = phase_a["intercept_point"];
//   double intercept_sd_a = phase_a["intercept_sd"];
//   double slope_point_a = phase_a["slope_point"];
//   double slope_sd_a = phase_a["slope_sd"];
//   double autocor_point = phase_a["autocor_point"];
//   double autocor_sd = phase_a["autocor_sd"];
//   double residuals_point_a = phase_a["residuals_point"];
//   double residuals_sd_a = phase_a["residuals_sd"];

//   double curr_intercept_a;
//   double curr_slope_a;
//   double curr_residual_a;

//   double intercept_point_b = phase_b["intercept_point"];
//   double intercept_sd_b = phase_b["intercept_sd"];
//   double slope_point_b = phase_b["slope_point"];
//   double slope_sd_b = phase_b["slope_sd"];
//   double residuals_point_b = phase_b["residuals_point"];
//   double residuals_sd_b = phase_b["residuals_sd"];

//   double curr_intercept_b;
//   double curr_slope_b;
//   double curr_residual_b;

//   /* Need to lose the first 25 data points in autoregression.
//    Common statistical practice to ensure that the autoregressive
//    process stabalizes*/
//   short burn_in = 25;
//   std::vector<double> ts_burn_data(n_b + burn_in);

//   NumericVector ts_data(n_b);
//   NumericVector ts_output_m_a(total_runs);
//   NumericVector ts_output_sd_a(total_runs);

//   NumericVector ts_output_m_a_app(total_runs);

//   NumericVector ts_output_m_b(total_runs);
//   NumericVector ts_output_sd_b(total_runs);

//   NumericVector ts_sim_a(n_b);
//   NumericVector ts_sim_b(n_b);
//   // ////For C++ random values
//   // static std::mt19937 gen(std::random_device{}());
//   //  std::normal_distribution<double> dist_noise(0.0, 1.0);
//   //  std::normal_distribution<double> dist_phi(autocor_point, autocor_sd);

//   // Pull random seed from R
//   RNGScope scope;
//   for (int r = 0; r <= total_runs - 1; r++) {
//     // Starting with standard autoregressive error
//     double phi = R::rnorm(autocor_point, autocor_sd);

//     if (phi >= 1.0) {  // Per Gemini, need 1.0 for floating point precision
//       phi = 0.999;
//     } else if (phi <= -1.0) {
//       phi = -0.999;
//     }

//     // Second loop added to have independent residuals per Tarlow
//     for (int a = 0; a < 2; a++) {
//       // Initial residual

//       ts_burn_data[0] = R::rnorm(0, 1);

//       // Loop for autocorrelated residuals
//       for (int i = 1; i < n_b + burn_in; i++) {
//         double new_error = R::rnorm(0, 1);
//         ts_burn_data[i] = (ts_burn_data[i - 1] * phi) + new_error;
//       }

//       // Get rid of burned data
//       for (int i = 0; i < n_b; i++) {
//         ts_data[i] = ts_burn_data[i + burn_in];
//       }

//       // Standardize using computational identity
//       double sum_ts = 0.0;
//       double ss_ts = 0.0;

//       for (int i = 0; i < n_b; i++) {
//         sum_ts += ts_data[i];
//         ss_ts += ts_data[i] * ts_data[i];
//       }

//       double m = sum_ts / n_b;
//       double s = (ss_ts - (sum_ts * sum_ts / n_b));

//       s = std::sqrt(std::max(0.0, s / (n_b - 1)));

//       if (s > 1e-10) {
//         for (int i = 0; i < n_b; i++) {
//           ts_data[i] = (ts_data[i] - m) / s;
//           if (a == 0) {
//             ts_sim_a[i] = ts_data[i];
//           } else {
//             ts_sim_b[i] = ts_data[i];
//           }
//         }
//       } else {
//         for (int i = 0; i < n_b; i++) {
//           ts_data[i] = 0.0;

//           if (a == 0) {
//             ts_sim_a[i] = ts_data[i];
//           } else {
//             ts_sim_b[i] = ts_data[i];
//           }
//         }
//       }
//     }
//     curr_intercept_a = R::rnorm(intercept_point_a, intercept_sd_a);
//     curr_slope_a = R::rnorm(slope_point_a, slope_sd_a);
//     curr_residual_a = R::rnorm(residuals_point_a, residuals_sd_a);

//     curr_intercept_b = R::rnorm(intercept_point_b, intercept_sd_b);
//     curr_slope_b = R::rnorm(slope_point_b, slope_sd_b);
//     curr_residual_b = R::rnorm(residuals_point_b, residuals_sd_b);

//     double sum_MC_a = 0.0;
//     double ss_MC_a = 0.0;

//     double sum_MC_a_app = 0.0;

//     double sum_MC_b = 0.0;
//     double ss_MC_b = 0.0;

//     for (int i = 0; i < n_b; i++) {
//       // Pretend time is (i + 1) instead of (i + n_a + 1) for app to match
//       // Tarlow
//       double sim_a_app = curr_intercept_a + (curr_slope_a * (i + 1)) +
//                          (ts_sim_a[i] * curr_residual_a);

//       // Calculate point
//       ts_sim_a[i] = curr_intercept_a + (curr_slope_a * (i + n_a + 1)) +
//                     (ts_sim_a[i] * curr_residual_a);

//       ts_sim_b[i] = curr_intercept_b + (curr_slope_b * (i + 1)) +
//                     (ts_sim_b[i] * curr_residual_b);

//       sum_MC_a_app += sim_a_app;
//       // Start accumulatingn information for mean and standard deviation
//       sum_MC_a += ts_sim_a[i];
//       ss_MC_a += ts_sim_a[i] * ts_sim_a[i];

//       sum_MC_b += ts_sim_b[i];
//       ss_MC_b += ts_sim_b[i] * ts_sim_b[i];
//     }

//     double m_MC_a = sum_MC_a / n_b;
//     double s_MC_a = (ss_MC_a - (sum_MC_a * sum_MC_a / n_b));

//     double m_MC_b = sum_MC_b / n_b;
//     double s_MC_b = (ss_MC_b - (sum_MC_b * sum_MC_b / n_b));

//     double m_MC_a_app = sum_MC_a_app / n_b;
//     ts_output_m_a_app[r] = m_MC_a_app;

//     s_MC_a = std::sqrt(std::max(0.0, s_MC_a / (n_b - 1)));
//     s_MC_b = std::sqrt(std::max(0.0, s_MC_b / (n_b - 1)));

//     ts_output_m_a[r] = m_MC_a;
//     ts_output_sd_a[r] = s_MC_a;

//     ts_output_m_b[r] = m_MC_b;
//     ts_output_sd_b[r] = s_MC_b;
//   }
//   return List::create(
//       _["MC_mean_a"] = ts_output_m_a, _["MC_sd_a"] = ts_output_sd_a,
//       _["MC_mean_a_app"] = ts_output_m_a_app, _["MC_mean_b"] = ts_output_m_b,
//       _["MC_sd_b"] = ts_output_sd_b);
// }