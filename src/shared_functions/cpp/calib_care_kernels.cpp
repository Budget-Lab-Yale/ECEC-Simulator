// calib_care_kernels.cpp
//
// Compiled kernels of the calibration inner loop (fit_calibration_care.R).
// Loaded by calib_care_kernels() through Rcpp::sourceCpp(); every kernel has
// an R twin that is used when compilation is unavailable, and the two agree
// to floating-point rounding (tests/testthat/test_calibration_inner.R).

#include <Rcpp.h>
#include <cmath>
using namespace Rcpp;


// Custom-objective gradient and diagonal hessian of pair units (the pair
// branch of calib_care_gradients()). For pair row i at nest e_i, the 169
// within-nest utilities are
//   z_{c1,c2} = A1[i, c1] + A2[i, c2] + delta[e_i, c1] + delta[e_i, c2]
//               + kap[e_i, (c1, c2)] + V[i, (c1, c2)],
// cells in catalog order (child 1 slowest). With P = softmax(z) and the
// child marginals P1 (sum over c2), P2 (sum over c1):
//   grad_k = w (P_k - L_k),  hess_k = hess_factor w P_k (1 - P_k).
//
// Params:
//   A1, A2 (n x 13): booster margins of child 1 / child 2
//   delta (3 x 13), kap (3 x 169): constants by nest
//   e (int, 1-based nest of each row), Vt (169 x n): V / lambda, transposed
//     (rows contiguous)
//   w (n): booster weights; L1, L2 (n x 13): label marginals
//   hess_factor (dbl)
//
// Returns: list(g1, h1, g2, h2), each n x 13
// [[Rcpp::export]]
List calib_pair_gradients_cpp(NumericMatrix A1, NumericMatrix A2, NumericMatrix delta,
                              NumericMatrix kap, IntegerVector e, NumericMatrix Vt,
                              NumericVector w, NumericMatrix L1, NumericMatrix L2,
                              double hess_factor) {
  const int n = A1.nrow();
  const int nC = A1.ncol();
  const int J = nC * nC;
  NumericMatrix g1(n, nC), h1(n, nC), g2(n, nC), h2(n, nC);
  std::vector<double> z(J), u1(nC), u2(nC), m1(nC), m2(nC);
  for (int i = 0; i < n; i++) {
    const int ei = e[i] - 1;
    const double* vi = &Vt(0, i);
    for (int c = 0; c < nC; c++) {
      u1[c] = A1(i, c) + delta(ei, c);
      u2[c] = A2(i, c) + delta(ei, c);
    }
    double zmax = R_NegInf;
    for (int c1 = 0; c1 < nC; c1++) {
      for (int c2 = 0; c2 < nC; c2++) {
        const int j = c1 * nC + c2;
        const double v = u1[c1] + u2[c2] + kap(ei, j) + vi[j];
        z[j] = v;
        if (v > zmax) zmax = v;
      }
    }
    long double s = 0;
    for (int j = 0; j < J; j++) {
      z[j] = std::exp(z[j] - zmax);
      s += z[j];
    }
    const double sd = (double) s;
    for (int c = 0; c < nC; c++) { m1[c] = 0; m2[c] = 0; }
    for (int c1 = 0; c1 < nC; c1++) {
      for (int c2 = 0; c2 < nC; c2++) {
        const double p = z[c1 * nC + c2] / sd;
        m1[c1] += p;
        m2[c2] += p;
      }
    }
    const double wi = w[i];
    for (int c = 0; c < nC; c++) {
      g1(i, c) = wi * (m1[c] - L1(i, c));
      h1(i, c) = hess_factor * wi * m1[c] * (1 - m1[c]);
      g2(i, c) = wi * (m2[c] - L2(i, c));
      h2(i, c) = hess_factor * wi * m2[c] * (1 - m2[c]);
    }
  }
  return List::create(_["g1"] = g1, _["h1"] = h1, _["g2"] = g2, _["h2"] = h2);
}
