// calib_care_kernels.cpp
//
// Compiled kernels of the calibration inner loop (fit_calibration_care.R).
// Loaded by calib_care_kernels() through Rcpp::sourceCpp(); every kernel has
// an R twin that is used when compilation is unavailable, and the two agree
// to floating-point rounding (tests/testthat/test_calibration_inner.R).
// The row-wise kernels (care gradients, tree traversal, tree margins, block
// moments of the constants solver) run in nthreads OpenMP threads; rows are
// computed on their own and block sums are taken over a fixed set of row
// chunks, so the results do not depend on the thread count.

// [[Rcpp::plugins(openmp)]]
#include <Rcpp.h>
#include <cmath>
#ifdef _OPENMP
#include <omp.h>
#endif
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
//   hess_factor (dbl); nthreads (int)
//
// Returns: list(g1, h1, g2, h2), each n x 13
// [[Rcpp::export]]
List calib_pair_gradients_cpp(NumericMatrix A1, NumericMatrix A2, NumericMatrix delta,
                              NumericMatrix kap, IntegerVector e, NumericMatrix Vt,
                              NumericVector w, NumericMatrix L1, NumericMatrix L2,
                              double hess_factor, int nthreads) {
  const int n = A1.nrow();
  const int nC = A1.ncol();
  const int J = nC * nC;
  const int nk = kap.nrow();
  const int nd = delta.nrow();
  NumericMatrix g1(n, nC), h1(n, nC), g2(n, nC), h2(n, nC);
  const double *pA1 = A1.begin(), *pA2 = A2.begin(), *pD = delta.begin(), *pK = kap.begin(),
               *pV = Vt.begin(), *pw = w.begin(), *pL1 = L1.begin(), *pL2 = L2.begin();
  const int* pe = e.begin();
  double *pg1 = g1.begin(), *ph1 = h1.begin(), *pg2 = g2.begin(), *ph2 = h2.begin();
#pragma omp parallel num_threads(nthreads)
  {
  std::vector<double> z(J), u1(nC), u2(nC), m1(nC), m2(nC);
#pragma omp for schedule(static)
  for (int i = 0; i < n; i++) {
    const int ei = pe[i] - 1;
    const double* vi = pV + (long) i * J;
    for (int c = 0; c < nC; c++) {
      u1[c] = pA1[i + (long) c * n] + pD[ei + c * nd];
      u2[c] = pA2[i + (long) c * n] + pD[ei + c * nd];
    }
    double zmax = R_NegInf;
    for (int c1 = 0; c1 < nC; c1++) {
      for (int c2 = 0; c2 < nC; c2++) {
        const int j = c1 * nC + c2;
        const double v = u1[c1] + u2[c2] + pK[ei + j * nk] + vi[j];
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
    const double wi = pw[i];
    for (int c = 0; c < nC; c++) {
      const long ic = i + (long) c * n;
      pg1[ic] = wi * (m1[c] - pL1[ic]);
      ph1[ic] = hess_factor * wi * m1[c] * (1 - m1[c]);
      pg2[ic] = wi * (m2[c] - pL2[ic]);
      ph2[ic] = hess_factor * wi * m2[c] * (1 - m2[c]);
    }
  }
  }
  return List::create(_["g1"] = g1, _["h1"] = h1, _["g2"] = g2, _["h2"] = h2);
}


// Leaf node of one row in one tree of a tree table (calib_extract_trees()):
// xgboost's rule, 'yes' when x < split, 'missing' when x is NA, else 'no'.
// x and split are float32-rounded doubles, so the comparison equals
// xgboost's float32 comparison.
static inline int calib_leaf_of(const int* feat, const double* split, const int* yes,
                                const int* no, const int* miss, const double* xi) {
  int node = 0;
  while (feat[node] > 0) {
    const double xv = xi[feat[node] - 1];
    if (std::isnan(xv)) node = miss[node];
    else if (xv < split[node]) node = yes[node];
    else node = no[node];
  }
  return node;
}


// Leaf ids of every row in the given trees (calib_tree_leaves()).
//
// Params:
//   feature, yes, no, missing (int, n_nodes x n_trees), split (dbl): tree
//     table; xt (p x n): float32-rounded design, transposed; trees (int,
//     1-based); nthreads (int)
//
// Returns: (int matrix) n x length(trees) leaf node ids (0-based)
// [[Rcpp::export]]
IntegerMatrix calib_tree_leaves_cpp(IntegerMatrix feature, NumericMatrix split, IntegerMatrix yes,
                                    IntegerMatrix no, IntegerMatrix missing, NumericMatrix xt,
                                    IntegerVector trees, int nthreads) {
  const int nn = feature.nrow();
  const int n = xt.ncol();
  const int p = xt.nrow();
  const int nt = trees.size();
  IntegerMatrix out(n, nt);
  const int *pf = feature.begin(), *py = yes.begin(), *po = no.begin(), *pm = missing.begin(),
            *ptr = trees.begin();
  const double *ps = split.begin(), *px = xt.begin();
  int* pout = out.begin();
#pragma omp parallel for num_threads(nthreads) schedule(static)
  for (int i = 0; i < n; i++) {
    for (int k = 0; k < nt; k++) {
      const long off = (long) (ptr[k] - 1) * nn;
      pout[i + (long) k * n] = calib_leaf_of(pf + off, ps + off, py + off, po + off, pm + off,
                                             px + (long) i * p);
    }
  }
  return out;
}


// Booster margin by class (calib_tree_margin()): the sum over the trees of
// each class of the row's leaf value, accumulated in tree order in long
// double (as R's rowSums()).
//
// Params:
//   feature, yes, no, missing (int), split, leafval (dbl): n_nodes x
//     n_trees tree table and leaf values; xt (p x n): float32-rounded
//     design, transposed; n_class (int); nthreads (int)
//
// Returns: (dbl matrix) n x n_class
// [[Rcpp::export]]
NumericMatrix calib_tree_margin_cpp(IntegerMatrix feature, NumericMatrix split, IntegerMatrix yes,
                                    IntegerMatrix no, IntegerMatrix missing, NumericMatrix leafval,
                                    NumericMatrix xt, int n_class, int nthreads) {
  const int nn = feature.nrow();
  const int T = feature.ncol();
  const int n = xt.ncol();
  const int p = xt.nrow();
  NumericMatrix out(n, n_class);
  const int *pf = feature.begin(), *py = yes.begin(), *po = no.begin(), *pm = missing.begin();
  const double *ps = split.begin(), *pl = leafval.begin(), *px = xt.begin();
  double* pout = out.begin();
#pragma omp parallel num_threads(nthreads)
  {
  std::vector<long double> acc(n_class);
#pragma omp for schedule(static)
  for (int i = 0; i < n; i++) {
    const double* xi = px + (long) i * p;
    for (int k = 0; k < n_class; k++) acc[k] = 0;
    for (int t = 0; t < T; t++) {
      const long off = (long) t * nn;
      const int leaf = calib_leaf_of(pf + off, ps + off, py + off, po + off, pm + off, xi);
      acc[t % n_class] += pl[off + leaf];
    }
    for (int k = 0; k < n_class; k++) pout[i + (long) k * n] = (double) acc[k];
  }
  }
  return out;
}


// Moments of one block of row-wise logits (the evaluate() step of
// calib_solve_constants()). Row i has utilities Zt[, i] + shift and
// probabilities P_i = softmax. Returns the weighted probability sums
// WP[j, q] = sum_i W[i, q] P_ij for every weight column q, and
// EE = sum_i W[i, wh] E_i E_i' with E_i = S' P_i.
// The exponentials of the base utilities are precomputed once per solve
// (EZt = exp(Zt - column max)), so an evaluation needs only J exponentials
// of the shift: P_ij is proportional to EZt[j, i] exp(shift_j - max shift).
// The caller passes use_ez = false when exp(Zbase - max) could underflow
// for a cell that the shift makes relevant (spread of Zt plus spread of the
// shift above ~600); rows are then computed from Zt directly.
//
// Params:
//   Zt (J x n): base utilities, transposed; EZt (J x n): exp(Zt - column
//     max); shift (J): S %*% par
//   W (n x q): weight columns (moment weights, hessian weight)
//   S (J x p): statistics; wh (int, 1-based column of W for the hessian)
//   use_ez (lgl): use EZt (see above); nthreads (int)
//
// Returns: list(WP = J x q, EE = p x p)
// [[Rcpp::export]]
List calib_logit_block_cpp(NumericMatrix Zt, NumericMatrix EZt, NumericVector shift,
                           NumericMatrix W, NumericMatrix S, int wh, bool use_ez, int nthreads) {
  const int J = Zt.nrow();
  const int n = Zt.ncol();
  const int q = W.ncol();
  const int p = S.ncol();
  const int h = wh - 1;
  std::vector<double> es(J);
  double smax = R_NegInf;
  for (int j = 0; j < J; j++) if (shift[j] > smax) smax = shift[j];
  for (int j = 0; j < J; j++) es[j] = std::exp(shift[j] - smax);
  // Nonzero pattern of S (statistics are sparse 0/1 indicators)
  std::vector<std::vector<int> > nzj(J);
  std::vector<std::vector<double> > nzv(J);
  for (int j = 0; j < J; j++) {
    for (int k = 0; k < p; k++) {
      if (S(j, k) != 0) { nzj[j].push_back(k); nzv[j].push_back(S(j, k)); }
    }
  }
  // Rows in a fixed number of chunks, each summed on its own and then added
  // in chunk order: the result does not depend on the thread count
  const int nchunk = std::max(1, std::min(64, n));
  std::vector<double> wp_c((size_t) nchunk * J * q, 0.0);
  std::vector<double> ee_c((size_t) nchunk * p * p, 0.0);
  const double *pZ = Zt.begin(), *pEZ = EZt.begin(), *pW = W.begin(), *psh = shift.begin();
#pragma omp parallel num_threads(nthreads)
  {
  std::vector<double> P(J), E(p);
#pragma omp for schedule(dynamic)
  for (int c = 0; c < nchunk; c++) {
    const int i0 = (int) ((long) n * c / nchunk);
    const int i1 = (int) ((long) n * (c + 1) / nchunk);
    double* wp = &wp_c[(size_t) c * J * q];
    double* ee = &ee_c[(size_t) c * p * p];
    for (int i = i0; i < i1; i++) {
      double s = 0;
      if (use_ez) {
        const double* ezi = pEZ + (long) i * J;
        for (int j = 0; j < J; j++) {
          P[j] = ezi[j] * es[j];
          s += P[j];
        }
      }
      if (!use_ez || !(s > 0) || !std::isfinite(s)) {
        const double* zi = pZ + (long) i * J;
        double zmax = R_NegInf;
        for (int j = 0; j < J; j++) {
          P[j] = zi[j] + psh[j];
          if (P[j] > zmax) zmax = P[j];
        }
        s = 0;
        for (int j = 0; j < J; j++) {
          P[j] = std::exp(P[j] - zmax);
          s += P[j];
        }
      }
      for (int k = 0; k < p; k++) E[k] = 0;
      for (int j = 0; j < J; j++) {
        P[j] /= s;
        for (size_t t = 0; t < nzj[j].size(); t++) E[nzj[j][t]] += nzv[j][t] * P[j];
      }
      for (int cc = 0; cc < q; cc++) {
        const double w = pW[i + (long) cc * n];
        if (w == 0) continue;
        double* col = wp + (size_t) cc * J;
        for (int j = 0; j < J; j++) col[j] += w * P[j];
      }
      const double wi = pW[i + (long) h * n];
      if (wi != 0) {
        for (int a2 = 0; a2 < p; a2++) {
          if (E[a2] == 0) continue;
          const double wa = wi * E[a2];
          for (int b2 = 0; b2 < p; b2++) ee[(size_t) b2 * p + a2] += wa * E[b2];
        }
      }
    }
  }
  }
  NumericMatrix WP(J, q), EE(p, p);
  for (int c = 0; c < nchunk; c++) {
    const double* wp = &wp_c[(size_t) c * J * q];
    const double* ee = &ee_c[(size_t) c * p * p];
    for (long t = 0; t < (long) J * q; t++) WP[t] += wp[t];
    for (long t = 0; t < (long) p * p; t++) EE[t] += ee[t];
  }
  return List::create(_["WP"] = WP, _["EE"] = EE);
}


// One Newton step on fixed splits (calib_round_leaf_values()): per class k,
// leaf value -eta G / (H + reg_lambda) with G, H the sums of grad and hess
// over the rows in the leaf (accumulated in row order, as rowsum()), and the
// margin increment of every row.
//
// Params:
//   leaves (int, n x G): 0-based leaf ids of this round's trees
//   grad, hess (n x G); n_nodes (int); eta, reg_lambda (dbl)
//
// Returns: list(leafval = n_nodes x G, delta = n x G)
// [[Rcpp::export]]
List calib_round_leaf_values_cpp(IntegerMatrix leaves, NumericMatrix grad, NumericMatrix hess,
                                 int n_nodes, double eta, double reg_lambda) {
  const int n = leaves.nrow();
  const int G = leaves.ncol();
  NumericMatrix vals(n_nodes, G), delta(n, G);
  std::vector<double> gs(n_nodes), hs(n_nodes);
  std::vector<int> cnt(n_nodes);
  for (int k = 0; k < G; k++) {
    std::fill(gs.begin(), gs.end(), 0.0);
    std::fill(hs.begin(), hs.end(), 0.0);
    std::fill(cnt.begin(), cnt.end(), 0);
    for (int i = 0; i < n; i++) {
      const int nd = leaves(i, k);
      gs[nd] += grad(i, k);
      hs[nd] += hess(i, k);
      cnt[nd]++;
    }
    for (int nd = 0; nd < n_nodes; nd++) {
      if (cnt[nd] > 0) vals(nd, k) = -eta * gs[nd] / (hs[nd] + reg_lambda);
    }
    for (int i = 0; i < n; i++) delta(i, k) = vals(leaves(i, k), k);
  }
  return List::create(_["leafval"] = vals, _["delta"] = delta);
}


// Custom-objective gradient and diagonal hessian of only children (the
// one-child branch of calib_care_gradients()): z_c = A[i, c] +
// delta[e_i, c] + V[i, c], P = softmax(z), grad = w (P - L),
// hess = hess_factor w P (1 - P).
//
// Params:
//   A (n x 13): booster margins; delta (3 x 13); e (int, 1-based nest);
//   V (n x 13): V / lambda; w (n); L (n x 13): labels; hess_factor (dbl);
//   nthreads (int)
//
// Returns: list(g, h), each n x 13
// [[Rcpp::export]]
List calib_child_gradients_cpp(NumericMatrix A, NumericMatrix delta, IntegerVector e,
                               NumericMatrix V, NumericVector w, NumericMatrix L,
                               double hess_factor, int nthreads) {
  const int n = A.nrow();
  const int nC = A.ncol();
  const int nd = delta.nrow();
  NumericMatrix g(n, nC), h(n, nC);
  const double *pA = A.begin(), *pD = delta.begin(), *pV = V.begin(), *pw = w.begin(),
               *pL = L.begin();
  const int* pe = e.begin();
  double *pg = g.begin(), *ph = h.begin();
#pragma omp parallel num_threads(nthreads)
  {
  std::vector<double> z(nC);
#pragma omp for schedule(static)
  for (int i = 0; i < n; i++) {
    const int ei = pe[i] - 1;
    double zmax = R_NegInf;
    for (int c = 0; c < nC; c++) {
      const long ic = i + (long) c * n;
      z[c] = pA[ic] + pD[ei + c * nd] + pV[ic];
      if (z[c] > zmax) zmax = z[c];
    }
    long double s = 0;
    for (int c = 0; c < nC; c++) {
      z[c] = std::exp(z[c] - zmax);
      s += z[c];
    }
    const double sd = (double) s;
    const double wi = pw[i];
    for (int c = 0; c < nC; c++) {
      const long ic = i + (long) c * n;
      const double p = z[c] / sd;
      pg[ic] = wi * (p - pL[ic]);
      ph[ic] = hess_factor * wi * p * (1 - p);
    }
  }
  }
  return List::create(_["g"] = g, _["h"] = h);
}
