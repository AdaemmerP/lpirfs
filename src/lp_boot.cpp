// Replications of the recursive VAR bootstrap for local projections
// (Montiel Olea and Plagborg-Moller 2021, Section 5; Montiel Olea,
// Plagborg-Moller, Qian and Wolf 2026, Supplemental Appendix B).
//
// R estimates the VAR, draws the random numbers and describes each design
// as a plan (R/bootstrap.R). This code is deterministic: for replication b
// it simulates the data from the VAR with the residuals and the initial
// block drawn in R, then repeats the estimation of lp() on them. Each
// replication writes only to its own rows of the results, so the results
// do not depend on the number of threads.

// Armadillo must not print from worker threads; failures are returned as
// flags instead.
#define ARMA_WARN_LEVEL 0
#include <RcppArmadillo.h>
#include <RcppThread.h>
#include <cmath>
#include <vector>

namespace {

// One VAR with the local projections of the outcomes that share it.
struct Group {
  // Data generating process
  arma::mat Z;     // T x nz data, source of the initial blocks
  arma::mat A;     // nz x (nz p) slope coefficients [A_1, ..., A_p]
  arma::vec c;     // nz intercepts
  arma::mat U;     // T_res x nz centered residuals
  arma::imat idx;  // T_res x B residual draws, 0-based
  arma::ivec init; // B first rows of the initial blocks, 0-based
  int p;

  // Designs
  int type;              // 0: one coefficient per shock (nested QR), 1: Jorda
  arma::ivec xvar, xlag; // regressor columns: variable (-1: constant), lag
  arma::ivec out;        // outcome variables
  int transform;         // 0 level, 2 sum over horizons 0..h
  int offset;            // 0, or -1 for the method of Jorda (2005)
  arma::ivec lo, hi;     // rows of the regression per horizon, inclusive
  int H;

  // One coefficient per shock: column of the shock and of each outcome in t
  // (-1 if the outcome is not a regressor in t)
  arma::ivec shock_col, out_col;

  // Jorda: columns of the first lags of the ordered variables, the ordered
  // variables, the position of each shock and outcome in the ordering and
  // the rows of the VAR for the shock matrix
  arma::ivec lag1_col, ord, shock_ord, out_ord;
  int d_lo, d_hi;

  // Variance: 0 HC0, 1 HC1, 2 iid, 3 Newey-West with bandwidth nw_lag
  // (-1: the horizon)
  int vcov, nw_lag;

  // Shock size: 0 unit, 1 standard deviation of an observed shock,
  // 2 orthogonalized innovation from the regression with columns sx, 3 in
  // the shock matrix of Jorda
  int scale;
  int scale_var;
  arma::ivec sxvar, sxlag, s_shock_col;
  int s_lo, s_hi;

  // Bias correction of Herbst and Johannsen (2024)
  bool bias;
  std::vector<arma::uvec> controls; // columns of the controls per shock

  // Results, B x targets, targets ordered by horizon, shock, outcome
  int ns, nk;
};

arma::ivec as_ivec(const Rcpp::List& g, const char* name) {
  return Rcpp::as<arma::ivec>(g[name]);
}

Group read_group(const Rcpp::List& g) {
  Group G;
  G.Z = Rcpp::as<arma::mat>(g["Z"]);
  G.A = Rcpp::as<arma::mat>(g["A"]);
  G.c = Rcpp::as<arma::vec>(g["c"]);
  G.U = Rcpp::as<arma::mat>(g["U"]);
  G.idx = Rcpp::as<arma::imat>(g["idx"]);
  G.init = as_ivec(g, "init");
  G.p = Rcpp::as<int>(g["p"]);
  G.type = Rcpp::as<int>(g["type"]);
  G.xvar = as_ivec(g, "xvar");
  G.xlag = as_ivec(g, "xlag");
  G.out = as_ivec(g, "out");
  G.transform = Rcpp::as<int>(g["transform"]);
  G.offset = Rcpp::as<int>(g["offset"]);
  G.lo = as_ivec(g, "lo");
  G.hi = as_ivec(g, "hi");
  G.H = Rcpp::as<int>(g["H"]);
  G.shock_col = as_ivec(g, "shock_col");
  G.out_col = as_ivec(g, "out_col");
  G.lag1_col = as_ivec(g, "lag1_col");
  G.ord = as_ivec(g, "ord");
  G.shock_ord = as_ivec(g, "shock_ord");
  G.out_ord = as_ivec(g, "out_ord");
  G.d_lo = Rcpp::as<int>(g["d_lo"]);
  G.d_hi = Rcpp::as<int>(g["d_hi"]);
  G.vcov = Rcpp::as<int>(g["vcov"]);
  G.nw_lag = Rcpp::as<int>(g["nw_lag"]);
  G.scale = Rcpp::as<int>(g["scale"]);
  G.scale_var = Rcpp::as<int>(g["scale_var"]);
  G.sxvar = as_ivec(g, "sxvar");
  G.sxlag = as_ivec(g, "sxlag");
  G.s_shock_col = as_ivec(g, "s_shock_col");
  G.s_lo = Rcpp::as<int>(g["s_lo"]);
  G.s_hi = Rcpp::as<int>(g["s_hi"]);
  G.bias = Rcpp::as<bool>(g["bias"]);
  Rcpp::List ctrl = g["controls"];
  for (R_xlen_t i = 0; i < ctrl.size(); ++i) {
    G.controls.push_back(Rcpp::as<arma::uvec>(ctrl[i]));
  }
  G.ns = Rcpp::as<int>(g["ns"]);
  G.nk = Rcpp::as<int>(g["nk"]);
  return G;
}

// Small dense kernels for the replications. They run in worker threads, and
// a multi-threaded BLAS called from several threads at once oversubscribes
// the cores, so the loop does its linear algebra here, without BLAS or
// LAPACK. The matrices are small (observations x regressors).

// Four sums at a time, which compilers turn into vector instructions; a
// single sum would have to keep the order of its additions.
double dot(const double* x, const double* y, arma::uword n) {
  double s0 = 0.0, s1 = 0.0, s2 = 0.0, s3 = 0.0;
  arma::uword i = 0;
  for (; i + 4 <= n; i += 4) {
    s0 += x[i] * y[i];
    s1 += x[i + 1] * y[i + 1];
    s2 += x[i + 2] * y[i + 2];
    s3 += x[i + 3] * y[i + 3];
  }
  double s = (s0 + s2) + (s1 + s3);
  for (; i < n; ++i) s += x[i] * y[i];
  return s;
}

// y += a x
void axpy(double a, const double* x, double* y, arma::uword n) {
  arma::uword i = 0;
  for (; i + 4 <= n; i += 4) {
    y[i] += a * x[i];
    y[i + 1] += a * x[i + 1];
    y[i + 2] += a * x[i + 2];
    y[i + 3] += a * x[i + 3];
  }
  for (; i < n; ++i) y[i] += a * x[i];
}

// A' B
arma::mat crossprod(const arma::mat& A, const arma::mat& B) {
  arma::mat C(A.n_cols, B.n_cols);
  for (arma::uword j = 0; j < B.n_cols; ++j) {
    for (arma::uword i = 0; i < A.n_cols; ++i) {
      C(i, j) = dot(A.colptr(i), B.colptr(j), A.n_rows);
    }
  }
  return C;
}

// Y - Q[, 0..m-1] B[0..m-1, ]: residuals of Y after projecting on the first
// m columns of an orthonormal Q, with B = Q' Y.
arma::mat residuals(const arma::mat& Y, const arma::mat& Q, const arma::mat& B,
                    arma::uword m) {
  arma::mat U = Y;
  for (arma::uword k = 0; k < Y.n_cols; ++k) {
    double* u = U.colptr(k);
    for (arma::uword c = 0; c < m; ++c) {
      const double b = B(c, k);
      const double* q = Q.colptr(c);
      axpy(-b, q, u, Y.n_rows);
    }
  }
  return U;
}

// A B
arma::mat mult(const arma::mat& A, const arma::mat& B) {
  arma::mat C(A.n_rows, B.n_cols, arma::fill::zeros);
  for (arma::uword j = 0; j < B.n_cols; ++j) {
    double* c = C.colptr(j);
    for (arma::uword l = 0; l < A.n_cols; ++l) {
      const double b = B(l, j);
      const double* a = A.colptr(l);
      for (arma::uword i = 0; i < A.n_rows; ++i) c[i] += a[i] * b;
    }
  }
  return C;
}

// Thin QR by Householder reflections (Golub and Van Loan 2013, Alg. 5.2.1),
// X = Q R with Q n x k orthonormal and R k x k upper triangular.
void householder_qr(const arma::mat& X, arma::mat& Q, arma::mat& R) {
  const arma::uword n = X.n_rows, k = X.n_cols;
  arma::mat A = X;
  arma::vec tau(k, arma::fill::zeros);
  for (arma::uword j = 0; j < k && j < n; ++j) {
    double* a = A.colptr(j);
    const double alpha = a[j];
    const double xnorm = std::sqrt(dot(a + j + 1, a + j + 1, n - j - 1));
    if (xnorm == 0.0) continue; // H_j = I
    const double beta = -std::copysign(std::hypot(alpha, xnorm), alpha);
    tau[j] = (beta - alpha) / beta;
    const double scal = 1.0 / (alpha - beta);
    for (arma::uword i = j + 1; i < n; ++i) a[i] *= scal;
    a[j] = beta;
    // Apply H_j = I - tau v v' with v = (1, a[j+1..n-1]) to the columns
    // to the right.
    for (arma::uword c = j + 1; c < k; ++c) {
      double* x = A.colptr(c);
      const double w = tau[j] * (x[j] + dot(a + j + 1, x + j + 1, n - j - 1));
      x[j] -= w;
      axpy(-w, a + j + 1, x + j + 1, n - j - 1);
    }
  }
  R = arma::trimatu(A.head_rows(k));
  // Q = H_0 ... H_{k-1} times the first k columns of the identity.
  Q.zeros(n, k);
  for (arma::uword j = 0; j < k; ++j) Q(j, j) = 1.0;
  for (arma::uword jj = k; jj-- > 0;) {
    if (tau[jj] == 0.0) continue;
    const double* v = A.colptr(jj);
    for (arma::uword c = jj; c < k; ++c) {
      double* x = Q.colptr(c);
      const double w = tau[jj] * (x[jj] + dot(v + jj + 1, x + jj + 1, n - jj - 1));
      x[jj] -= w;
      axpy(-w, v + jj + 1, x + jj + 1, n - jj - 1);
    }
  }
}

// Solves R X = B for upper triangular R.
arma::mat solve_upper(const arma::mat& R, const arma::mat& B) {
  const arma::uword k = R.n_rows;
  arma::mat X = B;
  for (arma::uword c = 0; c < X.n_cols; ++c) {
    for (arma::uword ii = k; ii-- > 0;) {
      double s = X(ii, c);
      for (arma::uword l = ii + 1; l < k; ++l) s -= R(ii, l) * X(l, c);
      X(ii, c) = s / R(ii, ii);
    }
  }
  return X;
}

// Solves R' X = B for upper triangular R.
arma::mat solve_upper_t(const arma::mat& R, const arma::mat& B) {
  const arma::uword k = R.n_rows;
  arma::mat X = B;
  for (arma::uword c = 0; c < X.n_cols; ++c) {
    for (arma::uword i = 0; i < k; ++i) {
      double s = X(i, c);
      for (arma::uword l = 0; l < i; ++l) s -= R(l, i) * X(l, c);
      X(i, c) = s / R(i, i);
    }
  }
  return X;
}

// Lower Cholesky factor of a symmetric positive definite S; false if S is
// not positive definite.
bool chol_lower(const arma::mat& S, arma::mat& L) {
  const arma::uword n = S.n_rows;
  L.zeros(n, n);
  for (arma::uword j = 0; j < n; ++j) {
    double d = S(j, j);
    for (arma::uword l = 0; l < j; ++l) d -= L(j, l) * L(j, l);
    if (!(d > 0.0)) return false;
    L(j, j) = std::sqrt(d);
    for (arma::uword i = j + 1; i < n; ++i) {
      double s = S(i, j);
      for (arma::uword l = 0; l < j; ++l) s -= L(i, l) * L(j, l);
      L(i, j) = s / L(j, j);
    }
  }
  return true;
}

// Inverse of a symmetric positive definite S from its Cholesky factor.
bool inv_spd(const arma::mat& S, arma::mat& Si) {
  arma::mat L;
  if (!chol_lower(S, L)) return false;
  const arma::uword n = S.n_rows;
  arma::mat I(n, n, arma::fill::eye);
  // S^{-1} = L'^{-1} L^{-1}; L' is upper triangular.
  arma::mat Lt = L.t();
  arma::mat Linv = solve_upper_t(Lt, I); // L^{-1}
  Si = solve_upper(Lt, Linv);
  return true;
}

// Bootstrap data: the initial block of p rows from the data, then
// z_t = c + A_1 z_{t-1} + ... + A_p z_{t-p} + u*_t (var_sim.m of the
// Primer's code).
arma::mat simulate(const Group& G, arma::uword b) {
  const arma::uword T = G.Z.n_rows, n = G.Z.n_cols, p = G.p;
  arma::mat Y(T, n);
  Y.rows(0, p - 1) = G.Z.rows(G.init[b], G.init[b] + p - 1);
  arma::vec x(n * p);
  for (arma::uword t = p; t < T; ++t) {
    for (arma::uword l = 0; l < p; ++l) {
      x.subvec(l * n, (l + 1) * n - 1) = Y.row(t - l - 1).t();
    }
    const arma::uword r = G.idx(t - p, b);
    for (arma::uword i = 0; i < n; ++i) {
      double z = G.c[i] + G.U(r, i);
      for (arma::uword l = 0; l < n * p; ++l) z += G.A(i, l) * x[l];
      Y(t, i) = z;
    }
  }
  return Y;
}

// Regressors on the rows lo..hi: the constant, or variable v lagged l.
arma::mat regressors(const arma::mat& Y, const arma::ivec& var,
                     const arma::ivec& lag, int lo, int hi) {
  const arma::uword n = hi - lo + 1;
  arma::mat X(n, var.n_elem);
  for (arma::uword j = 0; j < var.n_elem; ++j) {
    if (var[j] < 0) {
      X.col(j).ones();
    } else {
      X.col(j) = Y.submat(lo - lag[j], var[j], hi - lag[j], var[j]);
    }
  }
  return X;
}

// Outcomes at horizon h for base period tau = t + offset (transforms.R).
arma::mat outcomes(const Group& G, const arma::mat& Y, int h, int lo, int hi) {
  const arma::uword n = hi - lo + 1;
  arma::mat out(n, G.out.n_elem);
  for (arma::uword k = 0; k < G.out.n_elem; ++k) {
    const int v = G.out[k];
    const int s = h + G.offset;
    if (G.transform == 2) {
      arma::vec acc(n, arma::fill::zeros);
      for (int j = 0; j <= h; ++j) {
        acc += Y.submat(lo + j + G.offset, v, hi + j + G.offset, v);
      }
      out.col(k) = acc;
    } else {
      out.col(k) = Y.submat(lo + s, v, hi + s, v);
    }
  }
  return out;
}

// QR of X; false if a column is (nearly) a linear combination of the
// earlier ones, with the tolerance of R's qr() relative to its norm.
bool qr_full_rank(arma::mat& Q, arma::mat& R, const arma::mat& X) {
  if (X.n_cols > X.n_rows) return false;
  householder_qr(X, Q, R);
  for (arma::uword j = 0; j < X.n_cols; ++j) {
    const double norm = std::sqrt(dot(X.colptr(j), X.colptr(j), X.n_rows));
    if (!(std::abs(R(j, j)) > 1e-7 * norm)) return false;
  }
  return true;
}

// Long-run variance of a series with Bartlett weights (nw_meat.cpp).
double nw_var(const arma::vec& x, int L) {
  const arma::uword n = x.n_elem;
  double v = dot(x.memptr(), x.memptr(), n);
  const arma::uword lmax = std::min<arma::uword>(L, n > 0 ? n - 1 : 0);
  for (arma::uword l = 1; l <= lmax; ++l) {
    const double g = dot(x.memptr() + l, x.memptr(), n - l);
    v += 2.0 * (1.0 - static_cast<double>(l) / (L + 1.0)) * g;
  }
  return v;
}

// Variance of a target from its influence function psi; `m` regressors,
// `iid` the classical variance.
double target_var(const Group& G, const arma::vec& psi, double iid, int m,
                  int h) {
  const double n = psi.n_elem;
  switch (G.vcov) {
  case 0: return dot(psi.memptr(), psi.memptr(), psi.n_elem);
  case 1: return dot(psi.memptr(), psi.memptr(), psi.n_elem) * n / (n - m);
  case 2: return iid;
  default: return nw_var(psi, G.nw_lag < 0 ? h : G.nw_lag);
  }
}

// Size of each shock (shock_scale() in identify.R).
bool shock_scale(const Group& G, const arma::mat& Y, arma::vec& scale) {
  scale.ones(G.ns);
  if (G.scale == 1) {
    scale.fill(arma::stddev(Y.col(G.scale_var)));
  } else if (G.scale == 2) {
    arma::mat X = regressors(Y, G.sxvar, G.sxlag, G.s_lo, G.s_hi);
    arma::mat Q, R;
    if (!qr_full_rank(Q, R, X)) return false;
    const double n = X.n_rows;
    for (int s = 0; s < G.ns; ++s) {
      const int j = G.s_shock_col[s];
      scale[s] = std::abs(R(j, j)) / std::sqrt(n - j);
    }
  }
  return true;
}

// Shock matrix of Jorda (2005): lower Cholesky factor of the covariance of
// the residuals of the VAR in the ordered variables, column s divided by its
// diagonal element for a unit shock.
bool shock_matrix(const Group& G, const arma::mat& Y, arma::mat& d) {
  arma::mat X = regressors(Y, G.xvar, G.xlag, G.d_lo, G.d_hi);
  arma::mat Yo(X.n_rows, G.ord.n_elem);
  for (arma::uword i = 0; i < G.ord.n_elem; ++i) {
    Yo.col(i) = Y.submat(G.d_lo, G.ord[i], G.d_hi, G.ord[i]);
  }
  arma::mat Q, R;
  if (!qr_full_rank(Q, R, X)) return false;
  arma::mat res = residuals(Yo, Q, crossprod(Q, Yo), Q.n_cols);
  res.each_row() -= arma::mean(res, 0);
  arma::mat S = crossprod(res, res) / (res.n_rows - 1.0);
  arma::mat Lc;
  if (!chol_lower(S, Lc)) return false;
  d.set_size(G.ord.n_elem, G.ns);
  for (int s = 0; s < G.ns; ++s) {
    const int j = G.shock_ord[s];
    d.col(s) = Lc.col(j);
    if (G.scale == 0) d.col(s) /= Lc(j, j);
  }
  return true;
}

// Weights a_j = 1 + tr(Sigma_0^{-1} Sigma_j) of the bias correction from the
// controls W of the regression at h = 0 (bias_correct.R).
bool bias_weights(const arma::mat& W0, int H, arma::vec& a) {
  a.ones(H);
  if (W0.n_cols == 0) return true;
  const arma::uword n = W0.n_rows;
  arma::mat W = W0.each_row() - arma::mean(W0, 0);
  const arma::uword m = W.n_cols;
  arma::mat S0 = crossprod(W, W) / (n - 1.0);
  // tr(S0^{-1} Sj) = sum_{r,c} S0^{-1}[r, c] Sj[c, r], one inverse for all
  // horizons, with Sj[c, r] = sum_t w_{t,c} w_{t+j,r} / (pairs - 1).
  arma::mat S0i;
  if (!inv_spd(S0, S0i)) return false;
  for (int j = 1; j <= H; ++j) {
    const arma::uword pairs = j < static_cast<int>(n) ? n - j : 0;
    if (pairs < 2) continue;
    double tr = 0.0;
    for (arma::uword r = 0; r < m; ++r) {
      for (arma::uword c = 0; c < m; ++c) {
        tr += S0i(r, c) * dot(W.colptr(c), W.colptr(r) + j, pairs);
      }
    }
    a[j - 1] = 1.0 + tr / (pairs - 1.0);
  }
  return true;
}

// Corrected responses theta_BCC = M theta, with M = (I - L)^{-1} and
// L[h, h - j] = a_j / n_h (Herbst and Johannsen 2024, eq. 11). Cumulative
// responses are corrected in levels and cumulated again.
arma::vec bias_correct(const arma::vec& theta, const arma::vec& a,
                       const arma::vec& nobs, bool cumulative) {
  const arma::uword K = theta.n_elem;
  arma::vec level = theta;
  if (cumulative) {
    for (arma::uword h = K - 1; h >= 1; --h) level[h] -= theta[h - 1];
  }
  arma::vec out = level;
  for (arma::uword h = 1; h < K; ++h) {
    double s = 0.0;
    for (arma::uword j = 1; j <= h; ++j) s += a[j - 1] * out[h - j];
    out[h] = level[h] + s / nobs[h];
  }
  if (cumulative) out = arma::cumsum(out);
  return out;
}

// One replication of one group: estimates and standard errors of all
// targets, ordered by horizon, shock and outcome.
bool replicate(const Group& G, const arma::mat& Y, double* est, double* se,
               arma::uword stride) {
  const int ns = G.ns, nk = G.nk, H = G.H;
  const arma::uword nt = static_cast<arma::uword>((H + 1) * ns * nk);
  arma::vec e(nt), v(nt), nobs(H + 1);
  auto at = [&](int h, int s, int k) { return (h * ns + s) * nk + k; };

  arma::vec scale;
  if (!shock_scale(G, Y, scale)) return false;
  arma::mat d;
  if (G.type == 1 && !shock_matrix(G, Y, d)) return false;

  arma::mat X0; // regressors at h = 0 for the bias correction
  for (int h = 0; h <= H; ++h) {
    if (G.type == 1 && h == 0) {
      // The impact responses are the shock matrix, taken as known.
      for (int s = 0; s < ns; ++s) {
        for (int k = 0; k < nk; ++k) {
          e[at(0, s, k)] = d(G.out_ord[k], s);
          v[at(0, s, k)] = 0.0;
        }
      }
      continue;
    }
    const int lo = G.lo[h], hi = G.hi[h];
    arma::mat X = regressors(Y, G.xvar, G.xlag, lo, hi);
    arma::mat Yh = outcomes(G, Y, h, lo, hi);
    nobs[h] = X.n_rows;
    if (h == 0 && G.bias) X0 = X;
    arma::mat Q, R;
    if (!qr_full_rank(Q, R, X)) return false;
    arma::mat QtY = crossprod(Q, Yh);
    const double n = X.n_rows;

    if (G.type == 0) {
      // Coefficient of the shock in the regression on the columns up to
      // and including it (fit_nested() in estimate.R). The shocks follow the
      // order of the columns, so each regression takes the residuals of the
      // one before and projects out only the columns it adds.
      arma::mat Uh = Yh;
      int done = 0;
      for (int s = 0; s < ns; ++s) {
        const int j = G.shock_col[s];
        const double Rjj = R(j, j);
        for (int k = 0; k < nk; ++k) {
          for (int c = done; c <= j; ++c) {
            axpy(-QtY(c, k), Q.colptr(c), Uh.colptr(k), Uh.n_rows);
          }
        }
        done = j + 1;
        arma::vec w = Q.col(j) / Rjj;
        for (int k = 0; k < nk; ++k) {
          const arma::uword i = at(h, s, k);
          if (h == 0 && G.out_col[k] >= 0 && G.out_col[k] <= j) {
            // Set by construction: the shock moves itself one for one and
            // not the variables ordered before it.
            e[i] = G.out_col[k] == j ? 1.0 : 0.0;
            v[i] = 0.0;
            continue;
          }
          e[i] = QtY(j, k) / Rjj;
          const double ssr = dot(Uh.colptr(k), Uh.colptr(k), Uh.n_rows);
          const double iid = ssr / (n - j - 1) / (Rjj * Rjj);
          v[i] = target_var(G, w % Uh.col(k), iid, j + 1, h);
        }
      }
    } else {
      // Coefficients on the first lags times the shock matrix.
      const arma::uword m = X.n_cols;
      arma::mat C(m, ns, arma::fill::zeros);
      for (arma::uword i = 0; i < G.lag1_col.n_elem; ++i) {
        C.row(G.lag1_col[i]) = d.row(i);
      }
      arma::mat coef = solve_upper(R, QtY);
      arma::mat Gw = mult(Q, solve_upper_t(R, C)); // Q R^{-T} C, n x ns
      arma::mat Uh = residuals(Yh, Q, QtY, m);
      arma::mat th = crossprod(C, coef);           // ns x nk
      for (int s = 0; s < ns; ++s) {
        const double gg = dot(Gw.colptr(s), Gw.colptr(s), Gw.n_rows);
        for (int k = 0; k < nk; ++k) {
          const arma::uword i = at(h, s, k);
          e[i] = th(s, k);
          const double ssr = dot(Uh.colptr(k), Uh.colptr(k), Uh.n_rows);
          v[i] = target_var(G, Gw.col(s) % Uh.col(k), gg * ssr / (n - m),
                            m, h);
        }
      }
    }
  }

  // Scale, then correct across horizons; the correction is linear.
  if (G.type == 0) {
    for (int h = 0; h <= H; ++h) {
      for (int s = 0; s < ns; ++s) {
        for (int k = 0; k < nk; ++k) {
          e[at(h, s, k)] *= scale[s];
          v[at(h, s, k)] *= scale[s] * scale[s];
        }
      }
    }
  }
  if (G.bias) {
    for (int s = 0; s < ns; ++s) {
      arma::vec a;
      if (!bias_weights(X0.cols(G.controls[s]), H, a)) return false;
      for (int k = 0; k < nk; ++k) {
        arma::vec theta(H + 1);
        for (int h = 0; h <= H; ++h) theta[h] = e[at(h, s, k)];
        theta = bias_correct(theta, a, nobs, G.transform == 2);
        for (int h = 0; h <= H; ++h) e[at(h, s, k)] = theta[h];
      }
    }
  }
  if (!e.is_finite() || !v.is_finite()) return false;
  for (arma::uword i = 0; i < nt; ++i) {
    est[i * stride] = e[i];
    se[i * stride] = std::sqrt(v[i]);
  }
  return true;
}

} // namespace

// Runs B replications for each group. `threads` = 1 runs in the calling
// thread; more start a pool of worker threads for the duration of the call.
// With keep_data, the bootstrap data of every replication are returned as
// well (for tests).
// [[Rcpp::export]]
Rcpp::List lp_boot_cpp(const Rcpp::List& groups, int B, int threads,
                       bool keep_data = false) {
  std::vector<Group> G;
  for (R_xlen_t i = 0; i < groups.size(); ++i) {
    G.push_back(read_group(groups[i]));
  }
  const std::size_t ng = G.size();
  std::vector<arma::mat> est(ng), se(ng);
  std::vector<arma::cube> data(ng);
  arma::umat ok(B, ng, arma::fill::zeros);
  for (std::size_t g = 0; g < ng; ++g) {
    const arma::uword nt = (G[g].H + 1) * G[g].ns * G[g].nk;
    est[g].set_size(B, nt);
    se[g].set_size(B, nt);
    est[g].fill(arma::datum::nan);
    se[g].fill(arma::datum::nan);
    if (keep_data) data[g].set_size(G[g].Z.n_rows, G[g].Z.n_cols, B);
  }

  // A replication that fails (rank-deficient regression, no Cholesky
  // factor) keeps its NA results and is flagged.
  auto one = [&](int b) {
    if (RcppThread::isInterrupted()) return;
    for (std::size_t g = 0; g < ng; ++g) {
      try {
        arma::mat Y = simulate(G[g], b);
        if (keep_data) data[g].slice(b) = Y;
        ok(b, g) = replicate(G[g], Y, est[g].colptr(0) + b,
                             se[g].colptr(0) + b, B);
      } catch (...) {
        ok(b, g) = 0;
      }
    }
  };
  if (threads <= 1) {
    for (int b = 0; b < B; ++b) {
      if (b % 100 == 0) Rcpp::checkUserInterrupt();
      one(b);
    }
  } else {
    RcppThread::ThreadPool pool(threads);
    pool.parallelFor(0, B, one);
    pool.wait();
    RcppThread::checkUserInterrupt();
  }

  Rcpp::List out(ng);
  for (std::size_t g = 0; g < ng; ++g) {
    Rcpp::List r = Rcpp::List::create(
      Rcpp::Named("est") = est[g],
      Rcpp::Named("se") = se[g],
      Rcpp::Named("ok") = Rcpp::LogicalVector(ok.col(g).begin(),
                                              ok.col(g).end()));
    if (keep_data) r["data"] = data[g];
    out[g] = r;
  }
  return out;
}
