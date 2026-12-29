#include <RcppArmadillo.h>

// Bartlett-weighted long-run covariance of the rows of Psi (n x q), ordered
// in time (Newey and West 1987):
//
//   S = G_0 + sum_{l = 1}^{L} (1 - l / (L + 1)) (G_l + G_l'),
//   G_l = sum_t psi_t psi_{t-l}'.
//
// The Bartlett weight of lag l is the share of windows of L + 1 consecutive
// periods that contain both t and t - l. S is therefore the cross product
// of the sums over these windows,
//
//   S = 1 / (L + 1) sum_{i = 1}^{n + L} m_i m_i',
//   m_i = psi_{i-L} + ... + psi_i,  psi_t = 0 outside 1, ..., n,
//
// which needs one matrix product instead of one per lag and is positive
// semidefinite by construction. The sums are updated from one window to the
// next.
//
// Windows longer than the sample only add copies of the sum s over all rows:
// with G_l = 0 for l >= n, S for L > n follows from S for L = n as
//   S(L) = s s' - (n + 1) / (L + 1) (s s' - S(n)),
// so the work does not grow with the bandwidth.
//
// With influence functions as rows, S is the covariance matrix of the
// targets. Driscoll-Kraay applies the same sum to influence functions that
// are first summed per time period.
// [[Rcpp::export]]
arma::mat nw_meat(const arma::mat& Psi, int L) {
  if (L < 0) {
    Rcpp::stop("The bandwidth L must be non-negative.");
  }
  const arma::uword n = Psi.n_rows, width = L;
  if (L == 0 || n == 0) return Psi.t() * Psi;
  if (width > n) {
    const arma::rowvec s = arma::sum(Psi, 0);
    const arma::mat all = s.t() * s;
    return all - (n + 1.0) / (L + 1.0) * (all - nw_meat(Psi, n));
  }
  arma::mat M(n + width, Psi.n_cols);
  for (arma::uword j = 0; j < Psi.n_cols; ++j) {
    const double* x = Psi.colptr(j);
    double* m = M.colptr(j);
    double s = 0.0;
    for (arma::uword i = 0; i < n + width; ++i) {
      if (i < n) s += x[i];
      if (i > width) s -= x[i - width - 1];
      m[i] = s;
    }
  }
  return M.t() * M / (L + 1.0);
}

// Diagonal of nw_meat(Psi, L): the long-run variance of each column. Used
// for the standard errors under the null of significance bands, where only
// the variances of many columns are needed.
// [[Rcpp::export]]
arma::vec nw_diag(const arma::mat& Psi, int L) {
  if (L < 0) {
    Rcpp::stop("The bandwidth L must be non-negative.");
  }
  const arma::uword n = Psi.n_rows;
  const arma::uword width = std::min<arma::uword>(L, n);
  arma::vec v(Psi.n_cols);
  for (arma::uword j = 0; j < Psi.n_cols; ++j) {
    const double* x = Psi.colptr(j);
    double s = 0.0, sum2 = 0.0;
    for (arma::uword i = 0; i < n + width; ++i) {
      if (i < n) s += x[i];
      if (i > width) s -= x[i - width - 1];
      sum2 += s * s;
    }
    v[j] = sum2 / (width + 1.0);
    if (static_cast<arma::uword>(L) > n) {
      const double total = arma::accu(Psi.col(j));
      const double all = total * total;
      v[j] = all - (n + 1.0) / (L + 1.0) * (all - v[j]);
    }
  }
  return v;
}

// Native routines are called through their registered symbols only, not by
// name.
// [[Rcpp::init]]
void lpirfs_force_symbols(DllInfo* dll) {
  R_forceSymbols(dll, TRUE);
}
