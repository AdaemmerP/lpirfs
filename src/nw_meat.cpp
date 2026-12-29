#include <RcppArmadillo.h>
#include <algorithm>

// Bartlett-weighted long-run covariance of the rows of Psi (n x q), ordered
// in time (Newey and West 1987):
//
//   S = G_0 + sum_{l = 1}^{L} (1 - l / (L + 1)) (G_l + G_l'),
//   G_l = sum_t psi_t psi_{t-l}'.
//
// With influence functions as rows, S is the covariance matrix of the
// targets. Driscoll-Kraay applies the same sum to influence functions that
// are first summed per time period.
// [[Rcpp::export]]
arma::mat nw_meat(const arma::mat& Psi, int L) {
  if (L < 0) {
    Rcpp::stop("The bandwidth L must be non-negative.");
  }
  const arma::uword n = Psi.n_rows;
  arma::mat S = Psi.t() * Psi;
  const arma::uword lmax = std::min<arma::uword>(L, n > 0 ? n - 1 : 0);

  for (arma::uword l = 1; l <= lmax; ++l) {
    const double w = 1.0 - static_cast<double>(l) / (L + 1.0);
    const arma::mat G = Psi.rows(l, n - 1).t() * Psi.rows(0, n - 1 - l);
    S += w * (G + G.t());
  }
  return S;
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
  const arma::uword lmax = std::min<arma::uword>(L, n > 0 ? n - 1 : 0);
  arma::vec s(Psi.n_cols);
  for (arma::uword j = 0; j < Psi.n_cols; ++j) {
    // Armadillo's dot() calls BLAS ddot on the column in place.
    const arma::vec x(const_cast<double*>(Psi.colptr(j)), n, false, true);
    double v = arma::dot(x, x);
    for (arma::uword l = 1; l <= lmax; ++l) {
      const double g = arma::dot(x.subvec(l, n - 1), x.subvec(0, n - 1 - l));
      v += 2.0 * (1.0 - static_cast<double>(l) / (L + 1.0)) * g;
    }
    s[j] = v;
  }
  return s;
}

// Native routines are called through their registered symbols only, not by
// name.
// [[Rcpp::init]]
void lpirfs_force_symbols(DllInfo* dll) {
  R_forceSymbols(dll, TRUE);
}
