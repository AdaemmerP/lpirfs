// Replications of the wild cluster bootstrap-t with the null imposed
// (Cameron, Gelbach and Miller 2008), computed as in Roodman, Nielsen,
// MacKinnon and Webb (2019, Section 5 and Appendix A).
//
// For a test of beta = beta0 on one coefficient of a regression, the
// bootstrap estimate and the scores of the bootstrap clustered variance are
// linear in the cluster weights w and in beta0. R prepares, per regression,
// the cluster sums that do not depend on w (R/wild.R), so that
//   beta*_b - beta0 = n0 - beta0 n1,      n = lambda' w,
//   scores*_b       = K0 w - beta0 K1 w,  K w = lambda o w - LA (RU' w),
// and the bootstrap variance is c0 - 2 beta0 c1 + beta0^2 c2 with
// c0 = |K0 w|^2, c1 = (K0 w)'(K1 w) and c2 = |K1 w|^2. For each replication
// this code returns (n0, n1, c0, c1, c2); every beta0 then needs only these
// five numbers.
//
// R draws the weights. Each replication writes only its own rows and uses
// the same loops whatever the number of threads, so the results do not
// depend on it. The loops avoid BLAS for the reason given in lp_boot.cpp.

#define ARMA_WARN_LEVEL 0
#include <RcppArmadillo.h>
#include <RcppThread.h>
#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>

namespace {

// One regression: its clusters among all clusters, and the sums that do not
// depend on the weights, stored cluster by cluster (transposed) so that the
// loops over a block of replications read them contiguously. Several
// outcomes can share the regressors, and with them lambda1, LA and RU1.
struct Reg {
  arma::uvec idx;    // G_h cluster indices into the rows of the weights
  arma::uword G, r, k;
  arma::vec lam1;    // G_h
  arma::mat lam0;    // G_h x k
  arma::mat LAt;     // r x G_h
  arma::mat RUt;     // r (k + 1) x G_h: RU1 and RU0 of each outcome
};

Reg read_reg(const Rcpp::List& g) {
  Reg R;
  Rcpp::IntegerVector idx = g["idx"];
  R.idx = arma::conv_to<arma::uvec>::from(Rcpp::as<arma::ivec>(idx));
  R.lam1 = Rcpp::as<arma::vec>(g["lam1"]);
  R.lam0 = Rcpp::as<arma::mat>(g["lam0"]);
  arma::mat LA = Rcpp::as<arma::mat>(g["LA"]);
  arma::mat RU1 = Rcpp::as<arma::mat>(g["RU1"]);
  Rcpp::NumericVector ru0 = g["RU0"];
  Rcpp::IntegerVector d = ru0.attr("dim");
  arma::cube RU0(ru0.begin(), d[0], d[1], d[2]);
  R.G = LA.n_rows;
  R.r = LA.n_cols;
  R.k = R.lam0.n_cols;
  R.LAt = LA.t();
  R.RUt.set_size(R.r * (R.k + 1), R.G);
  R.RUt.rows(0, R.r - 1) = RU1.t();
  for (arma::uword o = 0; o < R.k; ++o) {
    R.RUt.rows(R.r * (o + 1), R.r * (o + 2) - 1) = RU0.slice(o).t();
  }
  return R;
}

// Replications are computed in blocks of this many, so that the innermost
// loops run over contiguous replications. The sums over clusters keep their
// order, so the results do not depend on the block or the thread.
constexpr arma::uword NB = 32;

// The five numbers of replications b0, ..., b0 + nb - 1 of one regression.
// K w = lambda o w - LA (RU' w): first T = RU' W for the block, then the
// scores of each cluster and their sums of squares and products.
void block_reg(const Reg& g, const unsigned char* w_all, arma::uword G_all,
               const std::vector<double>& val, arma::uword b0, arma::uword nb,
               arma::uword B, arma::cube& out) {
  const arma::uword G = g.G, r = g.r, k = g.k, R = r * (k + 1);
  std::vector<double> W(G * NB, 0.0), T(R * NB, 0.0);
  for (arma::uword i = 0; i < G; ++i) {
    for (arma::uword b = 0; b < nb; ++b) {
      W[i * NB + b] = val[w_all[(b0 + b) * G_all + g.idx[i]]];
    }
  }
  for (arma::uword i = 0; i < G; ++i) {
    const double* u = g.RUt.colptr(i);
    const double* w = &W[i * NB];
    for (arma::uword c = 0; c < R; ++c) {
      const double uc = u[c];
      double* t = &T[c * NB];
      for (arma::uword b = 0; b < NB; ++b) t[b] += uc * w[b];
    }
  }
  // n1, c2, and per outcome n0, c0, c1
  std::vector<double> n1(NB, 0.0), c2(NB, 0.0), n0(k * NB, 0.0),
    c0(k * NB, 0.0), c1(k * NB, 0.0), k1(NB), k0(NB);
  for (arma::uword i = 0; i < G; ++i) {
    const double* a = g.LAt.colptr(i);
    const double* w = &W[i * NB];
    const double l1 = g.lam1[i];
    for (arma::uword b = 0; b < NB; ++b) {
      n1[b] += l1 * w[b];
      k1[b] = l1 * w[b];
    }
    for (arma::uword c = 0; c < r; ++c) {
      const double ac = a[c];
      const double* t = &T[c * NB];
      for (arma::uword b = 0; b < NB; ++b) k1[b] -= ac * t[b];
    }
    for (arma::uword b = 0; b < NB; ++b) c2[b] += k1[b] * k1[b];
    for (arma::uword o = 0; o < k; ++o) {
      const double l0 = g.lam0(i, o);
      for (arma::uword b = 0; b < NB; ++b) {
        n0[o * NB + b] += l0 * w[b];
        k0[b] = l0 * w[b];
      }
      for (arma::uword c = 0; c < r; ++c) {
        const double ac = a[c];
        const double* t = &T[(r * (o + 1) + c) * NB];
        for (arma::uword b = 0; b < NB; ++b) k0[b] -= ac * t[b];
      }
      for (arma::uword b = 0; b < NB; ++b) {
        c0[o * NB + b] += k0[b] * k0[b];
        c1[o * NB + b] += k0[b] * k1[b];
      }
    }
  }
  for (arma::uword o = 0; o < k; ++o) {
    for (arma::uword b = 0; b < nb; ++b) {
      out(b0 + b, 0, o) = n0[o * NB + b];
      out(b0 + b, 1, o) = n1[b];
      out(b0 + b, 2, o) = c0[o * NB + b];
      out(b0 + b, 3, o) = c1[o * NB + b];
      out(b0 + b, 4, o) = c2[b];
    }
  }
}

// Bootstrap t statistic at beta0; a replication whose scores vanish has an
// infinite statistic with the sign of its numerator.
inline double tstar(const double* P, arma::uword B, arma::uword b,
                    double beta0) {
  const double num = P[b] - beta0 * P[B + b];
  const double var = P[2 * B + b] - 2.0 * beta0 * P[3 * B + b] +
    beta0 * beta0 * P[4 * B + b];
  if (var > 0.0) return num / std::sqrt(var);
  if (num == 0.0) return 0.0;
  return num > 0.0 ? std::numeric_limits<double>::infinity() :
    -std::numeric_limits<double>::infinity();
}

// Equal-tailed bootstrap p-value (Roodman et al. 2019, eqs. 18 and 19):
// 2 min(#{t* < t}, #{t* > t}) / B. Bootstrap statistics within a relative
// 1e-10 of t count as equal to it and on neither side, as the strict
// inequalities of boottest do; the replication with all weights one
// reproduces t up to rounding.
double pvalue(const arma::mat& P, double est, double se, double beta0) {
  const arma::uword B = P.n_rows;
  const double t = (est - beta0) / se;
  const double tol = 1e-10 * std::max(1.0, std::abs(t));
  arma::uword above = 0, below = 0;
  for (arma::uword b = 0; b < B; ++b) {
    const double ts = tstar(P.memptr(), B, b, beta0);
    if (ts > t + tol) ++above;
    else if (ts < t - tol) ++below;
  }
  return 2.0 * static_cast<double>(std::min(above, below)) / B;
}

} // namespace

// The five numbers of every replication for each regression and outcome:
// a list of B x 5 x k arrays.
// [[Rcpp::export]]
Rcpp::List wild_boot_cpp(const Rcpp::List& regs, const Rcpp::RawMatrix& W,
                         const Rcpp::NumericVector& values, int threads) {
  std::vector<Reg> R;
  for (R_xlen_t i = 0; i < regs.size(); ++i) R.push_back(read_reg(regs[i]));
  const arma::uword B = W.ncol(), G_all = W.nrow();
  const std::vector<double> val(values.begin(), values.end());
  const unsigned char* w_all = W.begin();
  std::vector<arma::cube> out(R.size());
  for (std::size_t j = 0; j < R.size(); ++j) {
    out[j].set_size(B, 5, R[j].k);
  }

  const arma::uword nblocks = (B + NB - 1) / NB;
  auto one = [&](int blk) {
    const arma::uword b0 = static_cast<arma::uword>(blk) * NB;
    const arma::uword nb = std::min(NB, B - b0);
    for (std::size_t j = 0; j < R.size(); ++j) {
      block_reg(R[j], w_all, G_all, val, b0, nb, B, out[j]);
    }
  };
  if (threads <= 1) {
    for (arma::uword blk = 0; blk < nblocks; ++blk) {
      if (blk % 8 == 0) Rcpp::checkUserInterrupt();
      one(static_cast<int>(blk));
    }
  } else {
    RcppThread::ThreadPool pool(threads);
    pool.parallelFor(0, static_cast<int>(nblocks), one);
    pool.wait();
    RcppThread::checkUserInterrupt();
  }

  Rcpp::List res(R.size());
  for (std::size_t j = 0; j < R.size(); ++j) res[j] = out[j];
  return res;
}

// Equal-tailed bootstrap p-values of beta = beta0 for the values in beta0,
// from the B x 5 replications P (variance pieces scaled like se^2).
// [[Rcpp::export]]
Rcpp::NumericVector wild_pvalue_cpp(const arma::mat& P, double est, double se,
                                    const Rcpp::NumericVector& beta0) {
  Rcpp::NumericVector p(beta0.size());
  for (R_xlen_t i = 0; i < beta0.size(); ++i) {
    p[i] = pvalue(P, est, se, beta0[i]);
  }
  return p;
}

// Confidence set at level 1 - alpha by inverting the test (Roodman et al.
// 2019, Section 3.5): the values beta0 whose p-value is at least alpha.
// From the estimate, steps of 1, 2, 4, ... standard errors find a rejected
// value on each side (none within 2^30 standard errors: the set is
// unbounded on that side); 64 evenly spaced values between them locate the
// outermost changes, which bisection refines. Returns the lower and upper
// end of the set and whether a rejected value lies between them.
// [[Rcpp::export]]
Rcpp::NumericVector wild_confint_cpp(const arma::mat& P, double est, double se,
                                     double alpha) {
  const double inf = std::numeric_limits<double>::infinity();
  auto accept = [&](double b0) { return pvalue(P, est, se, b0) >= alpha; };
  if (!accept(est)) {
    return Rcpp::NumericVector::create(NA_REAL, NA_REAL, 0.0);
  }
  double outer[2];
  bool bounded[2];
  for (int side = 0; side < 2; ++side) {
    const double sign = side == 0 ? -1.0 : 1.0;
    bounded[side] = false;
    outer[side] = sign * inf;
    for (int k = 0; k <= 30; ++k) {
      const double b0 = est + sign * std::ldexp(1.0, k) * se;
      if (!accept(b0)) {
        outer[side] = b0;
        bounded[side] = true;
        break;
      }
    }
  }
  // Grid between the rejected values, or out to 2^30 standard errors on an
  // unbounded side, with the estimate as one of its points.
  const double far = std::ldexp(1.0, 30) * se;
  const double lo = bounded[0] ? outer[0] : est - far;
  const double hi = bounded[1] ? outer[1] : est + far;
  const int n = 64;
  std::vector<double> x;
  for (int i = 0; i <= n; ++i) x.push_back(lo + (hi - lo) * i / n);
  x.push_back(est);
  std::sort(x.begin(), x.end());
  std::vector<bool> ok(x.size());
  for (std::size_t i = 0; i < x.size(); ++i) {
    if (x[i] == est) ok[i] = true;
    else if ((x[i] == lo && bounded[0]) || (x[i] == hi && bounded[1])) ok[i] = false;
    else ok[i] = accept(x[i]);
  }
  std::size_t first = x.size(), last = 0;
  for (std::size_t i = 0; i < x.size(); ++i) {
    if (ok[i]) {
      if (first == x.size()) first = i;
      last = i;
    }
  }
  bool gap = false;
  for (std::size_t i = first + 1; i < last; ++i) {
    if (!ok[i]) gap = true;
  }
  // Bisection between an accepted value a and a rejected value r.
  auto refine = [&](double a, double r) {
    for (int it = 0; it < 200; ++it) {
      const double m = 0.5 * (a + r);
      if (m == a || m == r) break;
      if (std::abs(r - a) <= 1e-12 * (std::abs(est) + se)) break;
      if (accept(m)) a = m; else r = m;
    }
    return 0.5 * (a + r);
  };
  const double low = first == 0 ? (bounded[0] ? x[0] : -inf) :
    refine(x[first], x[first - 1]);
  const double high = last == x.size() - 1 ? (bounded[1] ? x[last] : inf) :
    refine(x[last], x[last + 1]);
  return Rcpp::NumericVector::create(low, high, gap ? 1.0 : 0.0);
}
