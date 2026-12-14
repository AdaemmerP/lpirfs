// [[Rcpp::depends(RcppEigen)]]
#include <RcppEigen.h>
#include <vector>

// Trend of the Hodrick-Prescott filter: solves (I + lambda D'D) trend = y,
// where D is the (n - 2) x n second-difference matrix. The system matrix is
// symmetric positive definite with five bands, so a sparse Cholesky
// factorisation solves it in O(n).
// [[Rcpp::export]]
Eigen::VectorXd hp_trend_cpp(const Eigen::Map<Eigen::VectorXd> y, double lambda) {
  const int n = y.size();
  const double d[3] = {1.0, -2.0, 1.0};

  typedef Eigen::Triplet<double> T;
  std::vector<T> triplets;
  triplets.reserve(n + 9 * (n - 2));

  for (int i = 0; i < n; ++i) {
    triplets.push_back(T(i, i, 1.0));
  }

  // Each row of D adds lambda * d d' to the 3 x 3 block starting at (k, k);
  // setFromTriplets() sums the overlapping entries.
  for (int k = 0; k < n - 2; ++k) {
    for (int a = 0; a < 3; ++a) {
      for (int b = 0; b < 3; ++b) {
        triplets.push_back(T(k + a, k + b, lambda * d[a] * d[b]));
      }
    }
  }

  Eigen::SparseMatrix<double> A(n, n);
  A.setFromTriplets(triplets.begin(), triplets.end());

  Eigen::SimplicialLLT<Eigen::SparseMatrix<double> > solver(A);
  if (solver.info() != Eigen::Success) {
    Rcpp::stop("Cholesky factorisation of the HP system matrix failed.");
  }
  return solver.solve(y);
}
