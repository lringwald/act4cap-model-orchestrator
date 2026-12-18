// gamble_predictor.cpp -- posterior summaries of predicted shares/utilities over draws (codes/gamble_predictor.R)
//
// For each unit i (group g_i) and draw d: B_gd = pooled_d with the RE rows + re_dev_{g,d}; u = x_i' B_gd;
// optionally softmax. Returns the mean over draws and quantiles (R type 7) per unit x class, in row chunks
// so the units x classes x draws array never exists. Group index G+1 (1-based) = pooled (unseen groups).
// [[Rcpp::depends(RcppArmadillo)]]
#include <RcppArmadillo.h>
#include <algorithm>
using namespace Rcpp;

static inline double q_type7(std::vector<double> &v, double p) {
  const std::size_t n = v.size();
  const double h = (n - 1) * p;
  const std::size_t lo = (std::size_t) std::floor(h);
  std::nth_element(v.begin(), v.begin() + lo, v.end());
  const double xlo = v[lo];
  if (lo + 1 >= n) return xlo;
  const double xhi = *std::min_element(v.begin() + lo + 1, v.end());
  return xlo + (h - lo) * (xhi - xlo);
}

// [[Rcpp::export]]
List gp_draws_summary_cpp(const arma::mat &X, const IntegerVector &gi1, const arma::cube &pooled,
                          const NumericVector &re_dev_v, const IntegerVector &re_dim,
                          const IntegerVector &re_rows1, const IntegerVector &draws1,
                          const NumericVector &probs, bool softmax, int from1 = 0, int chunk = 2000) {
  const int n = X.n_rows, J = pooled.n_cols, R = re_dim[0], G = re_dim[2], Dall = re_dim[3];
  const int D = draws1.size(), Q = probs.size();
  if ((int) pooled.n_rows != (int) X.n_cols) stop("X columns and coefficients disagree");
  // re_dev is [R, J, G, Dall] column-major
  auto dev = [&](int r, int j, int g, int d) { return re_dev_v[r + R * (j + J * (g + G * d))]; };
  arma::mat mean(n, J, arma::fill::zeros);
  arma::cube qs(n, J, Q, arma::fill::zeros);
  // rows by group
  std::vector<std::vector<int>> rows(G + 1);
  for (int i = 0; i < n; ++i) {
    int g = gi1[i] - 1;
    if (g < 0 || g > G) stop("group index out of range");
    rows[g].push_back(i);
  }
  std::vector<double> buf(D);
  for (int g = 0; g <= G; ++g) {
    const std::vector<int> &rg = rows[g];
    for (std::size_t st = 0; st < rg.size(); st += chunk) {
      const int m = std::min<std::size_t>(chunk, rg.size() - st);
      arma::uvec idx(m);
      for (int a = 0; a < m; ++a) idx[a] = rg[st + a];
      const arma::mat Xc = X.rows(idx);
      arma::cube U(m, J, D);
      for (int dd = 0; dd < D; ++dd) {
        const int d = draws1[dd] - 1;
        if (d < 0 || d >= Dall) stop("draw index out of range");
        arma::mat B = pooled.slice(d);
        if (g < G) for (int r = 0; r < R; ++r) for (int j = 0; j < J; ++j) B(re_rows1[r] - 1, j) += dev(r, j, g, d);
        arma::mat u = Xc * B;
        if (!softmax && from1 > 0) {                 // rotate: utilities relative to the from-class
          const arma::vec uf = u.col(from1 - 1);
          u.each_col() -= uf;
        }
        if (softmax) {
          u.each_col() -= arma::max(u, 1);
          u = arma::exp(u);
          u.each_col() /= arma::sum(u, 1);
        }
        U.slice(dd) = u;
      }
      for (int a = 0; a < m; ++a) for (int j = 0; j < J; ++j) {
        double s = 0;
        for (int dd = 0; dd < D; ++dd) { buf[dd] = U(a, j, dd); s += buf[dd]; }
        mean(idx[a], j) = s / D;
        for (int q = 0; q < Q; ++q) qs(idx[a], j, q) = q_type7(buf, probs[q]);
      }
    }
  }
  return List::create(_["mean"] = mean, _["quantiles"] = qs);
}
