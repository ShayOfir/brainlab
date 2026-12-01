// bvlsm_level2_pairs: level 2 of the Bayesian VLSM for a PAIR of measures (A, B) as a 4-pattern mixture.
//   patterns c: 00 null, 10 A only, 01 B only, 11 shared
//   beta[p] = z[c] .* theta[p],  theta[p] ~ MVN(m, Sigma),  m >= delta  ("on" = meaningful deficit)
//   level-1 estimate (transformed): b[p] ~ MVN(beta[p], S[p])  =>  b[p] | c ~ MVN(z[c] .* m, D_c Sigma D_c + S[p])
// b and S are linear transforms of the 4-outcome level-1 results (A b, A S A'), done in R:
//   Q1: A = rows (II.FLEX, II.EXT);  Q2: A = (mean of II.FLEX, II.EXT ; mean of nMVF.FLEX, nMVF.EXT).
// w = per-patch likelihood weights (dependence correction, 17_weights.R). Positive effect = lesion lowers the score.
functions {
  real partial_ll(array[] int idx, int start, int end, array[] vector b, array[] matrix S, vector w,
                  array[] vector mu_c, array[] matrix Sig_c, vector log_pi) {
    real lp = 0;
    for (i in 1:size(idx)) {
      int p = idx[i];
      vector[4] lc;
      for (c in 1:4) lc[c] = log_pi[c] + multi_normal_lpdf(b[p] | mu_c[c], Sig_c[c] + S[p]);
      lp += w[p] * log_sum_exp(lc);
    }
    return lp;
  }
}
data {
  int<lower=1> P;
  array[P] vector[2] b;
  array[P] matrix[2, 2] S;
  vector<lower=0>[P] w;
  real<lower=0> delta;
  vector<lower=0>[4] alpha;
  int<lower=1> grainsize;
}
transformed data {
  array[4, 2] int Z = {{0, 0}, {1, 0}, {0, 1}, {1, 1}};
  array[P] int idx;
  for (p in 1:P) idx[p] = p;
}
parameters {
  simplex[4] pi;
  vector<lower=delta>[2] m;
  vector<lower=0>[2] tau;
  real<lower=-1, upper=1> rho;
}
transformed parameters {
  array[4] vector[2] mu_c;
  array[4] matrix[2, 2] Sig_c;
  {
    matrix[2, 2] Sigma = [[square(tau[1]), rho * tau[1] * tau[2]], [rho * tau[1] * tau[2], square(tau[2])]];
    for (c in 1:4) {
      vector[2] zc = [Z[c, 1], Z[c, 2]]';
      mu_c[c] = zc .* m;
      Sig_c[c] = diag_pre_multiply(zc, diag_post_multiply(Sigma, zc));
    }
  }
}
model {
  pi ~ dirichlet(alpha);
  m ~ normal(0.5, 0.5);
  tau ~ normal(0, 0.5);
  target += reduce_sum(partial_ll, idx, grainsize, b, S, w, mu_c, Sig_c, log(pi));
}
generated quantities {
  real p_null       = pi[1];
  real share_shared = pi[4] / (1 - pi[1]);       // among affected patches: both measures affected
  real share_A_only = pi[2] / (1 - pi[1]);
  real share_B_only = pi[3] / (1 - pi[1]);
  real P_B_given_A  = pi[4] / (pi[2] + pi[4]);   // of patches affecting A, share also affecting B
  real P_A_given_B  = pi[4] / (pi[3] + pi[4]);
  real d_A_B_only   = share_A_only - share_B_only;
}
