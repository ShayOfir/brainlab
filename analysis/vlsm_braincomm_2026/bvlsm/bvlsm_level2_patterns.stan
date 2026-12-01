// bvlsm_level2_patterns: level 2 of the Bayesian VLSM as a 16-pattern mixture.
// Each patch is in one of 16 on/off patterns over the 4 measures
// (1 II.FLEX, 2 II.EXT, 3 nMVF.FLEX, 4 nMVF.EXT; positive effect = lesion lowers the score).
//   pattern c with indicator z[c] in {0,1}^4
//   beta[p] = z[c] .* theta[p],   theta[p] ~ MVN(m, Sigma),  m[k] >= delta   ("on" = meaningful deficit)
//   level-1 estimate: b[p] ~ MVN(beta[p], S[p])
//   => b[p] | c ~ MVN(z[c] .* m, D_c Sigma D_c + S[p]),   D_c = diag(z[c])
// pi[c] = brain-wide frequency of pattern c. w = per-patch likelihood weights (dependence correction, 17_weights.R).
// Per-patch pattern probabilities: compute_membership = 1 (run via generate_quantities on a subset of draws).
functions {
  real partial_ll(array[] int idx, int start, int end,
                  array[] vector b, array[] matrix S, vector w,
                  array[] vector mu_c, array[] matrix Sig_c, vector log_pi) {
    real lp = 0;
    int C = num_elements(log_pi);
    for (i in 1:size(idx)) {
      int p = idx[i];
      vector[C] lc;
      for (c in 1:C) lc[c] = log_pi[c] + multi_normal_lpdf(b[p] | mu_c[c], Sig_c[c] + S[p]);
      lp += w[p] * log_sum_exp(lc);
    }
    return lp;
  }
}
data {
  int<lower=1> P;
  array[P] vector[4] b;               // level-1 posterior means
  array[P] matrix[4, 4] S;            // level-1 posterior covariances (correlated estimation error)
  vector<lower=0>[P] w;               // likelihood weights
  real<lower=0> delta;                // minimum mean effect of an "on" measure (SD units)
  vector<lower=0>[16] alpha;          // Dirichlet prior on pattern frequencies
  int<lower=1> grainsize;
  int<lower=0, upper=1> compute_membership;
}
transformed data {
  array[16, 4] int Z;                 // pattern c-1 in binary: Z[c, k] = bit k
  array[P] int idx;
  array[4] int pw = {1, 2, 4, 8};
  for (c in 1:16) for (k in 1:4) Z[c, k] = ((c - 1) %/% pw[k]) % 2;
  for (p in 1:P) idx[p] = p;
}
parameters {
  simplex[16] pi;
  vector<lower=delta>[4] m;
  vector<lower=0>[4] tau;
  cholesky_factor_corr[4] L_Omega;
}
transformed parameters {
  array[16] vector[4] mu_c;
  array[16] matrix[4, 4] Sig_c;
  {
    matrix[4, 4] Sigma = multiply_lower_tri_self_transpose(diag_pre_multiply(tau, L_Omega));
    for (c in 1:16) {
      vector[4] zc;
      for (k in 1:4) zc[k] = Z[c, k];
      mu_c[c] = zc .* m;
      Sig_c[c] = diag_pre_multiply(zc, diag_post_multiply(Sigma, zc));   // off rows/cols = 0
    }
  }
}
model {
  pi ~ dirichlet(alpha);
  m ~ normal(0.5, 0.5);
  tau ~ normal(0, 0.5);
  L_Omega ~ lkj_corr_cholesky(2);
  target += reduce_sum(partial_ll, idx, grainsize, b, S, w, mu_c, Sig_c, log(pi));
}
generated quantities {
  real share_Fext_given_IIflex;
  real share_Fflex_given_IIflex;
  real share_Fext_given_IIext;
  real share_Fflex_given_IIext;
  real d_share_IIflex;                // conjecture: > 0
  real d_share_IIext;
  real p_null = pi[1];
  real p_IIflex = 0;
  real p_IIext = 0;
  real p_Fflex = 0;
  real p_Fext = 0;
  array[compute_membership ? P : 0] vector[8] memb;
  {
    real a13 = 0; real a14 = 0; real a23 = 0; real a24 = 0;
    for (c in 1:16) {
      if (Z[c, 1]) { p_IIflex += pi[c]; if (Z[c, 3]) a13 += pi[c]; if (Z[c, 4]) a14 += pi[c]; }
      if (Z[c, 2]) { p_IIext += pi[c]; if (Z[c, 3]) a23 += pi[c]; if (Z[c, 4]) a24 += pi[c]; }
      if (Z[c, 3]) p_Fflex += pi[c];
      if (Z[c, 4]) p_Fext += pi[c];
    }
    share_Fext_given_IIflex  = a14 / p_IIflex;
    share_Fflex_given_IIflex = a13 / p_IIflex;
    share_Fext_given_IIext   = a24 / p_IIext;
    share_Fflex_given_IIext  = a23 / p_IIext;
    d_share_IIflex = share_Fext_given_IIflex - share_Fflex_given_IIflex;
    d_share_IIext  = share_Fext_given_IIext  - share_Fflex_given_IIext;
  }
  if (compute_membership) {
    for (p in 1:P) {
      vector[16] lc;
      vector[16] r;
      for (c in 1:16) lc[c] = log(pi[c]) + multi_normal_lpdf(b[p] | mu_c[c], Sig_c[c] + S[p]);
      r = softmax(lc);
      memb[p] = rep_vector(0, 8);
      for (c in 1:16) {
        // 1-4 shared: IIF&Fflex, IIF&Fext, IIE&Fflex, IIE&Fext ; 5-8 distinct: IIF&!Fflex, IIF&!Fext, IIE&!Fflex, IIE&!Fext
        if (Z[c, 1] == 1 && Z[c, 3] == 1) memb[p][1] += r[c];
        if (Z[c, 1] == 1 && Z[c, 4] == 1) memb[p][2] += r[c];
        if (Z[c, 2] == 1 && Z[c, 3] == 1) memb[p][3] += r[c];
        if (Z[c, 2] == 1 && Z[c, 4] == 1) memb[p][4] += r[c];
        if (Z[c, 1] == 1 && Z[c, 3] == 0) memb[p][5] += r[c];
        if (Z[c, 1] == 1 && Z[c, 4] == 0) memb[p][6] += r[c];
        if (Z[c, 2] == 1 && Z[c, 3] == 0) memb[p][7] += r[c];
        if (Z[c, 2] == 1 && Z[c, 4] == 0) memb[p][8] += r[c];
      }
    }
  }
}
