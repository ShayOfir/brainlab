// bvlsm_level2: across-patch covariance of the TRUE lesion effects (second level of the Bayesian VLSM).
//
// Level 1 (bvlsm.stan, fitted per patch with a near-flat prior on beta) gives, for each patch p, the estimate
// b[p] (posterior mean of the 4 lesion effects) and its error covariance S[p] (posterior covariance).
// S[p] contains the correlated estimation error that comes from estimating all 4 effects in the same,
// behaviourally correlated patients.
//
//   b[p]    ~ MVN(beta[p], S[p])                   estimate = true effect + correlated estimation error
//   beta[p] ~ MVN(mu, Sigma),  Sigma = diag(tau) Omega diag(tau)
// integrated:  b[p] ~ MVN(mu, Sigma + S[p])
//
// Omega is the correlation, across the brain, of the true lesion-effect maps, with the estimation error removed.
// Outcomes: 1 II.FLEX, 2 II.EXT, 3 nMVF.FLEX, 4 nMVF.EXT (index finger).
// Weights w[p] (mean 1) allow a voxel-weighted fit (patches of many voxels count more); w = 1 weights patches equally.
data {
  int<lower=1> P;
  array[P] vector[4] b;
  array[P] matrix[4, 4] S;
  vector<lower=0>[P] w;
}
parameters {
  vector[4] mu;
  vector<lower=0>[4] tau;
  cholesky_factor_corr[4] L_Omega;
}
model {
  matrix[4, 4] Sigma = multiply_lower_tri_self_transpose(diag_pre_multiply(tau, L_Omega));
  mu ~ normal(0, 1);
  tau ~ normal(0, 0.5);
  L_Omega ~ lkj_corr_cholesky(2);
  for (p in 1:P) target += w[p] * multi_normal_lpdf(b[p] | mu, Sigma + S[p]);
}
generated quantities {
  corr_matrix[4] Omega = multiply_lower_tri_self_transpose(L_Omega);
  real r_IIflex_Fext  = Omega[1, 4];
  real r_IIflex_Fflex = Omega[1, 3];
  real r_IIext_Fext   = Omega[2, 4];
  real r_IIext_Fflex  = Omega[2, 3];
  real dr_IIflex = Omega[1, 4] - Omega[1, 3];       // conjecture: > 0 (individuation shares more with extension strength)
  real dr_IIext  = Omega[2, 4] - Omega[2, 3];
  real dr_avg    = (dr_IIflex + dr_IIext) / 2;
  real r_II      = Omega[1, 2];                     // flexion vs extension individuation maps
  real r_F       = Omega[3, 4];                     // flexion vs extension strength maps
}
