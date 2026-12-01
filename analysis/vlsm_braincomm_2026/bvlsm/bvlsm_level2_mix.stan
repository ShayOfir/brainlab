// bvlsm_level2_mix: level 2 as a two-component mixture, so that the map correlations describe ACTIVE patches only.
//   null patch   (prob pi):    beta[p] = 0            ->  b[p] ~ MVN(0, S[p])
//   active patch (prob 1-pi):  beta[p] ~ MVN(mu, Sigma) ->  b[p] ~ MVN(mu, Sigma + S[p])
// Membership is learned from the data with each patch's own uncertainty, so no threshold is chosen by hand.
// Omega = correlation of the true lesion effects among active patches. Outcomes: 1 II.FLEX, 2 II.EXT, 3 nMVF.FLEX, 4 nMVF.EXT.
data {
  int<lower=1> P;
  array[P] vector[4] b;
  array[P] matrix[4, 4] S;
  vector<lower=0>[P] w;
}
transformed data { vector[4] zero = rep_vector(0, 4); }
parameters {
  real<lower=0.5, upper=1> pi_null;          // most patches are null: removes the label-switching mode
  vector[4] mu;
  vector<lower=0>[4] tau;
  cholesky_factor_corr[4] L_Omega;
}
model {
  matrix[4, 4] Sigma = multiply_lower_tri_self_transpose(diag_pre_multiply(tau, L_Omega));
  pi_null ~ beta(1, 1);                       // uniform on (0.5, 1)
  mu ~ normal(0, 1);
  tau ~ normal(0, 1);
  L_Omega ~ lkj_corr_cholesky(2);
  for (p in 1:P)
    target += w[p] * log_mix(pi_null, multi_normal_lpdf(b[p] | zero, S[p]), multi_normal_lpdf(b[p] | mu, Sigma + S[p]));
}
generated quantities {
  corr_matrix[4] Omega = multiply_lower_tri_self_transpose(L_Omega);
  real r_IIflex_Fext  = Omega[1, 4];
  real r_IIflex_Fflex = Omega[1, 3];
  real r_IIext_Fext   = Omega[2, 4];
  real r_IIext_Fflex  = Omega[2, 3];
  real dr_IIflex = Omega[1, 4] - Omega[1, 3];
  real dr_IIext  = Omega[2, 4] - Omega[2, 3];
  real dr_avg    = (dr_IIflex + dr_IIext) / 2;
  real r_II      = Omega[1, 2];
  real r_F       = Omega[3, 4];
  real p_active  = 1 - pi_null;
  // effect profile of ACTIVE patches (mean lesion effect, SD units; positive = lesion lowers the score)
  real d_Fext_Fflex   = mu[4] - mu[3];            // extension vs flexion strength
  real d_IIflex_Fflex = mu[1] - mu[3];
  real d_IIflex_Fext  = mu[1] - mu[4];
  real d_IIext_Fflex  = mu[2] - mu[3];
  real d_IIext_Fext   = mu[2] - mu[4];
  real d_IIflex_IIext = mu[1] - mu[2];
  real ratio_Fflex_Fext = mu[3] / mu[4];
}
