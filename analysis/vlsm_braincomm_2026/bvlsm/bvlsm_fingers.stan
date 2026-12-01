// bvlsm_fingers: Bayesian mass-univariate lesion-symptom mapping, one fit per lesion patch, all five fingers.
// A patch is a set of voxels lesioned in exactly the same patients; every voxel of a patch gets the patch's result.
//
// Long format, patients only (lesions mirrored to the left hemisphere). One row = patient i x finger f x outcome k,
// session-averaged; missing cells are simply absent. Outcomes k: 1 II.FLEX, 2 II.EXT, 3 nMVF.FLEX, 4 nMVF.EXT
// (each standardised over patients across fingers; nMVF as log ratio).
//
//   y[r] ~ normal(mu[r], sigma[k])
//   mu   = a[k, f]                                     finger x outcome mean
//        + b_side[k] * side[i]                          side main effect (-0.5 LHD, +0.5 RHD)
//        + use_tlv * b_tlv[k] * tlv[i]                  total lesion volume (optional)
//        + u[i, k]                                      patient deviation, correlated across the 4 outcomes (Omega)
//        - L[i] * beta[k, f, h[i]]                      lesion effect at this patch
//
//   beta[k, f, h] = beta_mu[k]                          typical-finger effect, pooled over sides
//                 + s_h * beta_side[k]                   side difference (s = -0.5 LHD, +0.5 RHD), optional
//                 + tau_f[k] * z_f[k, f]                 finger deviation (hierarchical, as in 3b set 1)
//   POSITIVE beta = lesion -> LOWER score.
//
// Side handling: use_side_int = 0 -> one beta for both sides (pooled);
//                use_side_int = 1 -> sides differ by beta_side ~ N(0, prior_side_sd). A large prior_side_sd
//                (e.g. 2) approximates fully separate side fits; a small one (e.g. 0.25) partially pools them.
// Priors on beta_mu are identical and independent across outcomes, so they favour neither "shared" nor "distinct".
// Contrasts: delta = C * beta_mu (typical finger, pooled sides); delta_side[h] = C * beta at side h, finger-typical.
data {
  int<lower=1> R;                          // rows
  int<lower=1> N;                          // patients
  int<lower=1> F;                          // fingers
  int<lower=1> K;                          // outcomes
  array[R] int<lower=1, upper=N> pat;
  array[R] int<lower=1, upper=F> fin;
  array[R] int<lower=1, upper=K> out;
  vector[R] y;
  vector<lower=0, upper=1>[N] L;           // lesion indicator for this patch, per patient
  vector[N] tlv;                           // standardised
  vector[N] side;                          // -0.5 LHD, +0.5 RHD
  int<lower=0, upper=1> use_tlv;
  int<lower=0, upper=1> use_side_int;
  int<lower=0> J;
  matrix[J, K] C;
  real<lower=0> prior_beta_sd;             // e.g. 0.5
  real<lower=0> prior_side_sd;             // e.g. 0.25 (partial pooling) or 2 (~separate)
  real<lower=0> prior_tau_sd;              // finger spread of beta, e.g. 0.25
  int<lower=0, upper=1> skip_likelihood;
}
transformed data {
  array[N] int h;                          // 1 LHD, 2 RHD
  for (i in 1:N) h[i] = side[i] > 0 ? 2 : 1;
}
parameters {
  matrix[K, F] a;
  vector[K] b_side;
  vector[K] b_tlv;
  vector[K] beta_mu;
  vector[K] beta_side;
  vector<lower=0>[K] tau_f;
  matrix[K, F] z_f;
  vector<lower=0>[K] sigma;                // finger-level residual SD
  vector<lower=0>[K] tau_u;                // patient SD
  cholesky_factor_corr[K] L_Omega;         // correlation of patient deviations across outcomes
  matrix[K, N] z_u;
}
transformed parameters {
  matrix[N, K] u = (diag_pre_multiply(tau_u, L_Omega) * z_u)';
}
model {
  to_vector(a) ~ normal(0, 1);
  b_side ~ normal(0, 0.5);
  b_tlv ~ normal(0, 0.5);
  beta_mu ~ normal(0, prior_beta_sd);
  beta_side ~ normal(0, prior_side_sd);
  tau_f ~ normal(0, prior_tau_sd);
  to_vector(z_f) ~ std_normal();
  sigma ~ exponential(1);
  tau_u ~ exponential(1);
  L_Omega ~ lkj_corr_cholesky(2);
  to_vector(z_u) ~ std_normal();
  if (!skip_likelihood) {
    vector[R] mu;
    for (r in 1:R) {
      int i = pat[r];
      int k = out[r];
      real b = beta_mu[k] + use_side_int * (h[i] == 2 ? 0.5 : -0.5) * beta_side[k] + tau_f[k] * z_f[k, fin[r]];
      mu[r] = a[k, fin[r]] + b_side[k] * side[i] + use_tlv * b_tlv[k] * tlv[i] + u[i, k] - L[i] * b;
    }
    y ~ normal(mu, sigma[out]);
  }
}
generated quantities {
  vector[J] delta = C * beta_mu;                                         // pooled sides, typical finger
  vector[J] delta_lhd = C * (beta_mu - use_side_int * 0.5 * beta_side);
  vector[J] delta_rhd = C * (beta_mu + use_side_int * 0.5 * beta_side);
  matrix[K, F] beta_finger = rep_matrix(beta_mu, F) + diag_pre_multiply(tau_f, z_f);
}
