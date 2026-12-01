// bvlsm: Bayesian mass-univariate lesion-symptom mapping, one fit per lesion patch.
// A patch is a set of voxels lesioned in exactly the same patients; every voxel of a patch gets the patch's result.
//
// Patients only (lesions mirrored to the left hemisphere). One row per patient, K outcomes modelled jointly:
//   k = 1 II.FLEX, 2 II.EXT, 3 nMVF.FLEX, 4 nMVF.EXT   (each standardised over patients; nMVF as log ratio)
//
//   Y[n] ~ multi_normal( a + b_tlv * tlv[n] + b_side * side[n] - beta * L[n],  diag(sigma) * Omega * diag(sigma) )
//
//   L[n]  = 1 if patient n is lesioned in this patch, else 0
//   beta  = lesion effect per outcome, in outcome SDs. POSITIVE beta = lesion -> LOWER score.
//   Omega = residual correlation between the outcomes within a patient. This is what lets the model judge
//           "shared vs distinct": the contrast beta[i] - beta[j] is estimated with the correct uncertainty,
//           given that the two outcomes are correlated in the same patients.
//
// The beta priors are identical and independent across outcomes, so the prior favours neither "shared"
// (beta equal) nor "distinct" (beta different). Contrasts delta = C * beta are returned in generated quantities.
// Missing outcome values (e.g. nMVF of the one patient without non-paretic strength) are estimated as parameters.
data {
  int<lower=1> N;                          // patients
  int<lower=1> K;                          // outcomes
  matrix[N, K] Y;                          // standardised outcomes; missing cells hold any value (overwritten)
  int<lower=0> N_mis;
  array[N_mis] int<lower=1, upper=N> mis_row;
  array[N_mis] int<lower=1, upper=K> mis_col;
  vector<lower=0, upper=1>[N] L;           // lesion indicator for this patch
  vector[N] tlv;                           // total lesion volume, standardised
  vector[N] side;                          // -0.5 LHD, +0.5 RHD
  int<lower=0> J;
  matrix[J, K] C;                          // contrast matrix (e.g. II.FLEX - II.EXT)
  real<lower=0> prior_beta_sd;             // e.g. 0.5 SD
  int<lower=0, upper=1> skip_likelihood;   // 1 = sample the prior
}
parameters {
  vector[K] a;
  vector[K] b_tlv;
  vector[K] b_side;
  vector[K] beta;
  vector<lower=0>[K] sigma;
  cholesky_factor_corr[K] L_Omega;
  vector[N_mis] y_mis;
}
model {
  a ~ normal(0, 1);
  b_tlv ~ normal(0, 0.5);
  b_side ~ normal(0, 0.5);
  beta ~ normal(0, prior_beta_sd);
  sigma ~ exponential(1);
  L_Omega ~ lkj_corr_cholesky(2);
  y_mis ~ normal(0, 3);                    // only matters when skip_likelihood = 1
  if (!skip_likelihood) {
    matrix[N, K] Yf = Y;
    for (m in 1:N_mis) Yf[mis_row[m], mis_col[m]] = y_mis[m];
    matrix[N, K] Mu = rep_matrix(a', N) + tlv * b_tlv' + side * b_side' - L * beta';
    matrix[K, K] L_Sigma = diag_pre_multiply(sigma, L_Omega);
    array[N] row_vector[K] y_rows;
    array[N] row_vector[K] mu_rows;
    for (n in 1:N) { y_rows[n] = Yf[n]; mu_rows[n] = Mu[n]; }
    y_rows ~ multi_normal_cholesky(mu_rows, L_Sigma);
  }
}
generated quantities {
  vector[J] delta = C * beta;
  corr_matrix[K] Omega = multiply_lower_tri_self_transpose(L_Omega);
}
