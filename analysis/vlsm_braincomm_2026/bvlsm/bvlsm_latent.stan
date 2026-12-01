// bvlsm_latent: lesion -> latent factors -> index-finger measures, one fit per lesion patch.
//
// Measures m (index finger, patients only, lesions mirrored left):
//   1 nMVF.FLEX (log ratio)  2 nMVF.EXT (log ratio)  3 II.FLEX  4 II.EXT      each standardised over patients
// observed in two sessions s = 1, 2 -> up to 8 values per patient, j = (s - 1) * 4 + m.
//
// Structural model (per patient i, factor q = 1..Q):
//   eta[i, q] = - gamma[q] * L[i] + b_tlv[q] * tlv[i] + b_side[q] * side[i] + zeta[i, q]
//   zeta[i]   ~ MVN(0, Phi),  Phi = correlation matrix (latent residual variance fixed at 1 for identification)
//   gamma[q]  : lesion effect on factor q, in latent residual-SD units. POSITIVE gamma = lesion -> LOWER factor.
// Measurement model:
//   y[i, m, s] = nu[m] + lambda[m] * eta[i, fac[m]] + spec[i, m] + eps[i, m, s]
//   spec[i, m] ~ N(0, omega[m])   stable measure-specific true-score variance (shared by both sessions);
//                                 fixed at 0 for a factor's only indicator (not identifiable)
//   eps        ~ N(0, sigma[m])   session-to-session measurement error (identified by the two sessions)
// The factor structure is DATA (fac[m]), so the conjecture and its rivals are fitted with the same code:
//   H_conj : fac = (1, 2, 2, 2)  flexion strength vs everything else
//   H_one  : fac = (1, 1, 1, 1), Q = 1  one common factor ("shared")
//   H_SI   : fac = (1, 1, 2, 2)  strength vs individuation
//   H_dir  : fac = (1, 2, 1, 2)  flexion vs extension
// Latent variables are integrated out analytically: y[i] ~ MVN(mu_i, Sigma), Sigma = A Phi A' + specific + error.
// Missing values: each patient's observed entries are listed in obs_idx[i, 1:n_obs[i]].
functions {
  // implied 8 x 8 covariance of one patient's values: A Phi A' + measure-specific (both sessions) + session error
  matrix implied_cov(array[] int fac, array[] int jm, vector lambda, matrix Phi, vector omega, vector sigma) {
    int Q = rows(Phi);
    matrix[8, Q] A = rep_matrix(0, 8, Q);
    for (j in 1:8) A[j, fac[jm[j]]] = lambda[jm[j]];
    matrix[8, 8] S = quad_form_sym(Phi, A');
    for (j in 1:8) for (k in 1:8)
      if (jm[j] == jm[k]) S[j, k] += square(omega[jm[j]]) + (j == k ? square(sigma[jm[j]]) : 0);
    return S;
  }
}
data {
  int<lower=1> N;
  int<lower=1> Q;                              // number of factors
  array[4] int<lower=1, upper=Q> fac;          // factor of each measure
  matrix[N, 8] Y;                              // 8 = 4 measures x 2 sessions; missing cells hold any value
  array[N] int<lower=0, upper=8> n_obs;
  array[N, 8] int<lower=0, upper=8> obs_idx;   // padded with 0
  vector<lower=0, upper=1>[N] L;               // lesion indicator for this patch
  vector[N] tlv;                               // standardised
  vector[N] side;                              // -0.5 LHD, +0.5 RHD
  int<lower=0, upper=1> use_tlv;
  real<lower=0> prior_gamma_sd;                // e.g. 0.5
  int<lower=0, upper=1> skip_likelihood;
}
transformed data {
  array[4] int n_ind = rep_array(0, 4);        // indicators per factor
  for (m in 1:4) n_ind[fac[m]] += 1;
  vector[4] has_spec;                          // 1 if the measure can have a specific component
  for (m in 1:4) has_spec[m] = n_ind[fac[m]] > 1;
  array[8] int jm;                             // measure of position j
  for (j in 1:8) jm[j] = (j - 1) % 4 + 1;
}
parameters {
  vector[4] nu;
  vector<lower=0>[4] lambda;                   // positive: sign identification
  vector[Q] gamma;
  vector[Q] b_tlv;
  vector[Q] b_side;
  cholesky_factor_corr[Q] L_Phi;
  vector<lower=0>[4] omega_raw;
  vector<lower=0>[4] sigma;
}
transformed parameters {
  vector[4] omega = omega_raw .* has_spec;
}
model {
  nu ~ normal(0, 1);
  lambda ~ normal(0.7, 0.5);
  gamma ~ normal(0, prior_gamma_sd);
  b_tlv ~ normal(0, 0.5);
  b_side ~ normal(0, 0.5);
  L_Phi ~ lkj_corr_cholesky(2);
  omega_raw ~ normal(0, 0.5);
  sigma ~ normal(0, 0.5);
  if (!skip_likelihood) {
    matrix[Q, Q] Phi = multiply_lower_tri_self_transpose(L_Phi);
    matrix[8, 8] S = implied_cov(fac, jm, lambda, Phi, omega, sigma);
    for (i in 1:N) {
      if (n_obs[i] == 0) continue;
      vector[Q] eta_mean = -gamma * L[i] + use_tlv * b_tlv * tlv[i] + b_side * side[i];
      vector[8] mu = nu[jm] + lambda[jm] .* eta_mean[fac[jm]];
      array[n_obs[i]] int o = obs_idx[i, 1:n_obs[i]];
      Y[i, o]' ~ multi_normal(mu[o], S[o, o]);
    }
  }
}
generated quantities {
  matrix[Q, Q] Phi = multiply_lower_tri_self_transpose(L_Phi);   // latent (residual) correlations
  real delta = 0;                                                // gamma_1 - gamma_2 (Q >= 2)
  real phi12 = 1;                                                // factor 1-2 correlation (Q >= 2)
  if (Q >= 2) { delta = gamma[1] - gamma[2]; phi12 = Phi[1, 2]; }
  // lesion effect on each measure's true score, in measure SDs: lambda[m] * gamma[fac[m]]
  vector[4] beta_measure = lambda .* gamma[fac];
  // per-patient log likelihood (all of a patient's values jointly), for leave-one-patient-out LOO
  vector[N] log_lik = rep_vector(0, N);
  {
    matrix[8, 8] S = implied_cov(fac, jm, lambda, Phi, omega, sigma);
    for (i in 1:N) {
      if (n_obs[i] == 0) continue;
      vector[Q] eta_mean = -gamma * L[i] + use_tlv * b_tlv * tlv[i] + b_side * side[i];
      vector[8] mu = nu[jm] + lambda[jm] .* eta_mean[fac[jm]];
      array[n_obs[i]] int o = obs_idx[i, 1:n_obs[i]];
      log_lik[i] = multi_normal_lpdf(Y[i, o]' | mu[o], S[o, o]);
    }
  }
}
