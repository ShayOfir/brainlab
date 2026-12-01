// bvlsm_mediation: lesion -> strength (flexion, extension) -> individuation (flexion, extension),
// one fit per lesion patch, index finger, ONE hemisphere group (LHD or RHD fitted separately).
//
// Per patient i, true (error-free) scores, each standardised over the patients of this hemisphere:
//   S = (S_F, S_E)  log normalised MVF, flexion and extension
//   I = (I_F, I_E)  individuation index, flexion and extension
//
// Structural model:
//   S_i = mu_S - beta_S * L_i + b_tlv_S * tlv_i + zeta_S,i          zeta_S ~ MVN(0, Psi_S)
//   I_i = mu_I - c      * L_i + B * (S_i - mu_S) + b_tlv_I * tlv_i + zeta_I,i     zeta_I ~ MVN(0, Psi_I)
//     beta_S[d] : lesion effect on strength in direction d            (POSITIVE = lesion -> weaker)
//     c[d]      : DIRECT lesion effect on individuation, not through strength (POSITIVE = lesion -> worse II)
//     B[d, e]   : effect of strength in direction e on individuation in direction d (2 x 2, all four paths)
//   Implied: indirect effect = B * beta_S;  total effect on individuation = c + B * beta_S
// Measurement model: each score is observed in two sessions with independent session error sigma[m]:
//   y[i, m, s] = true_m,i + eps,  eps ~ N(0, sigma[m])     m: 1 S_F, 2 S_E, 3 I_F, 4 I_E;  j = (s - 1) * 4 + m
// The true scores are integrated out analytically (everything is linear-Gaussian), so each patient
// contributes one 8-dimensional normal. Modelling the session error matters for mediation: an error-laden
// mediator under-estimates B and pushes indirect effect into the "direct" path.
//
// All lesion-effect priors are identical and independent (beta_S, c), so the prior favours neither
// "shared" nor "distinct". Contrasts are computed in generated quantities.
data {
  int<lower=1> N;
  matrix[N, 8] Y;                              // 4 measures x 2 sessions; missing cells hold any value
  array[N] int<lower=0, upper=8> n_obs;
  array[N, 8] int<lower=0, upper=8> obs_idx;   // padded with 0
  vector<lower=0, upper=1>[N] L;               // lesion indicator for this patch
  vector[N] tlv;                               // standardised (log) total lesion volume
  int<lower=0, upper=1> use_tlv;
  real<lower=0> prior_effect_sd;               // beta_S and c, e.g. 0.5
  real<lower=0> prior_B_sd;                    // strength -> individuation paths, e.g. 0.5
  int<lower=0, upper=1> skip_likelihood;
}
transformed data {
  array[8] int jm;
  for (j in 1:8) jm[j] = (j - 1) % 4 + 1;
}
parameters {
  vector[2] mu_S;
  vector[2] mu_I;
  vector[2] beta_S;
  vector[2] c;
  matrix[2, 2] B;
  vector[2] b_tlv_S;
  vector[2] b_tlv_I;
  vector<lower=0>[2] tau_S;                    // residual SD of true strength
  vector<lower=0>[2] tau_I;                    // residual SD of true individuation (given strength)
  cholesky_factor_corr[2] L_S;
  cholesky_factor_corr[2] L_I;
  vector<lower=0>[4] sigma;                    // session error per measure
}
transformed parameters {
  matrix[8, 8] Sigma;                          // implied covariance of one patient's 8 values
  {
    matrix[2, 2] Psi_S = multiply_lower_tri_self_transpose(diag_pre_multiply(tau_S, L_S));
    matrix[2, 2] Psi_I = multiply_lower_tri_self_transpose(diag_pre_multiply(tau_I, L_I));
    matrix[4, 4] T;                            // covariance of the true scores (S_F, S_E, I_F, I_E)
    T[1:2, 1:2] = Psi_S;
    T[3:4, 1:2] = B * Psi_S;
    T[1:2, 3:4] = (B * Psi_S)';
    T[3:4, 3:4] = quad_form_sym(Psi_S, B') + Psi_I;
    for (j in 1:8) for (k in 1:8)
      Sigma[j, k] = T[jm[j], jm[k]] + (j == k ? square(sigma[jm[j]]) : 0);
  }
}
model {
  mu_S ~ normal(0, 1);
  mu_I ~ normal(0, 1);
  beta_S ~ normal(0, prior_effect_sd);
  c ~ normal(0, prior_effect_sd);
  to_vector(B) ~ normal(0, prior_B_sd);
  b_tlv_S ~ normal(0, 0.5);
  b_tlv_I ~ normal(0, 0.5);
  tau_S ~ normal(0, 1);
  tau_I ~ normal(0, 1);
  L_S ~ lkj_corr_cholesky(2);
  L_I ~ lkj_corr_cholesky(2);
  sigma ~ normal(0, 0.5);
  if (!skip_likelihood) {
    for (i in 1:N) {
      if (n_obs[i] == 0) continue;
      vector[2] mS = mu_S - beta_S * L[i] + use_tlv * b_tlv_S * tlv[i];
      vector[2] mI = mu_I - c * L[i] + B * (mS - mu_S) + use_tlv * b_tlv_I * tlv[i];
      vector[4] m4 = append_row(mS, mI);
      array[n_obs[i]] int o = obs_idx[i, 1:n_obs[i]];
      Y[i, o]' ~ multi_normal(m4[jm[o]], Sigma[o, o]);
    }
  }
}
generated quantities {
  vector[2] indirect = B * beta_S;             // lesion -> strength -> individuation, per II direction
  vector[2] total_I = c + indirect;            // total lesion effect on individuation
  // shared vs distinct contrasts (all in SD units of the true scores)
  real d_strength   = beta_S[1] - beta_S[2];  // strength: flexion vs extension
  real d_indiv_tot  = total_I[1] - total_I[2];// individuation (total): flexion vs extension
  real d_indiv_dir  = c[1] - c[2];            // individuation (direct, beyond strength): flexion vs extension
  real d_flex_S_vs_I = beta_S[1] - total_I[1];// flexion: strength vs individuation
  real d_ext_S_vs_I  = beta_S[2] - total_I[2];// extension: strength vs individuation
  vector[2] prop_mediated = indirect ./ total_I; // unstable when total_I ~ 0; report with care
  vector[N] log_lik = rep_vector(0, N);
  for (i in 1:N) {
    if (n_obs[i] == 0) continue;
    vector[2] mS = mu_S - beta_S * L[i] + use_tlv * b_tlv_S * tlv[i];
    vector[2] mI = mu_I - c * L[i] + B * (mS - mu_S) + use_tlv * b_tlv_I * tlv[i];
    vector[4] m4 = append_row(mS, mI);
    array[n_obs[i]] int o = obs_idx[i, 1:n_obs[i]];
    log_lik[i] = multi_normal_lpdf(Y[i, o]' | m4[jm[o]], Sigma[o, o]);
  }
}
