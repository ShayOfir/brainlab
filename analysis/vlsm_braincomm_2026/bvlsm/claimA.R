# Claim A: is the behaviour of the index finger best described by two distinct latent factors,
# flexion strength vs everything else (the manuscript's conjecture), or by a rival structure?
# Model: bvlsm_latent.stan with no lesion term (L = 0). Patients only, two baseline sessions.
# Measures m: 1 log nMVF.FLEX, 2 log nMVF.EXT, 3 II.FLEX, 4 II.EXT  (index finger; each standardised).
# Usage: Rscript claimA.R <claude_analysis/data> <output folder>
suppressMessages({library(cmdstanr); library(loo); library(posterior)})
a   <- commandArgs(TRUE)
src <- a[1]; out <- a[2]; dir.create(out, showWarnings = FALSE, recursive = TRUE)
here <- dirname(normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value = TRUE))))

# ---- data: one row per patient, 8 columns = 4 measures x 2 sessions (phase 0, 1)
k  <- read.csv(file.path(src, 'pre_kinematics_2.4.26.csv'), fileEncoding = 'UTF-8-BOM')
k  <- k[k$group == 'stroke' & k$phase %in% c(0, 1), ]
m  <- read.csv(file.path(src, 'MVCData.csv'))
np <- m[m$Finger == 2 & m$Session == 4 & m$Paretic == 2, ]
npF <- setNames(abs(np$MVC[np$Direction == 1]), np$pcode[np$Direction == 1])
npE <- setNames(abs(np$MVC[np$Direction == 2]), np$pcode[np$Direction == 2])
FLOOR <- 0.1   # N; three sessions recorded ~0 N extension force (2.2e-16), log -> -36. Same 0.1 N limit as the manuscript's sensor check.
k$MVC.FLEX.I <- pmax(k$MVC.FLEX.I, FLOOR); k$MVC.EXT.I <- pmax(k$MVC.EXT.I, FLOOR)
cat('values floored:', sum(k$MVC.FLEX.I == FLOOR | k$MVC.EXT.I == FLOOR, na.rm = TRUE), '
')
k$m1 <- log(k$MVC.FLEX.I / npF[as.character(k$pcode)])
k$m2 <- log(k$MVC.EXT.I  / npE[as.character(k$pcode)])
k$m3 <- k$II.FLEX.I
k$m4 <- k$II.EXT.I
for (v in paste0('m', 1:4)) k[[v]] <- (k[[v]] - mean(k[[v]], na.rm = TRUE)) / sd(k[[v]], na.rm = TRUE)
P  <- sort(unique(k$pcode))
Y  <- t(sapply(P, function(p) unlist(lapply(0:1, function(s) {
        r <- k[k$pcode == p & k$phase == s, paste0('m', 1:4)]
        if (nrow(r) == 1) unlist(r) else rep(NA, 4) }))))
side <- sapply(P, function(p) ifelse(k$side[k$pcode == p][1] == 'R', 0.5, -0.5))
tl   <- read.csv(file.path(src, 'TLV.csv'))
tlv  <- as.vector(scale(log(tl$TLV_cc[match(P, tl$pcode)])))
stopifnot(!anyNA(tlv))
n_obs <- rowSums(!is.na(Y))
oi    <- t(apply(!is.na(Y), 1, function(r) { x <- which(r); c(x, rep(0, 8 - length(x))) }))
Y0 <- Y; Y0[is.na(Y0)] <- 0
cat('patients', length(P), '| missing values', sum(is.na(Y)), '| sides', table(side), '\n')
cat('test-retest r (session 1 vs 2):', round(sapply(1:4, function(j) cor(Y[, j], Y[, j + 4], use = 'pair')), 2), '\n')

# ---- structures (m: 1 nMVF.FLEX, 2 nMVF.EXT, 3 II.FLEX, 4 II.EXT)
H <- list(H_conj = c(1, 2, 2, 2),   # flexion strength vs the rest (conjecture)
          H_one  = c(1, 1, 1, 1),   # one common factor (shared)
          H_SI   = c(1, 1, 2, 2),   # strength vs individuation
          H_dir  = c(1, 2, 1, 2),   # flexion vs extension
          H_free = c(1, 2, 3, 4))   # four correlated true scores (saturated reference)
mod <- cmdstan_model(file.path(here, 'bvlsm_latent.stan'), quiet = TRUE)
fits <- list(); res <- list()
for (tv in 0:1) for (h in names(H)) {
  fac <- H[[h]]; Q <- max(fac)
  d <- list(N = length(P), Q = Q, fac = fac, Y = Y0, n_obs = n_obs, obs_idx = oi, L = rep(0, length(P)),
            tlv = tlv, side = side, use_tlv = tv, prior_gamma_sd = 0.5, skip_likelihood = 0)
  f <- mod$sample(d, chains = 4, parallel_chains = 4, iter_warmup = 1000, iter_sampling = 1000,
                  adapt_delta = 0.95, refresh = 0, show_messages = FALSE, seed = 20261121)
  key <- paste0(h, '_tlv', tv); fits[[key]] <- f
  ll  <- f$draws('log_lik', format = 'matrix')
  lo  <- loo(ll, r_eff = relative_eff(exp(ll), chain_id = rep(1:4, each = 1000)))
  ds  <- f$diagnostic_summary(quiet = TRUE)
  sm  <- f$summary(c('lambda', 'sigma', 'omega'))
  res[[key]] <- list(loo = lo, Phi = if (Q > 1) f$draws('Phi', format = 'matrix') else NULL,
                     diag = c(divergent = sum(ds$num_divergent), max_rhat = max(f$summary()$rhat, na.rm = TRUE),
                              min_ess = min(f$summary()$ess_bulk, na.rm = TRUE), pareto_k_gt_0.7 = sum(lo$diagnostics$pareto_k > 0.7)),
                     pars = sm)
  cat(key, ': elpd', round(lo$estimates['elpd_loo', 1], 1), '| divergent', sum(ds$num_divergent), '\n')
}

# ---- LOO comparison, per TLV setting
cmp <- list()
for (tv in 0:1) {
  ks <- paste0(names(H), '_tlv', tv)
  cc <- loo_compare(setNames(lapply(ks, function(x) res[[x]]$loo), ks))
  cmp[[tv + 1]] <- data.frame(model = rownames(cc), use_tlv = tv, elpd_loo = round(cc[, 'elpd_loo'], 1),
                              elpd_diff = round(cc[, 'elpd_diff'], 1), se_diff = round(cc[, 'se_diff'], 1))
  w <- loo_model_weights(setNames(lapply(ks, function(x) res[[x]]$loo), ks), method = 'stacking')
  cmp[[tv + 1]]$stacking_weight <- round(as.numeric(w[cmp[[tv + 1]]$model]), 3)
}
cmp <- do.call(rbind, cmp)

# ---- factor correlations
q <- function(x) c(median = median(x), lo = unname(quantile(x, .025)), hi = unname(quantile(x, .975)),
                   P_lt_0.9 = mean(x < 0.9), P_lt_0.8 = mean(x < 0.8))
rho <- do.call(rbind, lapply(names(res), function(key) {
  Ph <- res[[key]]$Phi; if (is.null(Ph)) return(NULL)
  Q <- round(sqrt(ncol(Ph)))
  do.call(rbind, lapply(which(upper.tri(diag(Q)), arr.ind = TRUE) |> split(seq_len(sum(upper.tri(diag(Q))))), function(ij) {
    v <- Ph[, sprintf('Phi[%d,%d]', ij[1], ij[2])]
    data.frame(model = key, pair = paste0('F', ij[1], '-F', ij[2]), t(round(q(v), 3))) })) }))
mn <- c('nMVF.FLEX', 'nMVF.EXT', 'II.FLEX', 'II.EXT')
rho$pair_measures <- ifelse(grepl('^H_free', rho$model),
  sapply(strsplit(gsub('F', '', rho$pair), '-'), function(x) paste(mn[as.integer(x)], collapse = ' ~ ')), rho$pair)
diag_tab <- do.call(rbind, lapply(names(res), function(key) data.frame(model = key, t(round(res[[key]]$diag, 3)))))

write.csv(cmp, file.path(out, 'claimA_loo.csv'), row.names = FALSE)
write.csv(rho, file.path(out, 'claimA_factor_correlations.csv'), row.names = FALSE)
write.csv(diag_tab, file.path(out, 'claimA_diagnostics.csv'), row.names = FALSE)
saveRDS(lapply(res, function(r) r[c('pars', 'diag')]), file.path(out, 'claimA_pars.rds'))
cat('\n### LOO\n'); print(cmp, row.names = FALSE)
cat('\n### factor correlations\n'); print(rho, row.names = FALSE)
cat('\n### diagnostics\n'); print(diag_tab, row.names = FALSE)
