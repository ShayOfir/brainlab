# Two 2-measure shared-vs-distinct mixtures (bvlsm_level2_pairs.stan) on the index-finger level-1 results.
#   Q1 'IIflex_vs_IIext'  : A = II.FLEX, B = II.EXT
#   Q2a 'IIflex_vs_Fext'  : A = II.FLEX, B = log nMVF.EXT
#   Q2b 'IIext_vs_Fext'   : A = II.EXT,  B = log nMVF.EXT
# Each question: weights as computed (sum ~12, main) and rescaled to sum 41 (rank; sensitivity).
# Per-patch pattern probabilities (main fit, 200 posterior draws) -> NIfTI maps maps/pair_<Q>_<pattern>.nii.gz
# (all tested voxels) + voxel counts where pd(A or B) > 0.9.
# Usage: Rscript 22_pairs.R <bvlsm folder> [Q1|Q2a|Q2b|Q2|both]   (Q2 = Q2a + Q2b; both = all three)
suppressMessages({library(cmdstanr); library(posterior); library(RNifti)})
a <- commandArgs(TRUE); out <- a[1]; which_q <- if (length(a) >= 2) a[2] else 'both'
here <- dirname(normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value = TRUE))))
l1 <- readRDS(file.path(out, 'level1.rds')); l1 <- l1[order(sapply(l1, `[[`, 'patch'))]
wt <- read.csv(file.path(out, 'patch_weights.csv')); stopifnot(identical(wt$patch, sapply(l1, `[[`, 'patch')))
mod <- cmdstan_model(file.path(here, 'bvlsm_level2_pairs.stan'), cpp_options = list(stan_threads = TRUE), quiet = TRUE)
Q <- list(Q1 = list(tag = 'IIflex_vs_IIext', A = rbind(c(1, 0, 0, 0), c(0, 1, 0, 0)), names = c('II.FLEX', 'II.EXT')),
          Q2a = list(tag = 'IIflex_vs_Fext', A = rbind(c(1, 0, 0, 0), c(0, 0, 0, 1)), names = c('II.FLEX', 'nMVF.EXT')),
          Q2b = list(tag = 'IIext_vs_Fext', A = rbind(c(0, 1, 0, 0), c(0, 0, 0, 1)), names = c('II.EXT', 'nMVF.EXT')))
# (nMVF.FLEX not paired: less impaired and ceiling-limited, no spatial signal)
if (which_q == 'Q2') Q <- Q[c('Q2a', 'Q2b')] else if (which_q != 'both') Q <- Q[which_q]
v <- c('p_null', 'share_shared', 'share_A_only', 'share_B_only', 'P_B_given_A', 'P_A_given_B', 'd_A_B_only', 'm', 'tau', 'rho', 'pi')
P <- readNifti(file.path(out, 'patch_img.nii.gz')); vv <- P > 0
dir.create(file.path(out, 'maps'), showWarnings = FALSE)
summ <- list(); cnts <- list()
for (q in Q) {
  B <- lapply(l1, function(x) as.vector(q$A %*% x$b)); S <- lapply(l1, function(x) q$A %*% x$S %*% t(q$A))
  fitw <- function(w, tag) {
    t0 <- Sys.time()
    f <- mod$sample(list(P = length(B), b = B, S = S, w = w, delta = 0.2, alpha = rep(1, 4), grainsize = 100),
                    chains = 4, parallel_chains = 4, threads_per_chain = 3, iter_warmup = 1000, iter_sampling = 1000,
                    refresh = 0, show_messages = FALSE, show_exceptions = FALSE, seed = 20261122, adapt_delta = 0.95,
                    init = function() list(pi = c(0.9, 0.03, 0.03, 0.04), m = c(0.6, 0.6), tau = c(0.2, 0.2), rho = 0))
    D <- as_draws_matrix(f$draws(v)); sm <- f$summary(v)
    s <- do.call(rbind, lapply(colnames(D), function(n) { x <- as.numeric(D[, n]); h <- quantile(x, c(.025, .975))
      data.frame(question = q$tag, A = q$names[1], B = q$names[2], weights = tag, quantity = n, median = round(median(x), 3),
                 lo95 = round(h[[1]], 3), hi95 = round(h[[2]], 3), pd = round(max(mean(x > 0), mean(x < 0)), 3)) }))
    s$rhat <- round(sm$rhat[match(s$quantity, sm$variable)], 3)
    s$divergent <- sum(f$diagnostic_summary(quiet = TRUE)$num_divergent)
    s$minutes <- round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)
    list(s = s, f = f)
  }
  r12 <- fitw(wt$w, 'sum12'); r41 <- fitw(wt$w * 41 / sum(wt$w), 'sum41')
  summ[[q$tag]] <- rbind(r12$s, r41$s); print(summ[[q$tag]][!grepl('^pi', summ[[q$tag]]$quantity), ], row.names = FALSE)
  # per-patch pattern probabilities (main fit), averaged over 200 draws
  D <- as_draws_matrix(r12$f$draws(c('pi', 'm', 'tau', 'rho'))); D <- D[round(seq(1, nrow(D), length.out = 200)), ]
  Z <- rbind(c(0, 0), c(1, 0), c(0, 1), c(1, 1)); np <- length(B); M <- matrix(0, np, 4)
  bm <- do.call(rbind, B); s11 <- sapply(S, `[`, 1, 1); s22 <- sapply(S, `[`, 2, 2); s12 <- sapply(S, `[`, 1, 2)
  for (d in seq_len(nrow(D))) {
    pi <- D[d, sprintf('pi[%d]', 1:4)]; m <- D[d, c('m[1]', 'm[2]')]; tau <- D[d, c('tau[1]', 'tau[2]')]; rho <- D[d, 'rho']
    L <- sapply(1:4, function(c) { z <- Z[c, ]
      v11 <- s11 + z[1] * tau[1]^2; v22 <- s22 + z[2] * tau[2]^2; v12 <- s12 + z[1] * z[2] * rho * tau[1] * tau[2]
      e1 <- bm[, 1] - z[1] * m[1]; e2 <- bm[, 2] - z[2] * m[2]; det <- v11 * v22 - v12^2
      log(pi[c]) - 0.5 * log(det) - 0.5 * (v22 * e1^2 - 2 * v12 * e1 * e2 + v11 * e2^2) / det })
    L <- L - apply(L, 1, max); E <- exp(L); M <- M + E / rowSums(E)
  }
  M <- M / nrow(D); colnames(M) <- c('null', 'A_only', 'B_only', 'shared')
  saveRDS(M, file.path(out, sprintf('pairs_membership_%s.rds', q$tag)))
  pd <- pnorm(bm / sqrt(cbind(s11, s22))); sel <- pd[, 1] > 0.9 | pd[, 2] > 0.9
  for (k in colnames(M)) { m <- array(0, dim(P)); m[vv] <- M[P[vv], k]
    writeNifti(asNifti(m, P), file.path(out, 'maps', sprintf('pair_%s_%s.nii.gz', q$tag, k))) }
  nv <- wt$n_vox
  cnts[[q$tag]] <- data.frame(question = q$tag, A = q$names[1], B = q$names[2],
    vox_pdA_or_B_90 = sum(nv[sel]),
    A_only_gt75 = sum(nv[sel & M[, 'A_only'] > .75]), B_only_gt75 = sum(nv[sel & M[, 'B_only'] > .75]),
    shared_gt75 = sum(nv[sel & M[, 'shared'] > .75]),
    A_only_gt90 = sum(nv[sel & M[, 'A_only'] > .9]), B_only_gt90 = sum(nv[sel & M[, 'B_only'] > .9]),
    shared_gt90 = sum(nv[sel & M[, 'shared'] > .9]),
    mean_A_only = round(weighted.mean(M[sel, 'A_only'], nv[sel]), 2), mean_B_only = round(weighted.mean(M[sel, 'B_only'], nv[sel]), 2),
    mean_shared = round(weighted.mean(M[sel, 'shared'], nv[sel]), 2), mean_null = round(weighted.mean(M[sel, 'null'], nv[sel]), 2))
  print(cnts[[q$tag]], row.names = FALSE)
}
write.csv(do.call(rbind, summ), file.path(out, sprintf('pairs_summary_%s.csv', which_q)), row.names = FALSE)
write.csv(do.call(rbind, cnts), file.path(out, sprintf('pairs_membership_counts_%s.csv', which_q)), row.names = FALSE)
