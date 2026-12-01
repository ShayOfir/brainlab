# Option B: 16-pattern mixture at level 2 (bvlsm_level2_patterns.stan).
# Usage: Rscript 18_patterns.R <bvlsm folder> <mode>
#   test : 500 random patches, weights scaled to sum 12 -> timing + convergence
#   full : all patches, two weight versions (w as computed, sum ~12; w rescaled to sum 41 = rank of the lesion matrix);
#          summary -> patterns_summary.csv; membership (50 draws/chain of the main fit) -> maps/pb_*.nii.gz
suppressMessages({library(cmdstanr); library(posterior)})
a <- commandArgs(TRUE); out <- a[1]; mode <- a[2]
here <- dirname(normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value = TRUE))))
l1 <- readRDS(file.path(out, 'level1.rds')); l1 <- l1[order(sapply(l1, `[[`, 'patch'))]
wt <- read.csv(file.path(out, 'patch_weights.csv')); stopifnot(identical(wt$patch, sapply(l1, `[[`, 'patch')))
mod <- cmdstan_model(file.path(here, 'bvlsm_level2_patterns.stan'), cpp_options = list(stan_threads = TRUE), quiet = TRUE)
mk <- function(idx, w, memb = 0) list(P = length(idx), b = lapply(l1[idx], `[[`, 'b'), S = lapply(l1[idx], `[[`, 'S'),
  w = w, delta = 0.2, alpha = rep(1, 16), grainsize = 50, compute_membership = memb)
v <- c('share_Fext_given_IIflex', 'share_Fflex_given_IIflex', 'd_share_IIflex', 'share_Fext_given_IIext', 'share_Fflex_given_IIext',
       'd_share_IIext', 'p_null', 'p_IIflex', 'p_IIext', 'p_Fflex', 'p_Fext', 'm', 'tau', 'pi')
fit <- function(d, tag, it = 1000) {
  t0 <- Sys.time()
  f <- mod$sample(d, chains = 4, parallel_chains = 4, threads_per_chain = 3, iter_warmup = it, iter_sampling = it,
                  refresh = 0, show_messages = FALSE, show_exceptions = FALSE, seed = 20261122, adapt_delta = 0.95,
                  init = function() list(pi = c(0.85, rep(0.01, 15)), m = rep(0.6, 4), tau = rep(0.2, 4)))
  mins <- as.numeric(difftime(Sys.time(), t0, units = 'mins'))
  D <- as_draws_matrix(f$draws(v)); sm <- f$summary(v)
  s <- do.call(rbind, lapply(colnames(D), function(n) { x <- as.numeric(D[, n]); h <- quantile(x, c(.025, .975))
    data.frame(fit = tag, quantity = n, median = round(median(x), 3), lo95 = round(h[[1]], 3), hi95 = round(h[[2]], 3),
               pd = round(max(mean(x > 0), mean(x < 0)), 3)) }))
  s$rhat <- round(sm$rhat[match(s$quantity, sm$variable)], 3)
  s$divergent <- sum(f$diagnostic_summary(quiet = TRUE)$num_divergent)
  s$P <- d$P; s$sum_w <- round(sum(d$w), 1); s$minutes <- round(mins, 1)
  list(s = s, f = f)
}
if (mode == 'test') {
  set.seed(1); idx <- sort(sample(length(l1), 500)); w <- wt$w[idx] * 12 / sum(wt$w[idx])
  r <- fit(mk(idx, w), 'test500', it = 500); print(r$s[!grepl('^pi', r$s$quantity), ], row.names = FALSE)
} else {
  idx <- seq_along(l1)
  r1 <- fit(mk(idx, wt$w), 'w_sum12')
  r2 <- fit(mk(idx, wt$w * 41 / sum(wt$w)), 'w_sum41')
  res <- rbind(r1$s, r2$s); write.csv(res, file.path(out, 'patterns_summary.csv'), row.names = FALSE)
  print(res[!grepl('^pi', res$quantity), ], row.names = FALSE)
  # per-patch membership from 50 draws per chain of the main fit (w not used in membership)
  dr <- r1$f$draws(); dr <- dr[round(seq(1, niterations(dr), length.out = 50)), , ]
  g <- mod$generate_quantities(dr, data = mk(idx, wt$w, 1), parallel_chains = 4, threads_per_chain = 3)
  M <- as_draws_matrix(g$draws('memb'))
  mm <- matrix(colMeans(M)[sprintf('memb[%d,%d]', rep(idx, 8), rep(1:8, each = length(idx)))], ncol = 8)
  saveRDS(mm, file.path(out, 'patterns_membership.rds'))
  suppressMessages(library(RNifti)); P <- readNifti(file.path(out, 'patch_img.nii.gz')); vv <- P > 0
  pd <- t(sapply(l1, function(x) pnorm(x$b / sqrt(diag(x$S)))))
  nm <- c('shared_IIFLEX_Fflex', 'shared_IIFLEX_Fext', 'shared_IIEXT_Fflex', 'shared_IIEXT_Fext',
          'distinct_IIFLEX_Fflex', 'distinct_IIFLEX_Fext', 'distinct_IIEXT_Fflex', 'distinct_IIEXT_Fext')
  iiq <- c(1, 1, 2, 2, 1, 1, 2, 2); cnt <- list()
  for (j in 1:8) { sel <- pd[, iiq[j]] > 0.9; val <- mm[, j]; val[!sel] <- 0
    m <- array(0, dim(P)); m[vv] <- val[P[vv]]
    writeNifti(asNifti(m, P), file.path(out, 'maps', paste0('pb_', nm[j], '.nii.gz')))
    cnt[[j]] <- data.frame(map = nm[j], vox_pd90 = sum(wt$n_vox[sel]), gt75 = sum(wt$n_vox[sel & mm[, j] > .75]),
      gt90 = sum(wt$n_vox[sel & mm[, j] > .9]), mean = round(weighted.mean(mm[sel, j], wt$n_vox[sel]), 2)) }
  cc <- do.call(rbind, cnt); print(cc, row.names = FALSE)
  write.csv(cc, file.path(out, 'patterns_membership_counts.csv'), row.names = FALSE)
}
