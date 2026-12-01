# Mixture version of 12_level2.R (bvlsm_level2_mix.stan): thinned (main) and all-patch fits; voxel-weighted fit dropped.
# Level 2 of the Bayesian VLSM: across-patch correlation of the TRUE lesion-effect maps (bvlsm_level2_mix.stan),
# from the level-1 patch estimates (11_level1.R). Outcomes: 1 II.FLEX, 2 II.EXT, 3 nMVF.FLEX, 4 nMVF.EXT.
# Three fits:
#   thinned     patches whose lesioned-patient sets overlap little (Jaccard < 0.5, greedy, largest patches first):
#               close to independent units -> honest uncertainty (MAIN)
#   all         every patch, equal weight (dependent patches -> intervals too narrow; for comparison)
#   all_vox     every patch, weighted by its voxel count (mean weight 1): the map in voxel space
# Usage: Rscript 12_level2.R <bvlsm output folder> [jaccard threshold]
suppressMessages({library(cmdstanr); library(posterior)})
a    <- commandArgs(TRUE); out <- a[1]; JT <- if (length(a) >= 2) as.numeric(a[2]) else 0.5
here <- dirname(normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value = TRUE))))
pat  <- read.csv(file.path(out, 'patches.csv'), colClasses = c(pattern = 'character'))
l1   <- readRDS(file.path(out, 'level1.rds'))
l1   <- l1[order(sapply(l1, `[[`, 'patch'))]
stopifnot(identical(sapply(l1, `[[`, 'patch'), pat$patch))

# ---- thinning: greedy, largest patches first, keep a patch only if its Jaccard overlap with every kept patch < JT
X   <- t(sapply(strsplit(pat$pattern, ''), as.integer))           # patches x patients
ord <- order(-pat$n_vox, -pat$n_les)
kept <- integer(0)
for (p in ord) {
  if (!length(kept)) { kept <- p; next }
  inter <- X[kept, , drop = FALSE] %*% X[p, ]
  uni   <- rowSums(X[kept, , drop = FALSE]) + sum(X[p, ]) - inter
  if (all(inter / uni < JT)) kept <- c(kept, p)
}
cat(sprintf('thinned set: %d of %d patches (Jaccard < %.2f), covering %d of %d voxels\n',
            length(kept), nrow(pat), JT, sum(pat$n_vox[kept]), sum(pat$n_vox)))

mod <- cmdstan_model(file.path(here, 'bvlsm_level2_mix.stan'), quiet = TRUE)
fit2 <- function(idx, w, tag) {
  d <- list(P = length(idx), b = lapply(l1[idx], `[[`, 'b'), S = lapply(l1[idx], function(x) x$S), w = w)
  f <- mod$sample(d, chains = 4, parallel_chains = 4, iter_warmup = 1000, iter_sampling = 2000, refresh = 0,
                  show_messages = FALSE, seed = 20261121, adapt_delta = 0.95,
                  init = function() list(pi_null = 0.95, mu = rep(0.5, 4), tau = rep(0.2, 4)))
  v <- c('r_IIflex_Fext', 'r_IIflex_Fflex', 'dr_IIflex', 'r_IIext_Fext', 'r_IIext_Fflex', 'dr_IIext', 'dr_avg', 'r_II', 'r_F', 'tau', 'mu', 'p_active', 'd_Fext_Fflex', 'd_IIflex_Fflex', 'd_IIflex_Fext', 'd_IIext_Fflex', 'd_IIext_Fext', 'd_IIflex_IIext', 'ratio_Fflex_Fext')
  D <- as_draws_matrix(f$draws(v))
  s <- do.call(rbind, lapply(colnames(D), function(n) { x <- as.numeric(D[, n]); h <- quantile(x, c(.025, .975))
         data.frame(fit = tag, quantity = n, median = median(x), lo95 = h[[1]], hi95 = h[[2]], pd = max(mean(x > 0), mean(x < 0))) }))
  dg <- f$diagnostic_summary(quiet = TRUE)
  s$max_rhat <- max(f$summary(v)$rhat); s$divergent <- sum(dg$num_divergent); s$P <- length(idx)
  s
}
res <- fit2(seq_len(nrow(pat)), rep(1, nrow(pat)), 'all')   # thinned set has ~1 active patch: uninformative (first run)
res[, 3:6] <- round(res[, 3:6], 3)
write.csv(res, file.path(out, 'level2_mix_summary.csv'), row.names = FALSE)
print(res, row.names = FALSE)
