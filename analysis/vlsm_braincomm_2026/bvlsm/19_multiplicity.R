# Multiplicity control for the level-1 Bayesian maps (patch level; voxel counts reported).
#   q = 1 - pd  (posterior probability the effect is NOT a deficit; ~ one-sided p under the near-flat prior)
#   BH-FDR 5 %         : Benjamini-Hochberg on q over all patches
#   Bayesian FDR 5 %   : Newton et al. 2004 - largest set (sorted by q) whose mean q <= 0.05
#   FWER (Bonferroni)  : q < 0.05 / M,  M = 5502 patches, and M = 41 (rank = effective number of independent patches)
suppressMessages(library(RNifti)); out <- commandArgs(TRUE)[1]
l1 <- readRDS(file.path(out, 'level1.rds')); l1 <- l1[order(sapply(l1, `[[`, 'patch'))]
pat <- read.csv(file.path(out, 'patches.csv'), colClasses = c(pattern = 'character'))
q <- 1 - t(sapply(l1, function(x) pnorm(x$b / sqrt(diag(x$S)))))
nm <- c('II_FLEX', 'II_EXT', 'nMVF_FLEX', 'nMVF_EXT'); P <- readNifti(file.path(out, 'patch_img.nii.gz')); v <- P > 0
res <- list()
for (k in 1:4) {
  qk <- q[, k]; o <- order(qk)
  bh <- p.adjust(qk, 'BH') < 0.05
  bf <- rep(FALSE, length(qk)); nb <- sum(cumsum(qk[o]) / seq_along(o) <= 0.05); if (nb) bf[o[seq_len(nb)]] <- TRUE
  sets <- list(min_q = NULL, BH_FDR05 = bh, Bayes_FDR05 = bf, FWER_M5502 = qk < 0.05 / 5502, FWER_M41 = qk < 0.05 / 41)
  res[[k]] <- data.frame(measure = nm[k], min_q = signif(min(qk), 2),
    BH_FDR05 = sum(pat$n_vox[bh]), Bayes_FDR05 = sum(pat$n_vox[bf]),
    FWER_M5502 = sum(pat$n_vox[qk < 0.05 / 5502]), FWER_M41 = sum(pat$n_vox[qk < 0.05 / 41]),
    patches_BH = sum(bh), patches_BayesFDR = sum(bf))
  for (s in c('BH_FDR05', 'Bayes_FDR05', 'FWER_M41')) { sel <- sets[[s]]; z <- -qnorm(qk); z[!sel] <- 0
    m <- array(0, dim(P)); m[v] <- z[P[v]]; writeNifti(asNifti(m, P), file.path(out, 'maps', sprintf('z_%s_%s.nii.gz', nm[k], s))) }
}
r <- do.call(rbind, res); print(r, row.names = FALSE); write.csv(r, file.path(out, 'multiplicity_counts.csv'), row.names = FALSE)
