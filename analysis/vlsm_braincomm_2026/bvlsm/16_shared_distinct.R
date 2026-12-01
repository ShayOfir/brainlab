# Option A: per-patch shared vs distinct probabilities from the level-1 posteriors (MVN approximation: mean b, cov S).
# For each patch with pd(II) > 0.9 and each strength measure F:
#   shared   = P(beta_II > d and beta_F > d)
#   distinct = P(beta_II > d and |beta_F| < d)
#   (rest = unresolved).  d = 0.2 SD (negligible-effect bound). Positive = lesion lowers the score.
# Writes NIfTI maps (maps/sd_<II>_vs_<F>_{shared,distinct}.nii.gz) and a voxel-count table.
suppressMessages({library(RNifti); library(MASS)}); out <- commandArgs(TRUE)[1]; d <- 0.2; set.seed(1)
l1 <- readRDS(file.path(out, 'level1.rds')); l1 <- l1[order(sapply(l1, `[[`, 'patch'))]
pat <- read.csv(file.path(out, 'patches.csv'), colClasses = c(pattern = 'character'))
P <- readNifti(file.path(out, 'patch_img.nii.gz')); v <- P > 0
nm <- c('II_FLEX', 'II_EXT', 'nMVF_FLEX', 'nMVF_EXT'); res <- list()
pr <- t(sapply(l1, function(x) { D <- mvrnorm(4000, x$b, x$S)
  c(pdIIF = mean(D[, 1] > 0), pdIIE = mean(D[, 2] > 0),
    sh13 = mean(D[, 1] > d & D[, 3] > d), di13 = mean(D[, 1] > d & abs(D[, 3]) < d),
    sh14 = mean(D[, 1] > d & D[, 4] > d), di14 = mean(D[, 1] > d & abs(D[, 4]) < d),
    sh23 = mean(D[, 2] > d & D[, 3] > d), di23 = mean(D[, 2] > d & abs(D[, 3]) < d),
    sh24 = mean(D[, 2] > d & D[, 4] > d), di24 = mean(D[, 2] > d & abs(D[, 4]) < d)) }))
dir.create(file.path(out, 'maps'), showWarnings = FALSE)
for (i in 1:2) for (j in 3:4) { sel <- pr[, i] > 0.9
  for (t in c('sh', 'di')) { val <- pr[, paste0(t, i, j)]; val[!sel] <- 0
    m <- array(0, dim(P)); m[v] <- val[P[v]]
    writeNifti(asNifti(m, P), file.path(out, 'maps', sprintf('sd_%s_vs_%s_%s.nii.gz', nm[i], nm[j], c(sh = 'shared', di = 'distinct')[t]))) }
  vx <- pat$n_vox; s <- pr[sel, paste0('sh', i, j)]; q <- pr[sel, paste0('di', i, j)]; w <- vx[sel]
  res[[length(res) + 1]] <- data.frame(II = nm[i], strength = nm[j], voxels_pd90 = sum(w),
    shared_gt90 = sum(w[s > .9]), shared_gt75 = sum(w[s > .75]), distinct_gt90 = sum(w[q > .9]), distinct_gt75 = sum(w[q > .75]),
    mean_P_shared = round(weighted.mean(s, w), 2), mean_P_distinct = round(weighted.mean(q, w), 2)) }
r <- do.call(rbind, res); print(r, row.names = FALSE); write.csv(r, file.path(out, 'shared_distinct_counts.csv'), row.names = FALSE)
