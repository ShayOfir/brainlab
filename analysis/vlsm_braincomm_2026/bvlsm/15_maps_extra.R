# Extra NIfTI maps from level 1: posterior mean effect (beta, SD units) and z maps thresholded at pd > 0.975.
suppressMessages(library(RNifti)); out <- commandArgs(TRUE)[1]
l1 <- readRDS(file.path(out, 'level1.rds')); l1 <- l1[order(sapply(l1, `[[`, 'patch'))]
b <- t(sapply(l1, `[[`, 'b')); z <- b / t(sapply(l1, function(x) sqrt(diag(x$S))))
P <- readNifti(file.path(out, 'patch_img.nii.gz')); v <- P > 0
nm <- c('II_FLEX', 'II_EXT', 'nMVF_FLEX', 'nMVF_EXT')
for (k in 1:4) { m <- array(0, dim(P)); m[v] <- b[P[v], k]; writeNifti(asNifti(m, P), file.path(out, paste0('beta_', nm[k], '.nii.gz')))
  m <- array(0, dim(P)); zz <- z[P[v], k]; m[v] <- ifelse(zz > qnorm(.975), zz, 0); writeNifti(asNifti(m, P), file.path(out, paste0('z_', nm[k], '_pd975.nii.gz'))) }
