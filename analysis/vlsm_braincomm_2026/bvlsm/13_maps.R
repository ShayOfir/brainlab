# Voxel maps of the level-1 Bayesian VLSM: per patch z = posterior mean / posterior SD of each lesion effect
# (positive = lesion lowers the score), and pd = P(effect > 0). Written as NIfTI + a slice figure.
# Usage: Rscript 13_maps.R <bvlsm output folder> <MNI152_T1_1mm.nii.gz>
suppressMessages(library(RNifti))
a <- commandArgs(TRUE); out <- a[1]
l1 <- readRDS(file.path(out, 'level1.rds')); l1 <- l1[order(sapply(l1, `[[`, 'patch'))]
b  <- t(sapply(l1, `[[`, 'b')); sd <- t(sapply(l1, function(x) sqrt(diag(x$S)))); z <- b / sd
nm <- c('II_FLEX', 'II_EXT', 'nMVF_FLEX', 'nMVF_EXT')
P  <- readNifti(file.path(out, 'patch_img.nii.gz')); T1 <- readNifti(a[2])
# background T1 resampled (nearest neighbour, world coordinates) onto the lesion grid
ijk <- as.matrix(expand.grid(1:dim(P)[1], 1:dim(P)[2], 1:dim(P)[3])) - 1
w   <- cbind(ijk, 1) %*% t(xform(P)); t1i <- round(w %*% t(solve(xform(T1))))[, 1:3] + 1
ok  <- t1i[, 1] >= 1 & t1i[, 1] <= dim(T1)[1] & t1i[, 2] >= 1 & t1i[, 2] <= dim(T1)[2] & t1i[, 3] >= 1 & t1i[, 3] <= dim(T1)[3]
bgv <- numeric(nrow(ijk)); bgv[ok] <- T1[t1i[ok, , drop = FALSE]]; T1g <- array(bgv, dim(P)); rm(ijk, w, t1i, ok, bgv)
Z <- list()
for (k in 1:4) { m <- array(0, dim(P)); m[P > 0] <- z[P[P > 0], k]; Z[[k]] <- m
  writeNifti(asNifti(m, P), file.path(out, paste0('z_', nm[k], '.nii.gz')))
  pd <- array(0, dim(P)); pd[P > 0] <- pnorm(z[P[P > 0], k]); writeNifti(asNifti(pd, P), file.path(out, paste0('pd_', nm[k], '.nii.gz'))) }
# voxel counts at pd > .975 / .995 (deficit direction)
cnt <- sapply(Z, function(m) c(pd975 = sum(m > qnorm(.975)), pd995 = sum(m > qnorm(.995)), pd999 = sum(m > qnorm(.999))))
colnames(cnt) <- nm; print(cnt); write.csv(cnt, file.path(out, 'map_voxel_counts.csv'))
# figure: axial slices, voxels with pd > .975 coloured by z
xf <- xform(P); vz <- function(mm) round((mm - xf[3, 4]) / xf[3, 3]) + 1
zs <- c(-4, 6, 14, 22, 30, 38, 46, 54)
flipx <- xf[1, 1] < 0                                         # draw in neurological orientation (left on left)
pal <- colorRampPalette(c('#fde725', '#f98e09', '#bc3754', '#57106e'))(100)
png(file.path(out, 'bvlsm_maps.png'), 2400, 1500, res = 170)
par(mfrow = c(4, length(zs)), mar = c(0.2, 0.2, 1.2, 0.2), bg = 'black')
for (k in 1:4) for (s in zs) { i <- vz(s); bg <- T1g[, , i]; ov <- Z[[k]][, , i]
  if (flipx) { bg <- bg[nrow(bg):1, ]; ov <- ov[nrow(ov):1, ] }
  image(bg, col = gray.colors(100, 0, 1), axes = FALSE, asp = ncol(bg) / nrow(bg))
  ov[ov < qnorm(.975)] <- NA; ov <- pmin(ov, 4)
  image(ov, col = pal, zlim = c(qnorm(.975), 4), add = TRUE)
  title(sprintf('%s  z=%d', if (s == zs[1]) nm[k] else '', s), col.main = 'white', cex.main = .8) }
dev.off()
