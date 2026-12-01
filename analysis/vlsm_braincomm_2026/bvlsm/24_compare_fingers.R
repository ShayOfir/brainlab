# Index vs another finger (e.g. middle): step-1 FWER(M = 41) voxel counts, Dice and overlap of the FWER maps per
# measure, cluster peaks (26-connected, >= 10 voxels, peak = max z, MNI mm), and the step-2 per-voxel table.
# Usage: Rscript 24_compare_fingers.R <index bvlsm folder> <other bvlsm folder> <output folder> [other finger label]
suppressMessages(library(RNifti))
a <- commandArgs(TRUE); DI <- a[1]; DO <- a[2]; O <- a[3]; LB <- if (length(a) >= 4) a[4] else 'middle'
dir.create(O, recursive = TRUE, showWarnings = FALSE)
nm <- c('II_FLEX', 'II_EXT', 'nMVF_FLEX', 'nMVF_EXT')
rd <- function(D, m) readNifti(file.path(D, 'maps', sprintf('z_%s_FWER_M41.nii.gz', m)))
clusters <- function(z, min = 10) {
  v <- which(z > 0); if (!length(v)) return(NULL)
  d <- dim(z); ijk <- arrayInd(v, d); key <- function(x) (x[, 3] - 1) * d[1] * d[2] + (x[, 2] - 1) * d[1] + x[, 1]
  id <- integer(length(v)); lab <- 0; off <- as.matrix(expand.grid(-1:1, -1:1, -1:1)); off <- off[rowSums(abs(off)) > 0, ]
  pos <- match(seq_len(prod(d)), v)  # voxel index -> position in v (NA = not in map)
  for (s in seq_along(v)) if (!id[s]) { lab <- lab + 1; q <- s; id[s] <- lab
    while (length(q)) { nb <- ijk[rep(q, each = 26), , drop = FALSE] + off[rep(1:26, length(q)), ]
      ok <- nb[, 1] >= 1 & nb[, 1] <= d[1] & nb[, 2] >= 1 & nb[, 2] <= d[2] & nb[, 3] >= 1 & nb[, 3] <= d[3]
      p <- unique(pos[key(nb[ok, , drop = FALSE])]); p <- p[!is.na(p) & !id[p]]; id[p] <- lab; q <- p } }
  X <- xform(z); r <- do.call(rbind, lapply(seq_len(lab), function(l) { s <- which(id == l); k <- s[which.max(z[v[s]])]
    mni <- round(X %*% c(ijk[k, ] - 1, 1))[1:3]
    data.frame(cluster = l, voxels = length(s), peak_z = round(z[v[k]], 2), peak_MNI = paste(mni, collapse = ', ')) }))
  r <- r[r$voxels >= min, ]; r <- r[order(-r$voxels), ]; if (nrow(r)) r$cluster <- seq_len(nrow(r)); r
}
cmp <- list(); pk <- list()
for (m in nm) {
  zi <- rd(DI, m); zo <- rd(DO, m); i <- zi > 0; o <- zo > 0
  cmp[[m]] <- data.frame(measure = m, index_vox = sum(i), other_vox = sum(o), both = sum(i & o),
    dice = if (sum(i) + sum(o)) round(2 * sum(i & o) / (sum(i) + sum(o)), 3) else NA,
    pct_other_in_index = if (sum(o)) round(100 * sum(i & o) / sum(o), 1) else NA,
    pct_index_in_other = if (sum(i)) round(100 * sum(i & o) / sum(i), 1) else NA)
  for (f in c('index', 'other')) { c1 <- clusters(if (f == 'index') zi else zo)
    if (!is.null(c1) && nrow(c1)) pk[[paste(m, f)]] <- cbind(measure = m, finger = if (f == 'index') 'index' else LB, c1) }
}
cmp <- do.call(rbind, cmp); pk <- do.call(rbind, pk); rownames(pk) <- NULL
# cross-measure Dice within each finger (II.FLEX vs nMVF.EXT, as reported for the index finger)
xm <- do.call(rbind, lapply(list(c(DI, 'index'), c(DO, LB)), function(x) { p <- rd(x[1], 'II_FLEX') > 0; q <- rd(x[1], 'nMVF_EXT') > 0
  data.frame(finger = x[2], II_FLEX = sum(p), nMVF_EXT = sum(q), both = sum(p & q),
             dice = if (sum(p) + sum(q)) round(2 * sum(p & q) / (sum(p) + sum(q)), 3) else NA,
             pct_force_in_II = if (sum(q)) round(100 * sum(p & q) / sum(q), 1) else NA) }))
st2 <- do.call(rbind, lapply(list(c(DI, 'index'), c(DO, LB)), function(x) {
  r <- rbind(read.csv(file.path(x[1], 'pairs_membership_counts_Q1.csv')), read.csv(file.path(x[1], 'pairs_membership_counts_Q2.csv')))
  cbind(finger = x[2], r[, c('question', 'vox_pdA_or_B_90', 'mean_shared', 'mean_A_only', 'mean_B_only', 'mean_null',
                             'shared_gt75', 'A_only_gt75', 'B_only_gt75')]) }))
print(cmp, row.names = FALSE); print(xm, row.names = FALSE); print(pk, row.names = FALSE); print(st2, row.names = FALSE)
write.csv(cmp, file.path(O, 'compare_fwer41_dice.csv'), row.names = FALSE)
write.csv(xm, file.path(O, 'compare_IIflex_Fext_overlap.csv'), row.names = FALSE)
write.csv(pk, file.path(O, 'compare_cluster_peaks.csv'), row.names = FALSE)
write.csv(st2, file.path(O, 'compare_step2.csv'), row.names = FALSE)
