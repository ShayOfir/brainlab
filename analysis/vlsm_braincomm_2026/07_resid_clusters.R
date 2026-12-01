# Cluster table (>= 10 voxels, 26-connectivity) for the residualised BMfast maps. MNI = (-x, -y, z) of ANTs LPS.
suppressMessages(library(ANTsR))
R <- '/shared/data/individuation/vlsm_braincomm_2026_min10_resid/results/pcode[gt]0'
rows <- list()
for (f in list.files(R, 'stat_img.nii.gz', recursive = TRUE, full.names = TRUE)) {
  s <- antsImageRead(f); if (max(abs(as.array(s))) == 0) next
  cl <- labelClusters(abs(s) > 0, minClusterSize = 1, fullyConnected = TRUE)
  A <- as.array(cl); S <- as.array(s)
  for (k in sort(unique(A[A > 0]))) { ix <- which(A == k); if (length(ix) < 10 && !grepl('FWERperm', f)) next
    pk <- ix[which.max(abs(S[ix]))]; ijk <- arrayInd(pk, dim(A))
    p <- antsTransformIndexToPhysicalPoint(s, matrix(ijk, 1))
    rows[[length(rows) + 1]] <- data.frame(map = sub(paste0(R, '/'), '', dirname(f)), voxels = length(ix),
      peak_stat = round(S[pk], 2), mni_x = -p[1], mni_y = -p[2], mni_z = p[3]) } }
d <- do.call(rbind, rows); d <- d[order(d$map, -d$voxels), ]
write.csv(d, '/shared/data/individuation/vlsm_braincomm_2026_min10_resid/resid_clusters.csv', row.names = FALSE)
print(d, row.names = FALSE)
