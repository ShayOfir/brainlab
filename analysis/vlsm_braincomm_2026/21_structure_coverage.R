# How much of each involved structure is covered by 'significant' voxels, per measure and per cluster (>= 10 voxels).
# Structures: S-MATT CST sectors (left), CRP-RSTx (left), XTRACT bundles (1 mm). Same atlases as 03_report.R.
# Coverage = significant voxels in the structure / structure voxels (whole structure, and the tested part within the
# analysed region, since voxels outside it could not be significant).
# Usage (Docker): Rscript 21_structure_coverage.R <output folder name> <tag>
suppressMessages({library(oro.nifti); library(ANTsR)})
a <- commandArgs(TRUE); out <- file.path('/shared/data/individuation', a[1]); TAG <- a[2]
A <- '/shared/Templates_Atlases'; rd <- function(f) readNIfTI(f, reorient = FALSE)
BEH <- c('II.FLEX.I', 'II.EXT.I', 'nMVF.FLEX.I', 'nMVF.EXT.I')
zf <- list.files(file.path(out, 'results'), 'zmap_img', recursive = TRUE, full.names = TRUE)
mask <- rd(sub('zmap_img', 'mask_img', zf[grepl('/II.FLEX.I/', zf)][1])) > 0
tracts <- c('M1', 'S1', 'PMd', 'PMv', 'SMA', 'preSMA')
S <- c(lapply(setNames(tracts, paste('CST', tracts)), function(t) rd(file.path(A, 'SMATTS_1mm', paste0('Left-', t, '-S-MATT.nii.gz'))) > 0),
       list(`CST (any sector)` = NULL, `CRP-RSTx` = rd(file.path(A, 'SMATTS_1mm', 'Left-CRP-RSTx.nii.gz')) > 0))
S[['CST (any sector)']] <- Reduce(`|`, S[paste('CST', tracts)])
xi <- rd(file.path(A, 'xtract_atlas_1mm.nii.gz')); lut <- read.csv(file.path(A, 'XTRACT_LUT.csv'), fileEncoding = 'UTF-8-BOM')
rows <- list()
for (b in BEH) {
  f <- zf[grepl(paste0('/', b, '/'), zf, fixed = TRUE)]; if (!length(f)) next
  z <- antsImageRead(f[1]); if (max(as.array(z)) <= 0) next
  cl <- as.array(labelClusters(z > 0, minClusterSize = 10, fullyConnected = TRUE))   # labels ordered by size
  ks <- sort(unique(cl[cl > 0])); if (!length(ks)) next
  sets <- c(list(`all main clusters` = which(cl > 0)), setNames(lapply(ks, function(k) which(cl == k)), paste('cluster', ks)))
  xl <- unique(xi[unlist(sets)]); xl <- xl[xl > 0]
  X <- setNames(lapply(xl, function(l) xi == l), lut$Label[match(xl, lut$index)])
  X <- X[names(X) != 'Corticospinal_Tract_L']                                          # CST described with S-MATT only
  for (sn in names(sets)) { v <- sets[[sn]]
    for (st in c(names(S), names(X))) { m <- if (st %in% names(S)) S[[st]] else X[[st]]; ov <- sum(m[v]); if (!ov) next
      rows[[length(rows) + 1]] <- data.frame(measure = b, clusters = sn, cluster_voxels = length(v),
        system = if (st %in% names(S)) (if (st == 'CRP-RSTx') 'CRP-RSTx' else 'S-MATT') else 'XTRACT', structure = st,
        structure_voxels = sum(m), structure_tested = sum(m & mask), overlap = ov,
        pct_structure = round(100 * ov / sum(m), 1), pct_tested = round(100 * ov / sum(m & mask), 1)) } }
}
r <- do.call(rbind, rows)
write.csv(r, file.path(out, paste0('structure_coverage_', TAG, '.csv')), row.names = FALSE)
print(r[r$clusters == 'all main clusters', ], row.names = FALSE)
