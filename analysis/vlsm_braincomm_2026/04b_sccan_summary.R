# Rebuild sccan/sccan_summary.csv from each run's lsm_info.rds (04_sccan.R used wrong field names).
# Usage: Rscript 04b_sccan_summary.R <sccan folder>
d0 <- commandArgs(TRUE)[1]
r <- do.call(rbind, lapply(list.dirs(d0, recursive = FALSE), function(d) {
  i <- readRDS(file.path(d, 'lsm_info.rds')); s <- strsplit(basename(d), '_')[[1]]
  g <- function(n) if (!is.null(i[[n]])) as.numeric(i[[n]]) else NA
  st <- file.path(d, 'stat_img.nii.gz'); v <- c(0, 0)
  if (file.exists(st)) { x <- RNifti::readNifti(st); v <- c(sum(x > 0), sum(x < 0)) }
  data.frame(behavior = s[1], lesion_size_correction = s[2], optimal_sparseness = round(g('optimalSparseness'), 3),
             CV_correlation = round(g('CVcorrelation.stat'), 3), CV_p = signif(g('CVcorrelation.pval'), 3),
             voxels_positive = v[1], voxels_negative = v[2]) }))
r <- r[order(r$behavior, r$lesion_size_correction == 'lesionsize'), ]
print(r, row.names = FALSE); write.csv(r, file.path(d0, 'sccan_summary.csv'), row.names = FALSE)
