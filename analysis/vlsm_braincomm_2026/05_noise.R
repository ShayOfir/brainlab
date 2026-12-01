# Measurement-noise simulation: does adding Gaussian noise to index-finger flexion individuation (II.FLEX.I)
# move / shrink its VLSM map enough to make it look "distinct" from the force map?
# Noise SD = 10 %, 50 %, 100 % of the patients' SD of II.FLEX.I. Same BMfast VLSM as the 10 % analysis.
# p < 0.005 is derived from the p < 0.01 map (z >= qnorm(0.995)); verified identical to a direct p = 0.005 run.
# Runs in shayofirgeva/brainlab with -v Repo/brainlab:/shared.
# Usage: Rscript 05_noise.R [run|summary|both]
source('/shared/code/brainlab.R')
suppressMessages(library(dplyr))
a    <- commandArgs(TRUE); step <- if (length(a)) a[1] else 'both'
base <- '/shared/data/individuation'
ref  <- file.path(base, 'vlsm_braincomm_2026_min10')
out  <- file.path(base, 'vlsm_braincomm_2026_min10_noise'); dir.create(out, showWarnings = FALSE)
LEV  <- c(10, 50, 100)
NM   <- paste0('II.FLEX.I.noise', LEV)

if (step %in% c('run', 'both')) {
  set.seed(20261120)
  b  <- read.csv(file.path(base, 'vlsm_braincomm_2026', 'behavior.csv'))
  s  <- sd(b$II.FLEX.I)
  for (i in seq_along(LEV)) b[[NM[i]]] <- b$II.FLEX.I + rnorm(nrow(b), 0, LEV[i] / 100 * s)
  write.csv(b, file.path(out, 'behavior_noise.csv'), row.names = FALSE)
  perform_LSM(behavior = file.path(out, 'behavior_noise.csv'), filter_cohort = list('pcode > 0'),
              folder = file.path(base, 'norm.lesions.1mm_flipped_left'),
              analysis_plan = data.frame(method = 'BMfast', multipleComparison = 'none', pThreshold = 0.01, nperm = 1000, v = 1),
              output_dir = file.path(out, 'results'), dv = NM, lesion_threshold = 0, minSubjectsPerVoxel = '10%')
}

if (step %in% c('summary', 'both')) {
  suppressMessages({library(ANTsR); library(oro.nifti)})
  zfile <- function(root, b) { f <- list.files(file.path(root, 'results'), 'zmap_img', recursive = TRUE, full.names = TRUE)
                               f[grepl(paste0('/', b, '/BMfast_FWER=_none_p=_1.0%'), f, fixed = TRUE)] }
  A  <- '/shared/Templates_Atlases/SMATTS_1mm'
  sm <- Reduce(`|`, lapply(c('M1', 'S1', 'PMd', 'PMv', 'SMA', 'preSMA'),
                           function(t) as.array(antsImageRead(file.path(A, paste0('Left-', t, '-S-MATT.nii.gz')))) > 0))
  pmd <- as.array(antsImageRead(file.path(A, 'Left-PMd-S-MATT.nii.gz'))) > 0
  rs  <- as.array(antsImageRead(file.path(A, 'Left-CRP-RSTx.nii.gz'))) > 0
  # voxels of clusters >= 10 (26-connected) with z >= zt
  sig <- function(f, zt) { z <- antsImageRead(f); m <- thresholdImage(z, zt, Inf)
                           l <- as.array(labelClusters(m, minClusterSize = 10, fullyConnected = TRUE)); list(v = which(l > 0), l = l, z = as.array(z)) }
  dice <- function(x, y) if (length(x) + length(y)) round(2 * length(intersect(x, y)) / (length(x) + length(y)), 3) else NA
  b  <- read.csv(file.path(out, 'behavior_noise.csv'))
  rows <- list(); cls <- list()
  for (p in c(0.01, 0.005)) {
    zt <- if (p == 0.01) 1e-6 else qnorm(0.995)   # p < .01 map: all non-zero voxels; p < .005 = z >= 2.5758 (verified identical to a direct run)
    II <- sig(zfile(ref, 'II.FLEX.I'), zt); MV <- sig(zfile(ref, 'nMVF.FLEX.I'), zt)
    for (n in c('II.FLEX.I', NM)) {
      S <- if (n == 'II.FLEX.I') II else sig(zfile(out, n), zt)
      rows[[length(rows) + 1]] <- data.frame(p = p, measure = n,
        noise_pct_SD = if (n == 'II.FLEX.I') 0 else as.numeric(sub('.*noise', '', n)),
        r_with_original = round(cor(b[[n]], b$II.FLEX.I), 3),
        voxels = length(S$v), clusters = length(setdiff(unique(as.vector(S$l)), 0)),
        dice_vs_original_II = dice(S$v, II$v), overlap_original_II = length(intersect(S$v, II$v)),
        dice_vs_force = dice(S$v, MV$v), overlap_force = length(intersect(S$v, MV$v)),
        pct_SMATT = if (length(S$v)) round(100 * mean(sm[S$v]), 1) else NA,
        pct_PMd = if (length(S$v)) round(100 * mean(pmd[S$v]), 1) else NA,
        pct_CRP_RSTx = if (length(S$v)) round(100 * mean(rs[S$v]), 1) else NA)
      for (k in setdiff(unique(as.vector(S$l)), 0)) {
        v <- which(S$l == k); pk <- arrayInd(v[which.max(S$z[v])], dim(S$l))
        img <- antsImageRead(zfile(ref, 'II.FLEX.I')); mm <- antsTransformIndexToPhysicalPoint(img, pk)
        cls[[length(cls) + 1]] <- data.frame(p = p, measure = n, voxels = length(v), peak_z = round(max(S$z[v]), 2),
          peak_MNI = paste(round(mm), collapse = ', '), SMATT = sum(sm[v]), PMd = sum(pmd[v]), CRP_RSTx = sum(rs[v]),
          in_original_II = length(intersect(v, II$v)), in_force = length(intersect(v, MV$v)))
      }
    }
  }
  write.csv(bind_rows(rows), file.path(out, 'noise_summary.csv'), row.names = FALSE)
  write.csv(bind_rows(cls), file.path(out, 'noise_clusters.csv'), row.names = FALSE)
  print(bind_rows(rows)); print(bind_rows(cls))
}
