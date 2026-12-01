# Multivariate lesion mapping with SCCAN (LESYMAP::lesymap, method = 'sccan').
# Same lesions, behaviour and voxel inclusion as the VLSM. Runs in shayofirgeva/brainlab with -v Repo/brainlab:/shared.
# Usage: Rscript 04_sccan.R [minSubjectsPerVoxel] [output folder name]   (defaults: 10% vlsm_braincomm_2026_min10)
suppressMessages({library(LESYMAP); library(ANTsR)})
set.seed(20261118)
a    <- commandArgs(TRUE)
MINS <- if (length(a) >= 1) a[1] else '10%'
base <- '/shared/data/individuation'
out  <- file.path(base, if (length(a) >= 2) a[2] else 'vlsm_braincomm_2026_min10', 'sccan')
dir.create(out, recursive = TRUE, showWarnings = FALSE)
beh  <- read.csv(file.path(base, 'vlsm_braincomm_2026', 'behavior.csv'))
les  <- file.path(base, 'norm.lesions.1mm_flipped_left', paste0(beh$pcode, '.nii.gz'))
stopifnot(all(file.exists(les)))
# binarise at > 0, as brainlab does with lesion_threshold = 0 (mirrored lesions are interpolated)
les <- lapply(les, function(f) thresholdImage(antsImageRead(f), 1e-6, Inf))

BEH  <- c('II.FLEX.I', 'II.EXT.I', 'nMVF.FLEX.I', 'nMVF.EXT.I')
SIZE <- c(none = 'none', lesionsize = 'behavior')   # 'behavior': behaviour residualised on lesion volume
rows <- list()
for (b in BEH) for (s in names(SIZE)) {
  ok  <- !is.na(beh[[b]])
  dir <- file.path(out, paste0(b, '_', s))
  if (file.exists(file.path(dir, 'lsm_info.rds'))) next   # resume: skip runs that already finished
  t0  <- Sys.time()
  lsm <- lesymap(les[ok], beh[[b]][ok], method = 'sccan',
                 minSubjectPerVoxel = MINS,
                 correctByLesSize   = SIZE[[s]],
                 # SCCAN parameters (LESYMAP defaults, written out so they are recorded):
                 optimizeSparseness = TRUE,   # choose sparseness by cross-validation
                 validateSparseness = FALSE,  # (TRUE = skip the search and only validate a given sparseness)
                 pThreshold         = 0.05,   # map is returned only if the CV prediction is significant
                 directionalSCCAN   = TRUE,   # signed weights; NEGATIVE = lesion -> lower score (checked against the VLSM); summary: 04b_sccan_summary.R
                 robust             = 1,      # rank-transform lesion and behaviour data
                 sparseness.behav   = -0.99,  # single behavioural variable: keep it whole
                 nvecs              = 1,      # one lesion-behaviour component
                 cthresh            = 150,    # drop weight clusters < 150 voxels in each iteration
                 smooth             = 0.4,    # smoothing of the weight map during iterations
                 its                = 20,     # SCCAN iterations
                 mycoption          = 1,      # orthogonality option (irrelevant for nvecs = 1)
                 saveDir            = dir)
  ci <- lsm$callinfo
  w  <- as.array(lsm$stat.img)
  rows[[length(rows) + 1]] <- data.frame(
    behavior = b, lesion_size_correction = s, n = sum(ok),
    optimal_sparseness = if (!is.null(lsm$optimalSparseness)) lsm$optimalSparseness else NA,
    CV_correlation     = if (!is.null(lsm$CVcorrelation.stat)) lsm$CVcorrelation.stat else NA,
    CV_p               = if (!is.null(lsm$CVcorrelation.pval)) lsm$CVcorrelation.pval else NA,
    voxels_positive = sum(w > 0), voxels_negative = sum(w < 0),
    minutes = round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1))
  saveRDS(lsm[setdiff(names(lsm), c('stat.img', 'mask.img', 'zmap.img', 'pval.img'))], file.path(dir, 'lsm_info.rds'))
  print(rows[[length(rows)]])
  write.csv(do.call(rbind, rows), file.path(out, 'sccan_summary.csv'), row.names = FALSE)
}
writeLines(capture.output(sessionInfo()), file.path(out, 'sessionInfo.txt'))
