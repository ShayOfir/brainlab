# Lays out the Bayesian FWER(M = 41) maps (19_multiplicity.R) in the folder structure 03_report.R expects,
# so the same cluster / tract / overlap report can be produced. Map values = z (= -qnorm(1 - pd)) of surviving patches.
suppressMessages(library(RNifti))
base <- 'C:/Scripts/Brain-Lab/Repo/brainlab/data/individuation'
a    <- commandArgs(TRUE)   # optional: <source folder name> <output folder name> [behavior.csv] (defaults: index finger)
src  <- file.path(base, if (length(a) >= 1) a[1] else 'vlsm_braincomm_2026_min10')
out  <- file.path(base, if (length(a) >= 2) a[2] else 'vlsm_braincomm_2026_min10_bayes')
mksrc <- file.path(base, 'vlsm_braincomm_2026_min10')   # analysed-region mask (lesions only, finger independent)
mk   <- list.files(file.path(mksrc, 'results'), 'mask_img.nii.gz', recursive = TRUE, full.names = TRUE)
mk   <- mk[grepl('/II.FLEX.I/BMfast_FWER=_none_', mk)][1]
map  <- c(II.FLEX.I = 'II_FLEX', II.EXT.I = 'II_EXT', nMVF.FLEX.I = 'nMVF_FLEX', nMVF.EXT.I = 'nMVF_EXT')
for (b in names(map)) {
  d <- file.path(out, 'results', 'bayes', b, 'BMfast_FWER=_none_p=_0.1%_v=_1'); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(src, 'bvlsm', 'maps', sprintf('z_%s_FWER_M41.nii.gz', map[[b]])), file.path(d, 'zmap_img.nii.gz'), overwrite = TRUE)
  file.copy(mk, file.path(d, 'mask_img.nii.gz'), overwrite = TRUE)
}
file.copy(file.path(mksrc, 'sessionInfo.txt'), out, overwrite = TRUE)
file.copy(if (length(a) >= 3) a[3] else file.path(src, 'behavior.csv'), file.path(out, 'behavior.csv'), overwrite = TRUE)
# (folder names keep the .I suffix that 03_report.R / 21_structure_coverage.R expect, also for other fingers)
cat('done\n')
