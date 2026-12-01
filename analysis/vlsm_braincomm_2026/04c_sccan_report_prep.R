# Lays out the SCCAN deficit map (II.FLEX.I, no lesion-size correction) for the 03_report.R pipeline.
# SCCAN weights: NEGATIVE = lesion -> lower score. Map value = -weight where weight < 0, else 0 (so larger = stronger deficit weight).
# The other three measures had no SCCAN map (poor cross-validated prediction) -> empty maps.
suppressMessages(library(RNifti))
base <- 'C:/Scripts/Brain-Lab/Repo/brainlab/data/individuation'
src  <- file.path(base, 'vlsm_braincomm_2026_min10'); out <- file.path(base, 'vlsm_braincomm_2026_min10_sccan')
run  <- file.path(src, 'sccan', 'II.FLEX.I_none')
w    <- readNifti(file.path(run, 'stat_img.nii.gz')); dm <- w; dm[] <- ifelse(w < 0, -w, 0)
for (b in c('II.FLEX.I', 'II.EXT.I', 'nMVF.FLEX.I', 'nMVF.EXT.I')) {
  d <- file.path(out, 'results', 'sccan', b, 'BMfast_FWER=_none_p=_0.1%_v=_1'); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  z <- if (b == 'II.FLEX.I') dm else { e <- dm; e[] <- 0; e }
  writeNifti(z, file.path(d, 'zmap_img.nii.gz'))
  file.copy(file.path(run, 'mask_img.nii.gz'), file.path(d, 'mask_img.nii.gz'), overwrite = TRUE)
}
writeNifti(dm, file.path(out, 'sccan_II_FLEX_deficit_weights.nii.gz'))      # the map to show
file.copy(file.path(src, c('behavior.csv', 'sessionInfo.txt')), out, overwrite = TRUE)
cat('deficit voxels', sum(dm > 0), '| max weight', round(max(dm), 3), '\n')
