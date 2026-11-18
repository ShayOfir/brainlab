# Summarise every z-map produced by 02_vlsm.R: peaks, S-MATT / CRP-RST / BNA / XTRACT overlap,
# slice figures; renders report.html. Runs in the brainlab container (same mounts as 02).
suppressMessages({library(oro.nifti); library(dplyr)})
out <- '/shared/data/individuation/vlsm_braincomm_2026'
A   <- '/shared/Templates_Atlases'
rd  <- function(f) readNIfTI(f, reorient = FALSE)

zfiles <- list.files(file.path(out, 'results'), 'zmap', recursive = TRUE, full.names = TRUE)
tmpl   <- rd(file.path(A, 'spm152.nii.gz'))

# --- ROIs: left (lesioned, after flipping) S-MATT tracts + CRP-RST inclusive / exclusive
tracts <- c('M1', 'S1', 'PMd', 'PMv', 'SMA', 'preSMA')
roi <- lapply(setNames(tracts, tracts), function(t) rd(file.path(A, 'SMATTS_1mm', paste0('Left-', t, '-S-MATT.nii.gz'))) > 0)
smatt_any <- Reduce(`|`, roi)
crp <- rd(file.path(A, 'SMATTS_1mm', 'Left-CRP-RST.nii.gz')) > 0
xmm <- function(x) { i <- which(x > 0, arr.ind = TRUE); x@srow_x[1] * (mean(i[, 1]) - 1) + x@srow_x[4] }
roi[['CRP-RST (inclusive)']] <- crp
roi[['CRP-RSTx (exclusive, as in the ms)']] <- rd(file.path(A, 'SMATTS_1mm', 'Left-CRP-RSTx.nii.gz')) > 0
roi[['S-MATT (any tract)']] <- smatt_any

lab_atlas <- function(img, lut) list(img = rd(file.path(A, img)), lut = read.csv(file.path(A, lut), fileEncoding = 'UTF-8-BOM'))
BNA <- lab_atlas('BNA_atlas_1mm.nii.gz', 'BN_Atlas_246_LUT.csv')
XTR <- lab_atlas('xtract_atlas_1mm.nii.gz', 'XTRACT_LUT.csv')

mni <- function(ijk, img) { s <- rbind(img@srow_x, img@srow_y, img@srow_z); round(s %*% c(ijk - 1, 1)) }

parse_name <- function(f) {
  p <- strsplit(sub(paste0(out, '/results/'), '', f), '/')[[1]]
  a <- p[3]
  list(cohort = p[1], behavior = p[2], analysis = a,
       method = sub('_.*', '', a),
       correction = sub('.*FWER=_([^_]+)_.*', '\\1', a),
       p = sub('.*p=_([^_]+)_.*', '\\1', a), v = sub('.*v=_', '', a))
}

summ <- list(); ovl <- list(); labs <- list()
for (f in zfiles) {
  z <- rd(f); nm <- parse_name(f); dimok <- identical(dim(z)[1:3], dim(crp)[1:3])
  if (!dimok) stop('grid mismatch: ', f)
  sig <- z > 0
  if (xmm(rd(sub('zmap_img', 'mask_img', f))) > 0) stop('analysis mask is in the right hemisphere: ', f)
  nsig <- sum(sig)
  pk <- if (nsig) which(z == max(z), arr.ind = TRUE)[1, ] else NA
  summ[[f]] <- data.frame(nm, n_voxels = nsig, peak_z = if (nsig) round(max(z), 2) else NA,
                          peak_MNI = if (nsig) paste(mni(pk, z), collapse = ', ') else '')
  if (nsig) {
    ovl[[f]] <- bind_rows(lapply(names(roi), function(r) data.frame(nm[c('behavior', 'method', 'correction')], ROI = r,
      sig_voxels = sum(sig & roi[[r]]), pct_of_sig = round(100 * sum(sig & roi[[r]]) / nsig, 1),
      pct_of_ROI = round(100 * sum(sig & roi[[r]]) / sum(roi[[r]]), 1),
      max_z = if (any(sig & roi[[r]])) round(max(z[sig & roi[[r]]]), 2) else NA)))
    labs[[f]] <- bind_rows(lapply(c('BNA', 'XTRACT'), function(an) {
      at <- get(if (an == 'BNA') 'BNA' else 'XTR'); v <- at$img[sig]; v <- v[v > 0]
      if (!length(v)) return(NULL)
      tb <- sort(table(v), decreasing = TRUE)
      data.frame(nm[c('behavior', 'method', 'correction')], atlas = an,
                 label = at$lut$Label[match(as.integer(names(tb)), at$lut$index)], voxels = as.integer(tb))
    }))
  }
}
summ <- bind_rows(summ); ovl <- bind_rows(ovl); labs <- bind_rows(labs)
write.csv(summ, file.path(out, 'summary_maps.csv'), row.names = FALSE)
write.csv(ovl,  file.path(out, 'overlap_SMATT_CRPRST.csv'), row.names = FALSE)
write.csv(labs, file.path(out, 'overlap_BNA_XTRACT.csv'), row.names = FALSE)

# --- figures: axial montage of each non-empty z-map on the template, S-MATT/CRP-RST outlines
dir.create(file.path(out, 'figures'), showWarnings = FALSE)
rstx <- roi[['CRP-RSTx (exclusive, as in the ms)']]
figs <- character()
for (f in zfiles) {
  z <- rd(f); if (!any(z > 0)) next
  # every axial slice that holds significant voxels (max 9, evenly picked), always incl. the peak slice
  zs <- sort(unique(which(z > 0, arr.ind = TRUE)[, 3]))
  pk <- which(z == max(z), arr.ind = TRUE)[1, 3]
  slices <- if (length(zs) > 9) sort(unique(c(pk, zs[round(seq(1, length(zs), length.out = 8))]))) else zs
  nm <- parse_name(f); fn <- file.path(out, 'figures', gsub('[%=!()]', '', paste0(nm$behavior, '_', nm$analysis, '.png')))
  cat('figure:', fn, '\n')
  png(fn, width = 200 * length(slices), height = 260, res = 110); par(mfrow = c(1, length(slices)), mar = c(0, 0, 1.2, 0), bg = 'black')
  zr <- c(0, max(z))
  rad <- function(m) m[nrow(m):1, ]   # radiological: srow_x > 0, so reversing x puts patient left on image right
  for (s in slices) {
    image(rad(tmpl[, , s]), col = gray.colors(64, 0, 1), axes = FALSE, asp = dim(tmpl)[2] / dim(tmpl)[1])
    zz <- z[, , s]; zz[zz <= 0] <- NA
    image(rad(zz), col = hcl.colors(64, 'YlOrRd', rev = TRUE), zlim = zr, add = TRUE)
    contour(rad(smatt_any[, , s] * 1), levels = .5, add = TRUE, drawlabels = FALSE, col = 'cyan', lwd = .7)
    contour(rad(rstx[, , s] * 1), levels = .5, add = TRUE, drawlabels = FALSE, col = 'green', lwd = .7)
    text(c(.04, .96), .5, c('R', 'L'), col = 'white', cex = .9, font = 2)
    title(sprintf('z = %d', mni(c(1, 1, s), z)[3]), col.main = 'white', cex.main = .9)
  }
  dev.off(); figs[f] <- fn
}
saveRDS(list(summ = summ, ovl = ovl, labs = labs, figs = figs), file.path(out, 'report_data.rds'))
rmarkdown::render('/shared/analysis/vlsm_braincomm_2026/report.Rmd', output_dir = out,
                  params = list(dir = out), quiet = TRUE)
