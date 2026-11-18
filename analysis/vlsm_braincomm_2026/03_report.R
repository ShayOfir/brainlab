# Report for the BMfast VLSM (p < 0.01 uncorrected; FDR and FWERperm maps are empty):
#  1. clusters per behaviour (26-connectivity): size, peak z, MNI, overlap with S-MATT, CRP-RSTx, BNA, XTRACT
#  2. conjunctions: II vs nMVF (FLEX u EXT each), FLEX vs EXT within II and within nMVF -> CSV + NIfTI
#  3. figures (radiological) and report.html
# Runs in shayofirgeva/brainlab with -v Repo/brainlab:/shared.
suppressMessages({library(oro.nifti); library(dplyr)})
out <- '/shared/data/individuation/vlsm_braincomm_2026'
A   <- '/shared/Templates_Atlases'
rd  <- function(f) readNIfTI(f, reorient = FALSE)
BEH <- c('II.FLEX.I', 'II.EXT.I', 'nMVF.FLEX.I', 'nMVF.EXT.I')

all_z <- list.files(file.path(out, 'results'), 'zmap_img', recursive = TRUE, full.names = TRUE)
bm    <- all_z[grepl('/BMfast_', all_z)]
zf    <- setNames(sapply(BEH, function(b) bm[grepl(paste0('/', b, '/BMfast_FWER=_none'), bm, fixed = TRUE)]), BEH)
# corrected maps must be empty (stated in the report, not tabulated)
corr_vox <- sapply(bm[!grepl('none_p', bm)], function(f) sum(rd(f) > 0))
Z <- lapply(zf, rd)
ref <- Z[[1]]
mask <- rd(sub('zmap_img', 'mask_img', zf[['II.FLEX.I']])) > 0
xmm <- function(x) { i <- which(x > 0, arr.ind = TRUE); x@srow_x[1] * (mean(i[, 1]) - 1) + x@srow_x[4] }
if (xmm(mask) > 0) stop('analysis mask is in the right hemisphere')

S   <- rbind(ref@srow_x, ref@srow_y, ref@srow_z)
mni <- function(ijk) as.vector(round(S %*% c(ijk - 1, 1)))

# --- structures
tracts <- c('M1', 'S1', 'PMd', 'PMv', 'SMA', 'preSMA')
smatt <- lapply(setNames(tracts, paste0('S-MATT ', tracts)),
                function(t) rd(file.path(A, 'SMATTS_1mm', paste0('Left-', t, '-S-MATT.nii.gz'))) > 0)
rstx  <- rd(file.path(A, 'SMATTS_1mm', 'Left-CRP-RSTx.nii.gz')) > 0
smatt_any <- Reduce(`|`, smatt)
lab <- function(img, lut) list(img = rd(file.path(A, img)), lut = read.csv(file.path(A, lut), fileEncoding = 'UTF-8-BOM'))
atl <- list(BNA = lab('BNA_atlas_1mm.nii.gz', 'BN_Atlas_246_LUT.csv'),
            XTRACT = lab('xtract_atlas_1mm.nii.gz', 'XTRACT_LUT.csv'))
tmpl <- rd(file.path(A, 'spm152.nii.gz'))
stopifnot(identical(dim(tmpl)[1:3], dim(ref)[1:3]), identical(dim(rstx)[1:3], dim(ref)[1:3]))

# voxel-wise structure breakdown for a set of linear voxel indices
breakdown <- function(idx) {
  s <- c(sapply(smatt, function(m) sum(m[idx])), `CRP-RSTx` = sum(rstx[idx]))
  r <- data.frame(system = ifelse(names(s) == 'CRP-RSTx', 'CRP-RSTx', 'S-MATT'), structure = names(s), voxels = unname(s))
  for (a in names(atl)) {
    v <- atl[[a]]$img[idx]; v <- v[v > 0]
    if (length(v)) {
      tb <- sort(table(v), decreasing = TRUE)
      r <- rbind(r, data.frame(system = a, structure = atl[[a]]$lut$Label[match(as.integer(names(tb)), atl[[a]]$lut$index)],
                               voxels = as.integer(tb)))
    }
    r <- rbind(r, data.frame(system = a, structure = '(unlabelled)', voxels = length(idx) - length(v)))
  }
  r[r$voxels > 0, ]
}

# 26-connected components
components <- function(sig) {
  d <- dim(sig); idx <- which(sig); lab <- integer(length(sig)); k <- 0L
  off <- as.matrix(expand.grid(-1:1, -1:1, -1:1)); off <- off[rowSums(abs(off)) > 0, ]
  for (s in idx) {
    if (lab[s]) next
    k <- k + 1L; lab[s] <- k; q <- s
    while (length(q)) {
      v <- q[1]; q <- q[-1]
      ijk <- arrayInd(v, d)
      nb <- sweep(off, 2, ijk, '+')
      nb <- nb[apply(nb, 1, function(p) all(p >= 1 & p <= d)), , drop = FALSE]
      nv <- (nb[, 3] - 1) * d[1] * d[2] + (nb[, 2] - 1) * d[1] + nb[, 1]
      nv <- nv[sig[nv] & !lab[nv]]
      lab[nv] <- k; q <- c(q, nv)
    }
  }
  array(lab, d)
}

# --- figures: radiological (patient left = image right), bright colours (dark-red end looked like black lines)
dir.create(file.path(out, 'figures'), showWarnings = FALSE)
unlink(list.files(file.path(out, 'figures'), full.names = TRUE))
rad  <- function(m) m[nrow(m):1, , drop = FALSE]
hot  <- colorRampPalette(c('#ff2a00', '#ff8c00', '#ffff00'))(64)
draw_slice <- function(s, layers, xr = NULL, yr = NULL, zlim = NULL, title = '') {
  t <- rad(tmpl[, , s]); nx <- nrow(t); ny <- ncol(t)
  xr <- if (is.null(xr)) c(1, nx) else xr; yr <- if (is.null(yr)) c(1, ny) else yr
  image(xr[1]:xr[2], yr[1]:yr[2], t[xr[1]:xr[2], yr[1]:yr[2]], col = gray.colors(64, 0.05, 1), axes = FALSE,
        xlab = '', ylab = '', asp = 1, useRaster = TRUE)
  for (L in layers) {
    m <- rad(L$img[, , s])[xr[1]:xr[2], yr[1]:yr[2]]
    if (L$type == 'outline') contour(xr[1]:xr[2], yr[1]:yr[2], m * 1, levels = .5, add = TRUE, drawlabels = FALSE, col = L$col, lwd = 1)
    else { m[m <= 0] <- NA; if (any(!is.na(m))) image(xr[1]:xr[2], yr[1]:yr[2], m, col = L$col, zlim = L$zlim, add = TRUE, useRaster = TRUE) }
  }
  w <- diff(xr)
  text(xr[1] + .05 * w, yr[2] - .06 * diff(yr), 'R', col = 'yellow', font = 2)
  text(xr[2] - .05 * w, yr[2] - .06 * diff(yr), 'L', col = 'yellow', font = 2)
  title(title, col.main = 'white', cex.main = .9)
}
outl <- list(list(img = smatt_any, type = 'outline', col = 'cyan'), list(img = rstx, type = 'outline', col = 'green'))

# --- 1. clusters
cl_rows <- list(); cl_long <- list(); cl_figs <- list()
for (b in BEH) {
  z <- Z[[b]]; sig <- z > 0
  if (!any(sig)) next
  C <- components(sig)
  ids <- seq_len(max(C))
  info <- t(sapply(ids, function(k) { v <- which(C == k); c(k, length(v), max(z[v]), v[which.max(z[v])]) }))
  ord <- order(-info[, 2], -info[, 3]); info <- info[ord, , drop = FALSE]
  for (r in seq_len(nrow(info))) {
    k <- info[r, 1]; v <- which(C == k); pk <- arrayInd(info[r, 4], dim(z))
    cid <- sprintf('%s_c%d', b, r)
    bd <- breakdown(v)
    cl_long[[cid]] <- data.frame(behavior = b, cluster = r, bd)
    cl_rows[[cid]] <- data.frame(
      behavior = b, cluster = r, voxels = length(v), peak_z = round(info[r, 3], 2),
      peak_MNI = paste(mni(pk), collapse = ', '),
      S_MATT = if (any(bd$system == 'S-MATT')) paste(with(bd[bd$system == 'S-MATT', ], paste0(sub('S-MATT ', '', structure), ' ', voxels)), collapse = '; ') else 'none',
      CRP_RSTx = sum(bd$voxels[bd$system == 'CRP-RSTx']),
      BNA = paste(with(bd[bd$system == 'BNA', ], paste0(structure, ' ', voxels)), collapse = '; '),
      XTRACT = paste(with(bd[bd$system == 'XTRACT', ], paste0(structure, ' ', voxels)), collapse = '; '))
    # representative slice = peak slice; full slice + 50 mm zoom around the peak
    s <- pk[3]; nx <- dim(z)[1]; px <- nx - pk[1] + 1; py <- pk[2]
    xr <- pmin(pmax(c(px - 25, px + 25), 1), nx); yr <- pmin(pmax(c(py - 25, py + 25), 1), dim(z)[2])
    fn <- file.path(out, 'figures', paste0(cid, '.png'))
    png(fn, width = 1000, height = 470, res = 120); par(mfrow = c(1, 2), mar = c(0, 0, 1.4, 0), bg = 'black')
    lay <- c(outl, list(list(img = (C == k) * z, type = 'fill', col = hot, zlim = c(0, max(z)))))
    draw_slice(s, lay, title = sprintf('%s cluster %d  |  z = %d mm', b, r, mni(pk)[3]))
    rect(xr[1], yr[1], xr[2], yr[2], border = 'white', lty = 2)
    draw_slice(s, lay, xr, yr, title = 'zoom (50 mm)')
    dev.off(); cl_figs[[cid]] <- fn
  }
}
clusters <- bind_rows(cl_rows); cl_long <- bind_rows(cl_long)

# --- 2. conjunctions (code: 1 = A only, 2 = B only, 3 = both)
sigv <- lapply(Z, function(z) which(z > 0))
sets <- list(II = union(sigv$II.FLEX.I, sigv$II.EXT.I), nMVF = union(sigv$nMVF.FLEX.I, sigv$nMVF.EXT.I))
pairs <- list(c('II', 'nMVF'), c('II.FLEX.I', 'II.EXT.I'), c('nMVF.FLEX.I', 'nMVF.EXT.I'))
getset <- function(n) if (n %in% names(sets)) sets[[n]] else sigv[[n]]
dir.create(file.path(out, 'conjunctions'), showWarnings = FALSE)
cj_rows <- list(); cj_long <- list(); cj_figs <- list()
for (p in pairs) {
  a <- getset(p[1]); b <- getset(p[2]); both <- intersect(a, b)
  img <- ref; img[] <- 0; img[setdiff(a, b)] <- 1; img[setdiff(b, a)] <- 2; img[both] <- 3
  datatype(img) <- 2; bitpix(img) <- 8; img@scl_slope <- 1; img@scl_inter <- 0; img@cal_min <- 0; img@cal_max <- 3
  nm <- paste0(p[1], '_vs_', p[2])
  writeNIfTI(img, file.path(out, 'conjunctions', paste0('conj_', nm)))
  cj_rows[[nm]] <- data.frame(comparison = paste(p[1], 'vs', p[2]), A = p[1], B = p[2],
    A_voxels = length(a), B_voxels = length(b), overlap = length(both),
    A_only = length(setdiff(a, b)), B_only = length(setdiff(b, a)), union = length(union(a, b)),
    dice = round(2 * length(both) / (length(a) + length(b)), 3),
    overlap_peak_MNI = if (length(both)) paste(mni(arrayInd(both[1], dim(ref))), collapse = ', ') else '',
    nifti = paste0('conjunctions/conj_', nm, '.nii.gz'))
  for (part in list(list('overlap', both), list(paste(p[1], 'only'), setdiff(a, b)), list(paste(p[2], 'only'), setdiff(b, a))))
    if (length(part[[2]])) cj_long[[paste(nm, part[[1]])]] <- data.frame(comparison = paste(p[1], 'vs', p[2]), part = part[[1]], breakdown(part[[2]]))
  # figure: the slices holding the most union voxels (max 4), overlap first
  u <- union(a, b); zs <- arrayInd(u, dim(ref))[, 3]
  so <- if (length(both)) unique(arrayInd(both, dim(ref))[, 3]) else integer()
  sl <- head(unique(c(so, as.integer(names(sort(table(zs), decreasing = TRUE))))), 4); sl <- sort(sl)
  fn <- file.path(out, 'figures', paste0('conj_', nm, '.png'))
  # row 1: full slices; row 2: 40 mm zoom around the union voxels on that slice
  png(fn, width = 330 * length(sl), height = 700, res = 120)
  par(mfcol = c(2, length(sl)), mar = c(0, 0, 1.4, 0), bg = 'black')
  lay <- c(outl, list(list(img = img, type = 'fill', col = c('#ff3b30', '#2f7bff', '#ffe600'), zlim = c(.5, 3.5))))
  for (s in sl) {
    draw_slice(s, lay, title = sprintf('z = %d mm', mni(c(1, 1, s))[3]))
    v <- arrayInd(u, dim(ref)); v <- v[v[, 3] == s, , drop = FALSE]
    cx <- dim(ref)[1] - round(mean(v[, 1])) + 1; cy <- round(mean(v[, 2]))
    xr <- pmin(pmax(c(cx - 20, cx + 20), 1), dim(ref)[1]); yr <- pmin(pmax(c(cy - 20, cy + 20), 1), dim(ref)[2])
    rect(xr[1], yr[1], xr[2], yr[2], border = 'white', lty = 2)
    draw_slice(s, lay, xr, yr, title = 'zoom (40 mm)')
  }
  dev.off(); cj_figs[[nm]] <- fn
}
conj <- bind_rows(cj_rows); conj_long <- bind_rows(cj_long)

# --- outputs
unlink(file.path(out, c('summary_maps.csv', 'overlap_SMATT_CRPRST.csv', 'overlap_BNA_XTRACT.csv')))
write.csv(clusters,  file.path(out, 'clusters_BMfast_p01.csv'), row.names = FALSE)
write.csv(cl_long,   file.path(out, 'clusters_BMfast_p01_structures_long.csv'), row.names = FALSE)
write.csv(conj,      file.path(out, 'conjunctions_BMfast_p01.csv'), row.names = FALSE)
write.csv(conj_long, file.path(out, 'conjunctions_BMfast_p01_structures_long.csv'), row.names = FALSE)
saveRDS(list(clusters = clusters, cl_long = cl_long, cl_figs = cl_figs, conj = conj, conj_long = conj_long,
             cj_figs = cj_figs, corr_vox = corr_vox, n_mask = sum(mask)), file.path(out, 'report_data.rds'))
rmarkdown::render('/shared/analysis/vlsm_braincomm_2026/report.Rmd', output_dir = out,
                  params = list(dir = out), quiet = TRUE)
