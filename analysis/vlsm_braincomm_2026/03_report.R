# Report for the BMfast VLSM (p < 0.01 uncorrected; FDR and FWERperm maps are empty):
#  1. clusters per behaviour (26-connectivity): size, peak z, MNI, overlap with S-MATT, CRP-RSTx, XTRACT
#  2. conjunctions: II vs nMVF (FLEX u EXT each), FLEX vs EXT within II and within nMVF -> CSV + NIfTI
#  3. main question: clusters >= 10 voxels, II vs nMVF distinctness and S-MATT / CRP-RSTx involvement
#  4. figures (radiological, hi-res spm152 background) and report.html
# Runs in shayofirgeva/brainlab with -v Repo/brainlab:/shared.
suppressMessages({library(oro.nifti); library(dplyr)})
# Usage: Rscript 03_report.R [output folder name] [minSubjects %] [report file]   (defaults: vlsm_braincomm_2026 20 report.html)
a <- commandArgs(TRUE)
out <- file.path('/shared/data/individuation', if (length(a) >= 1) a[1] else 'vlsm_braincomm_2026')
MIN_PCT <- if (length(a) >= 2) as.numeric(a[2]) else 20
REPORT  <- if (length(a) >= 3) a[3] else 'report.html'
EXTENT  <- if (length(a) >= 4) as.logical(a[4]) else FALSE   # TRUE: drop clusters < MIN_CLUSTER voxels from every map (cluster-extent filter)
PUNC    <- if (length(a) >= 5) as.numeric(a[5]) else 0.01   # uncorrected threshold of the maps to report
PTAG    <- if (length(a) >= 7) a[7] else paste0('p', sub('^0\\.', '', format(PUNC)))      # p01, p005 (file names); 7th arg overrides
RMD     <- if (length(a) >= 6) a[6] else '/shared/analysis/vlsm_braincomm_2026/report.Rmd'   # 6th arg: alternative report template
SUF     <- if (PUNC == 0.01 && length(a) < 7) '' else paste0('_', PTAG)      # folder/file suffix so p-thresholds do not overwrite each other
A   <- '/shared/Templates_Atlases'
rd  <- function(f) readNIfTI(f, reorient = FALSE)
BEH <- c('II.FLEX.I', 'II.EXT.I', 'nMVF.FLEX.I', 'nMVF.EXT.I')
MIN_CLUSTER <- 10   # clusters smaller than this are exploratory

all_z <- list.files(file.path(out, 'results'), 'zmap_img', recursive = TRUE, full.names = TRUE)
bm    <- all_z[grepl('/BMfast_', all_z)]
zf    <- setNames(sapply(BEH, function(b) bm[grepl(paste0('/', b, '/BMfast_FWER=_none_p=_', sprintf('%1.1f%%', PUNC * 100)), bm, fixed = TRUE)]), BEH)
corr_vox <- sapply(bm[!grepl('_none_', bm)], function(f) sum(rd(f) > 0))   # must be 0 (stated in report)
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
xtr <- list(img = rd(file.path(A, 'xtract_atlas_1mm.nii.gz')),
            lut = read.csv(file.path(A, 'XTRACT_LUT.csv'), fileEncoding = 'UTF-8-BOM'))
stopifnot(identical(dim(rstx)[1:3], dim(ref)[1:3]), identical(dim(xtr$img)[1:3], dim(ref)[1:3]))

# voxel-wise structure breakdown for a set of linear voxel indices
breakdown <- function(idx) {
  s <- c(sapply(smatt, function(m) sum(m[idx])), `S-MATT (any tract)` = sum(smatt_any[idx]), `CRP-RSTx` = sum(rstx[idx]))
  r <- data.frame(system = ifelse(names(s) == 'CRP-RSTx', 'CRP-RSTx', 'S-MATT'), structure = names(s), voxels = unname(s))
  v <- xtr$img[idx]; v <- v[v > 0]
  if (length(v)) {
    tb <- sort(table(v), decreasing = TRUE)
    r <- rbind(r, data.frame(system = 'XTRACT', structure = xtr$lut$Label[match(as.integer(names(tb)), xtr$lut$index)],
                             voxels = as.integer(tb)))
  }
  r <- rbind(r, data.frame(system = 'XTRACT', structure = '(none)', voxels = length(idx) - length(v)))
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
      nb <- sweep(off, 2, arrayInd(v, d), '+')
      nb <- nb[apply(nb, 1, function(p) all(p >= 1 & p <= d)), , drop = FALSE]
      nv <- (nb[, 3] - 1) * d[1] * d[2] + (nb[, 2] - 1) * d[1] + nb[, 1]
      nv <- nv[sig[nv] & !lab[nv]]
      lab[nv] <- k; q <- c(q, nv)
    }
  }
  array(lab, d)
}

# --- figures: hi-res background in mm, 1 mm overlays in mm; radiological = x axis reversed (patient left on image right)
hi  <- rd(file.path(A, 'spm152_hi_res.nii.gz'))
hx  <- hi@srow_x[4] + hi@srow_x[1] * (seq_len(dim(hi)[1]) - 1)
hy  <- hi@srow_y[4] + hi@srow_y[2] * (seq_len(dim(hi)[2]) - 1)
hz  <- hi@srow_z[4] + hi@srow_z[3] * (seq_len(dim(hi)[3]) - 1)
x1  <- S[1, 4] + seq_len(dim(ref)[1]) - 1; y1 <- S[2, 4] + seq_len(dim(ref)[2]) - 1; z1 <- S[3, 4] + seq_len(dim(ref)[3]) - 1
COL <- list(smatt = '#2f6bff', rstx = '#d633ff')           # S-MATT blue, CRP-RSTx magenta
hot <- colorRampPalette(c('#ff2a00', '#ff8c00', '#ffff00'))(64)
COL$roi <- adjustcolor('#39ff14', 0.28)   # analysed region (>= 20 % lesion overlap): bright, translucent green
tract_layers <- list(list(img = mask,      type = 'mask',  col = COL$roi),   # first, so everything else is drawn on top
                     list(img = smatt_any, type = 'tract', col = COL$smatt),
                     list(img = rstx,      type = 'tract', col = COL$rstx))
LABEL <- c(II.FLEX.I = 'Index finger individuation, flexion', II.EXT.I = 'Index finger individuation, extension',
           nMVF.FLEX.I = 'Index finger force (nMVF), flexion', nMVF.EXT.I = 'Index finger force (nMVF), extension',
           II = 'Individuation', nMVF = 'Force')
dir.create(file.path(out, paste0('figures', SUF)), showWarnings = FALSE)
unlink(list.files(file.path(out, paste0('figures', SUF)), full.names = TRUE))

draw_slice <- function(zmm, layers, xlim = range(x1), ylim = range(y1), title = '') {
  k <- which.min(abs(hz - zmm)); s <- which.min(abs(z1 - zmm))
  ix <- hx >= xlim[1] & hx <= xlim[2]; iy <- hy >= ylim[1] & hy <= ylim[2]
  image(hx[ix], hy[iy], hi[ix, iy, k], col = gray.colors(128, 0.02, 1), axes = FALSE, xlab = '', ylab = '',
        asp = 1, xlim = rev(xlim), ylim = ylim)
  jx <- x1 >= xlim[1] & x1 <= xlim[2]; jy <- y1 >= ylim[1] & y1 <= ylim[2]
  for (L in layers) {
    m <- L$img[jx, jy, s] * 1
    if (L$type == 'mask') {
      # translucent fill on the exact voxels (drawn first in the layer list, so tracts and z-map sit on top)
      f <- m; f[f <= 0] <- NA
      if (any(!is.na(f))) image(x1[jx], y1[jy], f, col = L$col, zlim = c(.5, 1.5), add = TRUE)
    } else if (L$type == 'tract') {
      f <- m; f[f <= 0] <- NA
      if (any(!is.na(f))) image(x1[jx], y1[jy], f, col = adjustcolor(L$col, 0.35), zlim = c(.5, 1.5), add = TRUE)
      contour(x1[jx], y1[jy], m, levels = .5, add = TRUE, drawlabels = FALSE, col = L$col, lwd = 1.2)
    } else {
      m[m <= 0] <- NA
      if (any(!is.na(m))) image(x1[jx], y1[jy], m, col = L$col, zlim = L$zlim, add = TRUE)
    }
  }
  text(xlim[2] - .05 * diff(xlim), ylim[2] - .06 * diff(ylim), 'R', col = 'yellow', font = 2)
  text(xlim[1] + .05 * diff(xlim), ylim[2] - .06 * diff(ylim), 'L', col = 'yellow', font = 2)
  title(title, col.main = 'white', cex.main = .9)
}
zoom <- function(cx, cy, half) list(x = c(cx - half, cx + half), y = c(cy - half, cy + half))
legend_strip <- function(extra = NULL) {
  par(mar = c(0, 0, 0, 0)); plot.new()
  lab <- c('CST (S-MATT)', 'CRP-RSTx', names(extra)); col <- c(adjustcolor(COL$smatt, .6), adjustcolor(COL$rstx, .6), extra)
  legend('center', c(lab, 'analysed region'), fill = c(col, adjustcolor('#39ff14', .6)), border = NA, horiz = TRUE,
         bty = 'n', text.col = 'white', cex = .85)
}

# --- optional cluster-extent filter: remove clusters < MIN_CLUSTER voxels before everything else
if (EXTENT) {
  dir.create(file.path(out, paste0('zmaps_clusters10plus', SUF)), showWarnings = FALSE)
  for (b in BEH) {
    C <- components(Z[[b]] > 0); n <- tabulate(C[C > 0])
    Z[[b]][C > 0 & !(C %in% which(n >= MIN_CLUSTER))] <- 0
    writeNIfTI(Z[[b]], file.path(out, paste0('zmaps_clusters10plus', SUF), paste0('zmap_', b)))
  }
}

# --- 1. clusters
cl_rows <- list(); cl_long <- list(); cl_figs <- list(); cl_vox <- list()
for (b in BEH) {
  z <- Z[[b]]; sig <- z > 0
  if (!any(sig)) next
  C <- components(sig)
  info <- t(sapply(seq_len(max(C)), function(k) { v <- which(C == k); c(k, length(v), max(z[v]), v[which.max(z[v])]) }))
  info <- info[order(-info[, 2], -info[, 3]), , drop = FALSE]
  for (r in seq_len(nrow(info))) {
    k <- info[r, 1]; v <- which(C == k); pk <- arrayInd(info[r, 4], dim(z)); pm <- mni(pk)
    cid <- sprintf('%s_c%d', b, r); cl_vox[[cid]] <- v
    bd <- breakdown(v)
    cl_long[[cid]] <- data.frame(behavior = b, cluster = r, bd)
    sm <- bd[bd$system == 'S-MATT' & bd$structure != 'S-MATT (any tract)', ]
    cl_rows[[cid]] <- data.frame(
      behavior = b, cluster = r, voxels = length(v), main = length(v) >= MIN_CLUSTER,
      peak_z = round(info[r, 3], 2), peak_MNI = paste(pm, collapse = ', '),
      S_MATT_any = sum(smatt_any[v]),
      S_MATT = if (nrow(sm)) paste(paste(sub('S-MATT ', '', sm$structure), sm$voxels), collapse = '; ') else 'none',
      CRP_RSTx = sum(rstx[v]),
      XTRACT = paste(with(bd[bd$system == 'XTRACT', ], paste(structure, voxels)), collapse = '; '))
    fn <- file.path(out, paste0('figures', SUF), paste0(cid, '.png'))
    png(fn, width = 1100, height = 560, res = 130)
    layout(matrix(c(1, 2, 3, 3), 2, byrow = TRUE), heights = c(1, .09)); par(mar = c(0, 0, 1.4, 0), bg = 'black')
    lay <- c(tract_layers, list(list(img = (C == k) * z, type = 'fill', col = hot, zlim = c(0, max(z)))))
    zm <- zoom(pm[1], pm[2], 25)
    draw_slice(pm[3], lay, title = sprintf('%s, cluster %d  |  z = %d mm', LABEL[[b]], r, pm[3]))
    rect(zm$x[1], zm$y[1], zm$x[2], zm$y[2], border = 'white', lty = 2)
    draw_slice(pm[3], lay, zm$x, zm$y, title = 'zoom (50 mm)')
    legend_strip(c(`z-map` = '#ff8c00'))
    dev.off(); cl_figs[[cid]] <- fn
  }
}
clusters <- bind_rows(cl_rows); cl_long <- bind_rows(cl_long)
clusters[] <- lapply(clusters, function(x) if (is.factor(x)) as.character(x) else x)   # R < 4 defaults to factors

# --- 2. conjunctions (code: 1 = A only, 2 = B only, 3 = both)
sigv <- lapply(Z, function(z) which(z > 0))
sets <- list(II = union(sigv$II.FLEX.I, sigv$II.EXT.I), nMVF = union(sigv$nMVF.FLEX.I, sigv$nMVF.EXT.I))
getset <- function(n) if (n %in% names(sets)) sets[[n]] else sigv[[n]]
CJCOL <- c('#ff3b30', '#111111', '#ffe600')   # A only red, B only black, both yellow (green = analysed region)
dir.create(file.path(out, paste0('conjunctions', SUF)), showWarnings = FALSE)

conj_one <- function(a, b, A, B, nm, tag) {
  both <- intersect(a, b)
  img <- ref; img[] <- 0; img[setdiff(a, b)] <- 1; img[setdiff(b, a)] <- 2; img[both] <- 3
  datatype(img) <- 2; bitpix(img) <- 8; img@scl_slope <- 1; img@scl_inter <- 0; img@cal_min <- 0; img@cal_max <- 3
  writeNIfTI(img, file.path(out, paste0('conjunctions', SUF), paste0('conj_', nm)))
  row <- data.frame(set = tag, comparison = paste(A, 'vs', B), A = A, B = B,
    A_voxels = length(a), B_voxels = length(b), overlap = length(both),
    A_only = length(setdiff(a, b)), B_only = length(setdiff(b, a)), union = length(union(a, b)),
    dice = round(2 * length(both) / (length(a) + length(b)), 3),
    overlap_MNI = if (length(both)) paste(mni(arrayInd(both[1], dim(ref))), collapse = ', ') else '',
    nifti = paste0('conjunctions', SUF, '/conj_', nm, '.nii.gz'))
  long <- bind_rows(lapply(list(list('overlap', both), list(paste(A, 'only'), setdiff(a, b)), list(paste(B, 'only'), setdiff(b, a))),
    function(p) if (length(p[[2]])) data.frame(set = tag, comparison = paste(A, 'vs', B), part = p[[1]], breakdown(p[[2]]))))
  # figure: up to 4 slices (overlap slices first, then the slices with most voxels); row 2 = 40 mm zoom
  u <- union(a, b)
  if (!length(u)) return(list(row = row, long = long, fig = NULL))   # both maps empty: no figure
  zs <- arrayInd(u, dim(ref))[, 3]
  so <- if (length(both)) unique(arrayInd(both, dim(ref))[, 3]) else integer()
  sl <- sort(head(unique(c(so, as.integer(names(sort(table(zs), decreasing = TRUE))))), 4))
  fn <- file.path(out, paste0('figures', SUF), paste0('conj_', nm, '.png'))
  png(fn, width = 340 * length(sl), height = 760, res = 130)
  layout(rbind(matrix(seq_len(2 * length(sl)), 2), 2 * length(sl) + 1), heights = c(1, 1, .12))
  par(mar = c(0, 0, 1.4, 0), bg = 'black')
  lay <- c(tract_layers, list(list(img = img, type = 'fill', col = CJCOL, zlim = c(.5, 3.5))))
  for (s in sl) {
    v <- arrayInd(u, dim(ref)); v <- v[v[, 3] == s, , drop = FALSE]
    c0 <- mni(c(round(mean(v[, 1])), round(mean(v[, 2])), s)); zm <- zoom(c0[1], c0[2], 20)
    draw_slice(c0[3], lay, title = sprintf('z = %d mm', c0[3]))
    rect(zm$x[1], zm$y[1], zm$x[2], zm$y[2], border = 'white', lty = 2)
    draw_slice(c0[3], lay, zm$x, zm$y, title = 'zoom (40 mm)')
  }
  short <- function(n) sub('Index finger ', '', LABEL[[n]])
  legend_strip(setNames(CJCOL, c(paste(short(A), 'only'), paste(short(B), 'only'), 'both')))
  dev.off()
  list(row = row, long = long, fig = fn)
}

cj <- list(
  conj_one(sets$II, sets$nMVF, 'II', 'nMVF', 'II_vs_nMVF', 'all voxels'),
  conj_one(sigv$II.FLEX.I, sigv$II.EXT.I, 'II.FLEX.I', 'II.EXT.I', 'II.FLEX.I_vs_II.EXT.I', 'all voxels'),
  conj_one(sigv$nMVF.FLEX.I, sigv$nMVF.EXT.I, 'nMVF.FLEX.I', 'nMVF.EXT.I', 'nMVF.FLEX.I_vs_nMVF.EXT.I', 'all voxels'))

# --- 3. main question: only clusters >= MIN_CLUSTER voxels, directions pooled per measure
big <- clusters$main
bigset <- function(prefix) unique(unlist(cl_vox[paste0(clusters$behavior, '_c', clusters$cluster)[big & startsWith(clusters$behavior, prefix)]]))
big_sets <- list(II = bigset('II.'), nMVF = bigset('nMVF.'))
if (!EXTENT) cj[[4]] <- conj_one(big_sets$II, big_sets$nMVF, 'II', 'nMVF', 'II_vs_nMVF_clusters10plus', sprintf('clusters >= %d voxels', MIN_CLUSTER))
involve <- bind_rows(lapply(names(big_sets), function(n) {
  v <- big_sets[[n]]
  data.frame(measure = n, clusters = paste(paste0(clusters$behavior, ' c', clusters$cluster)[big & startsWith(clusters$behavior, paste0(n, '.'))], collapse = ', '),
             voxels = length(v),
             S_MATT_any = sum(smatt_any[v]), S_MATT_pct = round(100 * mean(smatt_any[v]), 1),
             S_MATT_tracts = paste(paste(tracts, sapply(smatt, function(m) sum(m[v])))[sapply(smatt, function(m) sum(m[v])) > 0], collapse = '; '),
             CRP_RSTx = sum(rstx[v]), CRP_RSTx_pct = round(100 * mean(rstx[v]), 1),
             both_SMATT_and_RSTx = sum(smatt_any[v] & rstx[v]),
             neither = sum(!smatt_any[v] & !rstx[v]), neither_pct = round(100 * mean(!smatt_any[v] & !rstx[v]), 1))
}))
conj <- bind_rows(lapply(cj, `[[`, 'row')); conj_long <- bind_rows(lapply(cj, `[[`, 'long'))
if (EXTENT) conj$set <- sprintf('clusters >= %d voxels', MIN_CLUSTER)   # all comparisons already use main clusters only
cj_figs <- setNames(lapply(cj, `[[`, 'fig'), conj$nifti)

# --- outputs
unlink(file.path(out, c('summary_maps.csv', 'overlap_SMATT_CRPRST.csv', 'overlap_BNA_XTRACT.csv')))
write.csv(clusters,  file.path(out, paste0('clusters_BMfast_', PTAG, '.csv')), row.names = FALSE)
write.csv(cl_long,   file.path(out, paste0('clusters_BMfast_', PTAG, '_structures_long.csv')), row.names = FALSE)
write.csv(conj,      file.path(out, paste0('conjunctions_BMfast_', PTAG, '.csv')), row.names = FALSE)
write.csv(conj_long, file.path(out, paste0('conjunctions_BMfast_', PTAG, '_structures_long.csv')), row.names = FALSE)
write.csv(involve,   file.path(out, paste0('clusters10plus_SMATT_CRPRSTx_involvement', SUF, '.csv')), row.names = FALSE)
saveRDS(list(clusters = clusters, cl_long = cl_long, cl_figs = cl_figs, conj = conj, conj_long = conj_long,
             cj_figs = cj_figs, involve = involve, corr_vox = corr_vox, n_mask = sum(mask), min_cluster = MIN_CLUSTER, min_pct = MIN_PCT, extent = EXTENT, p_unc = PUNC, ptag = PTAG, suf = SUF,
             label = LABEL),
        file.path(out, 'report_data.rds'))
rmarkdown::render(RMD, output_dir = out, output_file = REPORT,
                  params = list(dir = out), quiet = TRUE)
