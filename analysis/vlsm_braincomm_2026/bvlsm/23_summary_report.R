# Summary report, step 1 (FWER, M = 41) + step 2 (pairwise shared/distinct mixtures).
# Part 1 (here, local R): figures in the style of 03_report.R (radiological, hi-res spm152 background,
#   S-MATT blue / CRP-RSTx magenta contours, analysed region green) + tables copied next to the report.
# Part 2 (docker, needs pandoc): rmarkdown::render('report_bayes_summary.Rmd'), command printed at the end.
suppressMessages(library(RNifti))
R   <- 'C:/Scripts/Brain-Lab/Repo/brainlab'
a   <- commandArgs(TRUE)   # optional: <bvlsm folder> <output folder> (defaults: index finger)
D   <- if (length(a) >= 1) a[1] else file.path(R, 'data/individuation/vlsm_braincomm_2026_min10/bvlsm')
O   <- if (length(a) >= 2) a[2] else file.path(R, 'data/individuation/vlsm_braincomm_2026_min10_bayes/summary_step1_step2')
A   <- file.path(R, 'Templates_Atlases')
dir.create(file.path(O, 'figures'), recursive = TRUE, showWarnings = FALSE)

hi  <- readNifti(file.path(A, 'spm152_hi_res.nii.gz')); hX <- xform(hi)
ax  <- function(X, d, i) X[i, 4] + X[i, i] * (seq_len(d[i]) - 1)
hx  <- ax(hX, dim(hi), 1); hy <- ax(hX, dim(hi), 2); hz <- ax(hX, dim(hi), 3)
ref <- readNifti(file.path(D, 'maps', 'pd_II_FLEX.nii.gz')); S <- xform(ref)
x1  <- ax(S, dim(ref), 1); y1 <- ax(S, dim(ref), 2); z1 <- ax(S, dim(ref), 3)
mask  <- ref > 0                                                            # analysed voxels
smatt <- Reduce(`+`, lapply(list.files(file.path(A, 'SMATTS_1mm'), '^Left-.*S-MATT', full.names = TRUE),
                            function(f) readNifti(f) > 0)) > 0
rstx  <- readNifti(file.path(A, 'SMATTS_1mm', 'Left-CRP-RSTx.nii.gz')) > 0
COL   <- list(smatt = '#2f6bff', rstx = '#d633ff', roi = adjustcolor('#39ff14', 0.28))
base_layers <- list(list(img = mask, type = 'mask', col = COL$roi),
                    list(img = smatt, type = 'tract', col = COL$smatt),
                    list(img = rstx,  type = 'tract', col = COL$rstx))
XL <- c(-70, 70); YL <- c(-105, 75)

draw_slice <- function(zmm, layers, title = '') {
  k <- which.min(abs(hz - zmm)); s <- which.min(abs(z1 - zmm))
  ix <- hx >= XL[1] & hx <= XL[2]; iy <- hy >= YL[1] & hy <= YL[2]
  image(hx[ix], hy[iy], hi[ix, iy, k], col = gray.colors(128, 0.02, 1), axes = FALSE, xlab = '', ylab = '',
        asp = 1, xlim = rev(XL), ylim = YL)                                  # radiological: patient left on image right
  jx <- x1 >= XL[1] & x1 <= XL[2]; jy <- y1 >= YL[1] & y1 <= YL[2]
  for (L in layers) {
    m <- L$img[jx, jy, s] * 1
    if (L$type == 'mask') { f <- m; f[f <= 0] <- NA
      if (any(!is.na(f))) image(x1[jx], y1[jy], f, col = L$col, zlim = c(.5, 1.5), add = TRUE)
    } else if (L$type == 'tract') { f <- m; f[f <= 0] <- NA
      if (any(!is.na(f))) image(x1[jx], y1[jy], f, col = adjustcolor(L$col, 0.35), zlim = c(.5, 1.5), add = TRUE)
      contour(x1[jx], y1[jy], m, levels = .5, add = TRUE, drawlabels = FALSE, col = L$col, lwd = 1.1)
    } else { m[m < L$zlim[1]] <- NA; m[m > L$zlim[2]] <- L$zlim[2]
      if (any(!is.na(m))) image(x1[jx], y1[jy], m, col = L$col, zlim = L$zlim, add = TRUE) }
  }
  text(XL[2] - 8, YL[2] - 10, 'R', col = 'yellow', font = 2); text(XL[1] + 8, YL[2] - 10, 'L', col = 'yellow', font = 2)
  title(title, col.main = 'white', cex.main = .95)
}
legend_strip <- function(extra) {
  par(mar = c(0, 0, 0, 0)); plot.new()
  legend('center', c('CST (S-MATT)', 'CRP-RSTx', names(extra), 'analysed region'),
         fill = c(adjustcolor(COL$smatt, .6), adjustcolor(COL$rstx, .6), extra, adjustcolor('#39ff14', .6)),
         border = NA, horiz = TRUE, bty = 'n', text.col = 'white', cex = 1)
}
ZS  <- c(16, 28, 34, 42, 47)
hot <- colorRampPalette(c('#ff2a00', '#ff8c00', '#ffff00'))(64)
fig_rows <- function(file, rows, extra) {   # rows: list(list(label, layer)); one row of ZS slices per entry
  png(file, width = 2000, height = 420 * length(rows) + 90, res = 140, bg = 'black')
  layout(rbind(matrix(seq_len(length(rows) * length(ZS)), ncol = length(ZS), byrow = TRUE),
               length(rows) * length(ZS) + 1), heights = c(rep(1, length(rows)), 0.22))
  par(mar = c(0.2, 0.2, 1.6, 0.2), bg = 'black')
  for (r in rows) for (z in ZS) draw_slice(z, c(base_layers, list(r$layer)), paste0(r$label, '   z = ', z))
  legend_strip(extra); dev.off()
}

# --- step 1: FWER-41 z maps
M1 <- c(II_FLEX = 'Individuation, flexion', II_EXT = 'Individuation, extension', nMVF_FLEX = 'Force, flexion', nMVF_EXT = 'Force, extension')
M1 <- M1[sapply(names(M1), function(m) any(readNifti(file.path(D, 'maps', paste0('z_', m, '_FWER_M41.nii.gz'))) > 0))]  # skip empty maps
fig_rows(file.path(O, 'figures', 'step1_fwer41.png'),
         lapply(names(M1), function(m) list(label = M1[[m]], layer = list(
           img = readNifti(file.path(D, 'maps', paste0('z_', m, '_FWER_M41.nii.gz'))), type = 'z', col = hot, zlim = c(3.03, 4)))),
         c('z 3.0 to 4.0' = '#ff8c00'))

# --- step 2: one figure per question; rows = shared, A only, B only (P >= 0.5)
Q  <- list(IIflex_vs_IIext = c('Individuation, flexion', 'Individuation, extension'),
           IIflex_vs_Fext  = c('Individuation, flexion', 'Force, extension'),
           IIext_vs_Fext   = c('Individuation, extension', 'Force, extension'))
pc <- list(shared = colorRampPalette(c('#ff2a00', '#ffff00'))(64),
           A_only = colorRampPalette(c('#007a7a', '#00ffff'))(64),
           B_only = colorRampPalette(c('#7a5a00', '#ffd27f'))(64))
for (q in names(Q)) {
  rl <- c(shared = 'Shared', A_only = paste(Q[[q]][1], 'only'), B_only = paste(Q[[q]][2], 'only'))
  fig_rows(file.path(O, 'figures', paste0('step2_', q, '.png')),
           lapply(names(rl), function(p) list(label = rl[[p]], layer = list(
             img = readNifti(file.path(D, 'maps', paste0('pair_', q, '_', p, '.nii.gz'))), type = 'p', col = pc[[p]], zlim = c(.5, 1)))),
           c('shared' = '#ff8c00', 'first only' = '#00cccc', 'second only' = '#e0b050'))
}

# --- optional: index vs this finger overlay (3rd arg = index bvlsm folder; 4th = legend label, default 'middle'); 1 index only, 2 this finger only, 3 both
if (length(a) >= 3) {
  DI <- a[3]; LB <- if (length(a) >= 4) a[4] else 'middle'; cc <- c('#ff3b3b', '#3bd6ff', '#ffff40')
  fig_rows(file.path(O, 'figures', 'compare_index_vs_finger.png'),
           lapply(names(M1), function(m) { f <- function(d) readNifti(file.path(d, 'maps', paste0('z_', m, '_FWER_M41.nii.gz'))) > 0
             i <- f(DI); o <- f(D); list(label = M1[[m]], layer = list(img = (i & !o) * 1 + (o & !i) * 2 + (i & o) * 3,
               type = 'p', col = cc, zlim = c(1, 3))) }),
           setNames(cc, c('index only', paste(LB, 'only'), 'both')))
}

# --- tables for the Rmd
for (f in c('multiplicity_counts.csv', 'pairs_summary_Q1.csv', 'pairs_summary_Q2.csv',
            'pairs_membership_counts_Q1.csv', 'pairs_membership_counts_Q2.csv'))
  file.copy(file.path(D, f), file.path(O, f), overwrite = TRUE)
B <- dirname(O)
for (f in c('clusters_BMfast_bayesM41.csv', 'structure_coverage_bayesM41.csv', 'behavior.csv'))
  file.copy(file.path(B, f), file.path(O, f), overwrite = TRUE)
cat('figures and tables in', O, '\nrender (docker):\n',
    'MSYS_NO_PATHCONV=1 docker run --rm -v "C:/Scripts/Brain-Lab/Repo/brainlab:/shared" shayofirgeva/brainlab',
    "Rscript -e \"rmarkdown::render('/shared/analysis/vlsm_braincomm_2026/report_bayes_summary.Rmd',",
    "output_dir='/shared/data/individuation/vlsm_braincomm_2026_min10_bayes', output_file='report_bayes_summary_step1_step2.html',",
    "params=list(dir='/shared/data/individuation/vlsm_braincomm_2026_min10_bayes/summary_step1_step2'))\"\n")
