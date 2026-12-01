# 25_fig4_ms.R (2026-11-23) -- manuscript Figure 4 (Experiment 3b, Bayesian lesion-symptom mapping, index finger).
#   A step-1 maps (FWER, M = 41), one overlay row: flexion individuation (blue fill), extension individuation (red fill),
#     extension strength (green outline), SCCAN flexion-individuation pattern (dashed black outline);
#     CST (S-MATT, all sectors) white outline, CRP yellow outline (as Fig. 3A); radiological, spm152_hi_res.
#   B share of the analysed part of each structure covered by each map (main clusters).
#   C step 2: mean per-voxel pattern probabilities (shared / first only / second only / none), three pairs.
#   D step 2 map: P(shared), flexion individuation vs extension strength.
# Output: <O>/fig4_v3.png/.pdf (+ panels). Usage: Rscript 25_fig4_ms.R [output folder]
suppressMessages({ library(RNifti); library(ggplot2); library(patchwork); library(dplyr) })
R  <- 'C:/Scripts/Brain-Lab/Repo/brainlab'
D  <- file.path(R, 'data/individuation/vlsm_braincomm_2026_min10/bvlsm')
B  <- file.path(R, 'data/individuation/vlsm_braincomm_2026_min10_bayes')
SC <- file.path(R, 'data/individuation/vlsm_braincomm_2026_min10_sccan/sccan_II_FLEX_deficit_weights.nii.gz')
A  <- file.path(R, 'Templates_Atlases')
a  <- commandArgs(TRUE); O <- if (length(a)) a[1] else 'C:/Scripts/Brain-Lab/bayesworkflow/stanworkflow/dev/manuscript/scirep/figures'
P  <- file.path(O, 'fig4_v3_panels'); dir.create(P, recursive = TRUE, showWarnings = FALSE)
COL <- c(flex = '#1f3fd6', ext = '#e0262b', force = '#18c418')      # direction colours as Figs 1-3

hi <- readNifti(file.path(A, 'spm152_hi_res.nii.gz')); hX <- xform(hi)
ax <- function(X, d, i) X[i, 4] + X[i, i] * (seq_len(d[i]) - 1)
hx <- ax(hX, dim(hi), 1); hy <- ax(hX, dim(hi), 2); hz <- ax(hX, dim(hi), 3)
rd <- function(f) readNifti(file.path(D, 'maps', f))
ref <- rd('pd_II_FLEX.nii.gz'); S <- xform(ref)
x1 <- ax(S, dim(ref), 1); y1 <- ax(S, dim(ref), 2); z1 <- ax(S, dim(ref), 3)
iiF <- rd('z_II_FLEX_FWER_M41.nii.gz') > 0; iiE <- rd('z_II_EXT_FWER_M41.nii.gz') > 0; fE <- rd('z_nMVF_EXT_FWER_M41.nii.gz') > 0
sc  <- readNifti(SC) > 0; psh <- rd('pair_IIflex_vs_Fext_shared.nii.gz'); mask <- ref > 0
cst <- Reduce(`+`, lapply(list.files(file.path(A, 'SMATTS_1mm'), '^Left-.*S-MATT', full.names = TRUE), \(f) readNifti(f) > 0)) > 0
crp <- readNifti(file.path(A, 'SMATTS_1mm', 'Left-CRP-RSTx.nii.gz')) > 0
XL <- c(-62, 30); YL <- c(-75, 45); ZS <- c(16, 28, 34, 42, 47)

slice <- function(zmm, layers) {
  k <- which.min(abs(hz - zmm)); s <- which.min(abs(z1 - zmm))
  ix <- hx >= XL[1] & hx <= XL[2]; iy <- hy >= YL[1] & hy <= YL[2]; jx <- x1 >= XL[1] & x1 <= XL[2]; jy <- y1 >= YL[1] & y1 <= YL[2]
  image(hx[ix], hy[iy], hi[ix, iy, k], col = gray.colors(128, 0.02, 1), axes = FALSE, xlab = '', ylab = '', asp = 1,
        xlim = rev(XL), ylim = YL)                                   # radiological: patient left on image right
  for (L in layers) { m <- L$img[jx, jy, s] * 1
    if (L$type == 'fill') { f <- m; f[f <= 0] <- NA; if (any(!is.na(f))) image(x1[jx], y1[jy], f, col = adjustcolor(L$col, L$alpha), zlim = c(.5, 1.5), add = TRUE) }
    if (L$type == 'line' && any(m > 0)) contour(x1[jx], y1[jy], m, levels = .5, add = TRUE, drawlabels = FALSE, col = L$col, lwd = L$lwd, lty = L$lty)
    if (L$type == 'prob') { f <- m; f[f < .5] <- NA; if (any(!is.na(f))) image(x1[jx], y1[jy], f, col = L$col, zlim = c(.5, 1), add = TRUE) } }
  text(XL[2] - 6, YL[2] - 8, 'R', col = 'black', font = 2, cex = .9); text(XL[1] + 9, YL[2] - 8, 'L', col = 'grey70', font = 2, cex = .9)
  text(mean(XL), YL[1] + 6, paste0('z = ', zmm), col = 'black', font = 2, cex = .85)
}
tracts <- list(list(img = mask, type = 'fill', col = '#39ff14', alpha = .10),
               list(img = cst, type = 'line', col = 'grey25', lwd = 0.8, lty = 1),
               list(img = crp, type = 'line', col = '#e6a800', lwd = 1.0, lty = 1))
row_png <- function(file, layers, legend_items) {
  png(file, width = 2400, height = 640, res = 220, bg = 'black')
  layout(rbind(1:5, 6), heights = c(1, .16)); par(mar = c(.1, .1, .1, .1), bg = 'black')
  for (z in ZS) slice(z, c(tracts, layers))
  par(mar = c(0, 0, 0, 0)); plot.new()
  legend('center', names(legend_items), x.intersp = .6, text.width = NA, col = sapply(legend_items, `[[`, 'col'), lty = sapply(legend_items, `[[`, 'lty'),
         lwd = sapply(legend_items, `[[`, 'lwd'), pch = sapply(legend_items, `[[`, 'pch'), pt.cex = 1.6,
         horiz = TRUE, bty = 'n', text.col = 'white', cex = .8, seg.len = 1.6)
  dev.off()
}
li <- function(col, lty = 0, lwd = 0, pch = 15) list(col = col, lty = lty, lwd = lwd, pch = pch)
row_png(file.path(P, 'A_maps.png'),
        list(list(img = iiF, type = 'fill', col = COL['flex'], alpha = .75), list(img = iiE, type = 'fill', col = COL['ext'], alpha = .9),
             list(img = fE, type = 'line', col = COL['force'], lwd = 2.4, lty = 1), list(img = sc, type = 'line', col = '#8e24aa', lwd = 1.3, lty = 2)),
        list(`Individuation, flexion` = li(COL['flex']), `Individuation, extension` = li(COL['ext']),
             `Strength, extension` = li(COL['force'], 1, 2, NA), `SCCAN (individuation, flexion)` = li('#c77dff', 2, 1.3, NA),
             CST = li('grey75', 1, 1.2, NA), CRP = li('#e6a800', 1, 1.2, NA)))
row_png(file.path(P, 'D_shared.png'),
        list(list(img = psh, type = 'prob', col = colorRampPalette(c('#ff2a00', '#ff8c00', '#ffff00'))(64))),
        list(`P(shared) 0.5` = li('#ff2a00'), `1.0` = li('#ffff00'), CST = li('grey75', 1, 1.2, NA), CRP = li('#e6a800', 1, 1.2, NA)))

# ---- B: structure coverage ----------------------------------------------------------------------------------------
cv <- read.csv(file.path(B, 'structure_coverage_bayesM41.csv')) |> filter(clusters == 'all main clusters')
ST <- c(Superior_Longitudinal_Fasciculus_2_L = 'SLF II', `CST PMd` = 'PMd-CST', `CST M1` = 'M1-CST', `CST PMv` = 'PMv-CST',
        `CST SMA` = 'SMA-CST', `CST S1` = 'S1-CST', `CRP-RSTx` = 'CRP')
MS <- c(II.FLEX.I = 'Individuation, flexion', II.EXT.I = 'Individuation, extension', nMVF.EXT.I = 'Strength, extension')
cvb <- expand.grid(structure = names(ST), measure = names(MS), stringsAsFactors = FALSE) |>
  left_join(cv |> select(structure, measure, pct_tested), by = c('structure', 'measure')) |>
  mutate(pct_tested = coalesce(pct_tested, 0), structure = factor(ST[structure], rev(ST)), measure = factor(MS[measure], MS))
theme_fig <- function() theme_classic(base_size = 8) + theme(axis.text = element_text(colour = 'black', size = 7),
  axis.line = element_line(linewidth = .3), axis.ticks = element_line(linewidth = .3), legend.title = element_blank(),
  legend.text = element_text(size = 7), legend.key.size = unit(.3, 'cm'), legend.position = 'top')
FILL <- c(`Individuation, flexion` = unname(COL['flex']), `Individuation, extension` = unname(COL['ext']), `Strength, extension` = unname(COL['force']))
p_b <- ggplot(cvb, aes(pct_tested, structure, fill = measure)) + geom_col(position = position_dodge(.8), width = .75) +
  scale_fill_manual(values = FILL) + scale_x_continuous(expand = expansion(mult = c(0, .05))) +
  labs(x = '% of the analysed part of the structure', y = NULL) + theme_fig() + guides(fill = guide_legend(nrow = 2))

# ---- C: step-2 pattern probabilities -------------------------------------------------------------------------------
mm <- bind_rows(read.csv(file.path(D, 'pairs_membership_counts_Q1.csv')), read.csv(file.path(D, 'pairs_membership_counts_Q2.csv')))
QL <- c(IIflex_vs_IIext = 'Individuation:\nflexion vs extension', IIflex_vs_Fext = 'Flexion individuation vs\nextension strength',
        IIext_vs_Fext = 'Extension individuation vs\nextension strength')
mc <- mm |> transmute(question, Shared = mean_shared, `First only` = mean_A_only, `Second only` = mean_B_only, None = mean_null) |>
  tidyr::pivot_longer(-question, names_to = 'pattern', values_to = 'p') |>
  mutate(question = factor(QL[question], rev(QL)), pattern = factor(pattern, c('Shared', 'First only', 'Second only', 'None')))
p_c <- ggplot(mc, aes(p, question, fill = pattern)) + geom_col(width = .65, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(p >= .1, sprintf('%.2f', p), '')), position = position_stack(reverse = TRUE, vjust = .5), size = 2.3,
            colour = ifelse(mc$pattern %in% c('Shared', 'Second only'), 'white', 'black')) +
  scale_fill_manual(values = c(Shared = '#d7301f', `First only` = '#fdae6b', `Second only` = '#6a51a3', None = 'grey85')) +
  scale_x_continuous(expand = c(0, 0), breaks = c(0, .5, 1)) +
  labs(x = 'Mean probability per voxel', y = NULL) + theme_fig()

# ---- assemble -------------------------------------------------------------------------------------------------------
img <- function(f) wrap_elements(panel = grid::rasterGrob(png::readPNG(f), interpolate = TRUE))
W <- 180 / 25.4
fig <- img(file.path(P, 'A_maps.png')) / (wrap_elements(full = p_b) | wrap_elements(full = p_c)) / img(file.path(P, 'D_shared.png')) +
  plot_layout(heights = c(1.25, 1.5, 1.25)) + plot_annotation(tag_levels = 'A') & theme(plot.tag = element_text(face = 'bold', size = 10))
ggsave(file.path(O, 'fig4_v3.png'), fig, width = W, height = 7.4, dpi = 300, device = ragg::agg_png, bg = 'white')
ggsave(file.path(O, 'fig4_v3.pdf'), fig, width = W, height = 7.4, device = cairo_pdf)
cat('fig4_v3 written to', O, '\n')

# ---- Supplementary figures (same style): step-1 maps per measure; step-2 pattern maps per pair -------------------------
stack <- function(files, out, h_each = 1.32) {
  f <- Reduce(`/`, lapply(files, img)) + plot_layout(ncol = 1)
  ggsave(out, f, width = W, height = h_each * length(files), dpi = 300, device = ragg::agg_png, bg = 'white')
}
zcol <- function(base) colorRampPalette(c(base, '#ffff66'))(64)
r1 <- list(c('z_II_FLEX_FWER_M41.nii.gz', COL['flex'], 'Individuation, flexion'), c('z_II_EXT_FWER_M41.nii.gz', COL['ext'], 'Individuation, extension'),
           c('z_nMVF_EXT_FWER_M41.nii.gz', COL['force'], 'Strength, extension'))
fs <- character()
for (r in r1) {
  m <- sub('z_(.*)_FWER.*', '\\1', r[1]); f <- file.path(P, paste0('S_step1_', m, '.png'))
  z <- rd(r[1]); v <- z * 0; v[z > 0] <- 0.5 + 0.5 * pmin((z[z > 0] - 3.03) / (4 - 3.03), 1)   # z 3.03..4 -> 0.5..1
  leg <- list(li(r[2]), li('#ffff66'), li('grey75', 1, 1.2, NA), li('#e6a800', 1, 1.2, NA))
  names(leg) <- c(paste0(r[3], ': z = 3.03'), 'z ≥ 4', 'CST', 'CRP')
  row_png(f, list(list(img = v, type = 'prob', col = zcol(r[2]))), leg)
  fs <- c(fs, f)
}
stack(fs, file.path(O, 'figS_vlsm_step1.png'))
pr <- list(IIflex_vs_IIext = c('flexion individuation', 'extension individuation'), IIflex_vs_Fext = c('flexion individuation', 'extension strength'),
           IIext_vs_Fext = c('extension individuation', 'extension strength'))
pc <- list(shared = colorRampPalette(c('#ff2a00', '#ffff00'))(64), A_only = colorRampPalette(c('#007a7a', '#00ffff'))(64),
           B_only = colorRampPalette(c('#5a189a', '#e0aaff'))(64))
for (q in names(pr)) { fs <- character()
  for (p in names(pc)) { f <- file.path(P, sprintf('S_step2_%s_%s.png', q, p))
    lab <- c(shared = 'P(shared)', A_only = paste0('P(', pr[[q]][1], ' only)'), B_only = paste0('P(', pr[[q]][2], ' only)'))[p]
    row_png(f, list(list(img = rd(sprintf('pair_%s_%s.nii.gz', q, p)), type = 'prob', col = pc[[p]])),
            setNames(list(li(pc[[p]][1]), li(pc[[p]][64]), li('grey75', 1, 1.2, NA), li('#e6a800', 1, 1.2, NA)), c(paste(lab, '0.5'), '1.0', 'CST', 'CRP')))
    fs <- c(fs, f) }
  stack(fs, file.path(O, sprintf('figS_vlsm_step2_%s.png', q))) }
cat('supplementary figures written\n')
