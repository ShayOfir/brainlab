# Residualised BMfast VLSM: individuation beyond strength loss, and strength beyond individuation loss.
#   II.*.R    = residual of II.* on log nMVF.FLEX + log nMVF.EXT
#   nMVF.*.R  = residual of log nMVF.* on II.FLEX + II.EXT
# Patients with both strength values (n = 44). Mirrored lesions, minSubjectsPerVoxel 10%.
# Runs in shayofirgeva/brainlab like 02_vlsm.R.
source('/shared/code/brainlab.R')
set.seed(20261121)
base <- '/shared/data/individuation'
out  <- file.path(base, 'vlsm_braincomm_2026_min10_resid'); dir.create(out, showWarnings = FALSE)
b <- read.csv(file.path(base, 'vlsm_braincomm_2026', 'behavior.csv'))
b <- b[!is.na(b$nMVF.FLEX.I) & !is.na(b$nMVF.EXT.I), ]
lF <- log(pmax(b$nMVF.FLEX.I, 0.01)); lE <- log(pmax(b$nMVF.EXT.I, 0.01))
b$II.FLEX.R   <- resid(lm(b$II.FLEX.I ~ lF + lE))
b$II.EXT.R    <- resid(lm(b$II.EXT.I  ~ lF + lE))
b$nMVF.FLEX.R <- resid(lm(lF ~ b$II.FLEX.I + b$II.EXT.I))
b$nMVF.EXT.R  <- resid(lm(lE ~ b$II.FLEX.I + b$II.EXT.I))
write.csv(b, file.path(out, 'behavior.csv'), row.names = FALSE)
cat('n =', nrow(b), '\n')
plan <- data.frame(method = 'BMfast', multipleComparison = c('none', 'none', 'fdr', 'FWERperm'),
                   pThreshold = c(0.01, 0.05, 0.05, 0.05), nperm = 1000, v = c(1, 1, 1, 10))
perform_LSM(behavior = file.path(out, 'behavior.csv'), filter_cohort = list('pcode > 0'),
            folder = file.path(base, 'norm.lesions.1mm_flipped_left'), analysis_plan = plan,
            output_dir = file.path(out, 'results'),
            dv = c('II.FLEX.R', 'II.EXT.R', 'nMVF.FLEX.R', 'nMVF.EXT.R'),
            lesion_threshold = 0, minSubjectsPerVoxel = '10%')
