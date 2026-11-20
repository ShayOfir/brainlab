# Mass-univariate VLSM for the Brain Communications finger-individuation paper.
# Runs inside shayofirgeva/brainlab with -v Repo/brainlab:/shared and
# -v Docker/Shared/Templates_Atlases:/shared/Templates_Atlases.
source('/shared/code/brainlab.R')
set.seed(20261118)
# Usage: Rscript 02_vlsm.R [minSubjectsPerVoxel] [output folder name]   (defaults: 20% vlsm_braincomm_2026)
a    <- commandArgs(TRUE)
MINS <- if (length(a) >= 1) a[1] else '20%'
base <- '/shared/data/individuation'
out  <- file.path(base, if (length(a) >= 2) a[2] else 'vlsm_braincomm_2026')
dir.create(out, showWarnings = FALSE)
if (!file.exists(file.path(out, 'behavior.csv')))
  file.copy(file.path(base, 'vlsm_braincomm_2026', 'behavior.csv'), out)

plan <- data.frame(
  method             = rep(c('BMfast', 'ttest'), each = 3),
  multipleComparison = rep(c('none', 'fdr', 'FWERperm'), 2),
  pThreshold         = rep(c(0.01, 0.05, 0.05), 2),
  nperm              = 1000,
  v                  = rep(c(1, 1, 10), 2))
# optional 3rd argument: uncorrected p only (BMfast, no FDR / FWERperm re-run)
if (length(a) >= 3) plan <- data.frame(method = 'BMfast', multipleComparison = 'none', pThreshold = as.numeric(a[3]), nperm = 1000, v = 1)

run <- function(filter, dv) perform_LSM(
  behavior            = file.path(out, 'behavior.csv'),
  filter_cohort       = list(filter),
  folder              = file.path(base, 'norm.lesions.1mm_flipped_left'),  # all 45 lesions at x < 0 (the _flipped folder is flipped to the RIGHT)
  analysis_plan       = plan,
  output_dir          = file.path(out, 'results'),
  dv                  = dv,
  lesion_threshold    = 0,
  minSubjectsPerVoxel = MINS)

run('pcode > 0',            c('II.FLEX.I', 'II.EXT.I'))       # n = 45
run('!is.na(nMVF.FLEX.I)',  c('nMVF.FLEX.I', 'nMVF.EXT.I'))   # n = 44 (102: no non-paretic MVC)
writeLines(capture.output(sessionInfo()), file.path(out, 'sessionInfo.txt'))
