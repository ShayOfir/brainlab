# Level 1 of the Bayesian VLSM: the joint 4-outcome model (bvlsm.stan) fitted to every lesion patch.
# Prior on the lesion effects is near flat (SD 5) so that each patch's posterior approximates its likelihood;
# shrinkage across patches is done properly at level 2 (bvlsm_level2.stan).
# Outcomes (index finger, session averages, each standardised): II.FLEX, II.EXT, log nMVF.FLEX, log nMVF.EXT.
# Covariates: log total lesion volume (standardised), side. Patients only, hemispheres pooled (mirrored lesions).
# Resumable: finished chunks are kept in level1_chunks/.
# Usage (local R, cmdstanr): Rscript 11_level1.R <claude_analysis/data> <bvlsm output folder> [workers] [behavior.csv] [finger suffix]
#   defaults: <out>/../../vlsm_braincomm_2026/behavior.csv and suffix I (index finger)
suppressMessages({library(cmdstanr); library(parallel)})
a    <- commandArgs(TRUE)
src  <- a[1]; out <- a[2]; W <- if (length(a) >= 3) as.integer(a[3]) else 10
here <- dirname(normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value = TRUE))))
beh  <- read.csv(if (length(a) >= 4) a[4] else file.path(dirname(out), '..', 'vlsm_braincomm_2026', 'behavior.csv'))
fg   <- if (length(a) >= 5) a[5] else 'I'; col <- function(x) beh[[paste0(x, '.', fg)]]
tl   <- read.csv(file.path(src, 'TLV.csv'))
pat  <- read.csv(file.path(out, 'patches.csv'), colClasses = c(pattern = 'character'))
N    <- nrow(beh)
Y    <- cbind(col('II.FLEX'), col('II.EXT'), log(col('nMVF.FLEX')), log(col('nMVF.EXT'))); stopifnot(ncol(Y) == 4)
Y    <- scale(Y)
mis  <- which(is.na(Y), arr.ind = TRUE); Y[is.na(Y)] <- 0
tlv  <- as.vector(scale(log(tl$TLV_cc[match(beh$pcode, tl$pcode)]))); stopifnot(!anyNA(tlv))
side <- ifelse(beh$side == 'R', 0.5, -0.5)
base <- list(N = N, K = 4, Y = Y, N_mis = nrow(mis), mis_row = as.array(mis[, 1]), mis_col = as.array(mis[, 2]),
             tlv = tlv, side = side, J = 1, C = matrix(c(1, -1, 0, 0), 1), prior_beta_sd = 5, skip_likelihood = 0)
stopifnot(all(nchar(pat$pattern) == N))
mod  <- cmdstan_model(file.path(here, 'bvlsm.stan'), quiet = TRUE)        # compile once
exe  <- mod$exe_file()

chunks <- split(pat$patch, ceiling(seq_along(pat$patch) / 50))
cdir   <- file.path(out, 'level1_chunks'); dir.create(cdir, showWarnings = FALSE)
todo   <- which(!file.exists(file.path(cdir, sprintf('chunk_%04d.rds', seq_along(chunks)))))
cat(sprintf('%d patches in %d chunks; %d chunks to do; %d workers\n', nrow(pat), length(chunks), length(todo), W))

fit_chunk <- function(ci) {
  m <- cmdstanr::cmdstan_model(exe_file = exe)
  td <- tempfile('l1_'); dir.create(td)
  res <- lapply(chunks[[ci]], function(p) {
    d <- base; d$L <- as.numeric(strsplit(pat$pattern[p], '')[[1]])
    f <- m$sample(d, chains = 2, parallel_chains = 1, iter_warmup = 500, iter_sampling = 1000, refresh = 0,
                  show_messages = FALSE, show_exceptions = FALSE, seed = 20261121 + p, output_dir = td)
    B <- f$draws('beta', format = 'matrix')
    s <- posterior::summarise_draws(B, 'rhat', 'ess_bulk')
    out <- list(patch = p, b = colMeans(B), S = cov(B), rhat = max(s$rhat), ess = min(s$ess_bulk),
                div = sum(f$diagnostic_summary(quiet = TRUE)$num_divergent))
    unlink(f$output_files()); out })
  unlink(td, recursive = TRUE)
  saveRDS(res, file.path(cdir, sprintf('chunk_%04d.rds', ci)))
  ci
}
if (length(todo)) {
  cl <- makeCluster(W)
  clusterExport(cl, c('exe', 'chunks', 'base', 'pat', 'cdir'))
  t0 <- Sys.time()
  done <- 0
  for (batch in split(todo, ceiling(seq_along(todo) / W))) {
    parLapply(cl, batch, fit_chunk); done <- done + length(batch)
    el <- as.numeric(difftime(Sys.time(), t0, units = 'mins'))
    cat(sprintf('%s  %d/%d chunks  %.1f min elapsed, ~%.0f min left\n', format(Sys.time(), '%H:%M'), done, length(todo),
                el, el / done * (length(todo) - done)))
  }
  stopCluster(cl)
}
r <- do.call(c, lapply(list.files(cdir, full.names = TRUE), readRDS))
saveRDS(r, file.path(out, 'level1.rds'))
d <- data.frame(patch = sapply(r, `[[`, 'patch'), rhat = sapply(r, `[[`, 'rhat'), ess = sapply(r, `[[`, 'ess'), div = sapply(r, `[[`, 'div'))
cat(sprintf('level 1 done: %d patches | max Rhat %.3f | min ESS %.0f | patches with divergences %d\n',
            nrow(d), max(d$rhat), min(d$ess), sum(d$div > 0)))
