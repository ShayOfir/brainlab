# Dependence between patch estimates from patient overlap (no outcome data used).
# corr(b_p, b_q) ~= corr of the patch lesion vectors after removing intercept, log TLV and side.
#  (1) global effective number of independent patches: Nyholt (2004) and Li & Ji (2005) from eigenvalues of R
#  (2) per-patch redundancy weights w_p = 1 / sum_q r_pq^2  (sum = effective number of patches)
# Usage: Rscript 17_weights.R <claude_analysis/data> <bvlsm output folder>
a <- commandArgs(TRUE); src <- a[1]; out <- a[2]
beh <- read.csv(file.path(dirname(out), '..', 'vlsm_braincomm_2026', 'behavior.csv'))
tl  <- read.csv(file.path(src, 'TLV.csv'))
pat <- read.csv(file.path(out, 'patches.csv'), colClasses = c(pattern = 'character'))
X   <- sapply(strsplit(pat$pattern, ''), as.numeric)                      # patients x patches
Z   <- cbind(1, scale(log(tl$TLV_cc[match(beh$pcode, tl$pcode)])), ifelse(beh$side == 'R', 0.5, -0.5))
Xr  <- X - Z %*% solve(crossprod(Z), crossprod(Z, X))                      # residualised lesion vectors
Xs  <- sweep(Xr, 2, sqrt(colSums(Xr^2)), '/')                              # unit length -> crossprod = correlation
lam <- eigen(crossprod(t(Xs)), symmetric = TRUE, only.values = TRUE)$values  # nonzero eigenvalues of R (via 45 x 45)
M   <- ncol(Xs); lam_full <- c(lam, rep(0, M - length(lam)))
nyholt <- 1 + (M - 1) * (1 - var(lam_full) / M)
liji   <- sum((lam >= 1) + (lam - floor(lam)))
G  <- crossprod(t(Xs))                                                     # 45 x 45
R2sum <- sapply(seq_len(M), function(p) sum((crossprod(Xs, Xs[, p]))^2))
w <- 1 / R2sum
cat(sprintf('patches %d | rank(R) %d\nM_eff Nyholt %.1f | Li & Ji %.1f\nper-patch weights: sum %.1f, median %.5f, range %.5f-%.5f\n',
            M, sum(lam > 1e-8), nyholt, liji, sum(w), median(w), min(w), max(w)))
cat('share of total weight held by the 10% highest-weight patches:', round(sum(sort(w, TRUE)[1:ceiling(M / 10)]) / sum(w), 2), '\n')
write.csv(data.frame(patch = pat$patch, n_vox = pat$n_vox, n_les = pat$n_les, w = w), file.path(out, 'patch_weights.csv'), row.names = FALSE)
writeLines(sprintf('nyholt,%.2f\nliji,%.2f\nsum_w,%.2f', nyholt, liji, sum(w)), file.path(out, 'meff.csv'))
