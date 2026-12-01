# Lesion patches for the Bayesian VLSM: voxels lesioned in exactly the same patients form one patch.
# Same voxel inclusion as the 10% VLSM: lesioned in >= 5 and spared in >= 5 of the 45 patients.
# Runs in shayofirgeva/brainlab with -v Repo/brainlab:/shared.
# Output (data/individuation/vlsm_braincomm_2026_min10/bvlsm/):
#   patches.csv      patch, n_vox, n_les, pattern (45-character 0/1 string, patients in behavior.csv order)
#   patch_img.nii.gz voxel -> patch id (0 = not tested), to map patch results back to the brain
suppressMessages(library(ANTsR))
base <- '/shared/data/individuation'
out  <- file.path(base, 'vlsm_braincomm_2026_min10', 'bvlsm'); dir.create(out, showWarnings = FALSE, recursive = TRUE)
beh  <- read.csv(file.path(base, 'vlsm_braincomm_2026', 'behavior.csv'))
f    <- file.path(base, 'norm.lesions.1mm_flipped_left', paste0(beh$pcode, '.nii.gz'))
ref  <- antsImageRead(f[1])
M    <- sapply(f, function(x) as.vector(as.array(antsImageRead(x)) > 0))   # voxels x patients, binarised at > 0
n    <- ncol(M); s <- rowSums(M)
keep <- which(s >= 5 & s <= n - 5)
cat('patients', n, '| tested voxels', length(keep), '\n')
key  <- apply(M[keep, , drop = FALSE], 1, function(r) paste(as.integer(r), collapse = ''))
u    <- unique(key); id <- match(key, u)
cnt  <- tabulate(id, length(u))
pat  <- data.frame(patch = seq_along(u), n_vox = cnt, n_les = sapply(u, function(k) sum(utf8ToInt(k) == 49L)), pattern = u)
write.csv(pat, file.path(out, 'patches.csv'), row.names = FALSE)
img <- array(0, dim(ref)); img[keep] <- id
antsImageWrite(as.antsImage(img, reference = ref), file.path(out, 'patch_img.nii.gz'))
cat('patches', nrow(pat), '| median voxels per patch', median(cnt), '| lesioned patients per patch', paste(range(pat$n_les), collapse = '-'), '\n')
