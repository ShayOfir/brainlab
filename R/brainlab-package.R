# brainlab: lesion pre-processing, lesion load and lesion-symptom mapping.
# (c) Shay Ofir-Geva, 2020-2026. GPL-3.
#
# Modules:
#   io.R          image I/O and small utilities
#   paths.R       atlas folder, on-demand atlas files, temp files
#   preprocess.R  ANALYZE -> NIfTI, 8-bit CT, skull stripping, normalisation, healing, flipping, overlap maps
#   atlas.R       atlas registry, S-MATT / HCPA CST atlases, ROI reports
#   lesion_load.R CST / ROI lesion load (validated against Williamson 2026 / pyLesionLoad)
#   lsm.R         lesion-symptom mapping (LESYMAP wrapper)
#   report.R      cluster reports
#   files.R       file renaming helpers
#
# Heavy dependencies (ANTsR, extrantsr, LESYMAP, fslr + FSL) run in the brainlab
# Docker image (R 3.6): do not use the native pipe |> or \(x) lambdas in this package.

.onAttach <- function(libname, pkgname) {
  packageStartupMessage("brainlab ", utils::packageVersion("brainlab"),
                        " | atlases: ", atlas_dir())
}
