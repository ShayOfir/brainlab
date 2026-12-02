# Compatibility loader for old scripts and the MATLAB GUI:
#     source('/shared/code/brainlab.R')
# brainlab is now an R package. This file loads the installed package
# (remotes::install_github("ShayOfir/brainlab")) or, if it is not installed,
# the package source in the repository that contains this file.

local({
  if (requireNamespace("brainlab", quietly = TRUE)) {
    suppressPackageStartupMessages(library(brainlab))
  } else {
    root <- tryCatch(dirname(dirname(normalizePath(sys.frame(1)$ofile))),
                     error = function(e) "/shared")
    if (!file.exists(file.path(root, "DESCRIPTION"))) root <- "/shared"
    pkgload::load_all(root, quiet = TRUE)
  }
})
cat(sprintf("BrainLab pipeline was sourced successfully.\n"))
