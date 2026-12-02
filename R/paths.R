# Atlas folder and on-demand atlas files.
#
# Atlases are not installed with the package. atlas_dir() says where they live:
#   1. option  brainlab.atlas_dir        (options(brainlab.atlas_dir = "D:/atlases"))
#   2. env var BRAINLAB_ATLAS_DIR
#   3. /shared/Templates_Atlases         (the brainlab Docker container, backward compatible)
#   4. a per-user cache folder           (~/.brainlab/Templates_Atlases)
# atlas_file() returns the path of one file in that folder and downloads it first
# when it is missing, from getOption("brainlab.atlas_url") (default: the
# Templates_Atlases folder of the brainlab GitHub repository).

.brainlab_default_atlas_url <- "https://raw.githubusercontent.com/ShayOfir/brainlab/main/Templates_Atlases"

atlas_dir <- function() {
  d <- getOption("brainlab.atlas_dir", "")
  if (!nzchar(d)) d <- Sys.getenv("BRAINLAB_ATLAS_DIR", "")
  if (!nzchar(d) && dir.exists("/shared/Templates_Atlases")) d <- "/shared/Templates_Atlases"
  if (!nzchar(d)) d <- file.path(path.expand("~"), ".brainlab", "Templates_Atlases")
  sub("[/\\\\]+$", "", d)
}

atlas_file <- function(fn, download = getOption("brainlab.atlas_download", TRUE), verbose = TRUE) {
  fn <- sub("^[/\\\\]+", "", fn)
  path <- file.path(atlas_dir(), fn)
  if (file.exists(path)) return(path)
  if (!isTRUE(download)) {
    stop(sprintf("Atlas file '%s' not found in %s (downloads disabled).", fn, atlas_dir()))
  }
  fetch_atlas_file(fn, verbose = verbose)
}

fetch_atlas_file <- function(fn, verbose = TRUE) {
  base <- getOption("brainlab.atlas_url", .brainlab_default_atlas_url)
  url  <- paste0(sub("/+$", "", base), "/", utils::URLencode(fn))
  dest <- file.path(atlas_dir(), fn)
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  show_info(sprintf("Downloading atlas file %s ...", fn), verbose)
  tmp <- paste0(dest, ".part")
  ok <- tryCatch(utils::download.file(url, tmp, mode = "wb", quiet = !verbose) == 0,
                 error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok || !file.exists(tmp) || file.size(tmp) == 0) {
    unlink(tmp)
    stop(sprintf("Could not download atlas file '%s' from %s. Put it in %s or set options(brainlab.atlas_dir = ...).",
                 fn, url, atlas_dir()))
  }
  file.rename(tmp, dest)
  dest
}

# Temporary NIfTI paths (replace the fixed names 'tmp', 'tmp.x', ... that were written
# into the working directory and collided between parallel runs).
tmp_nii <- function(stem = "tmp") {
  file.path(tempdir(), paste0(stem, "_", basename(tempfile("")), ".nii.gz"))
}
