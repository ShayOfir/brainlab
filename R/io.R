# Image I/O and small utilities
# Moved from code/brainlab.R (2026-12).

rn <- function(x){
    #rn: NIfTI obect from NIfTI file
    #Args:
    #  x: NIfTI file
    #Returns:
    #  NIfTI object
    #
    return(oro.nifti::readNIfTI(x, reorient=FALSE))
}

wn <- function(x, nam){
    #wn: Writes NIfTI object into NIfTI file
    #Args:
    #  x: NIfTI object
    #  nam: NIfTI file
    #Returns:
    #  void
    #
    oro.nifti::writeNIfTI(x, nam, gzipped = TRUE)
}

flp <- function(x){
    #flp: Flips brain image right to left and vice versa
    #Args:
    #  x: NIfTI object
    #
    #Returns:
    #  NIfTI object
    #
    return(neurobase::flip_img(x,x = TRUE))
}

modify.pixel.dim <- function (x, index, new.d){
    #modify.pixel.dim: Modifies pixel dimension of NIfTI object
    #Args:
    #  x: NIfTI object
    #  index: index of the pixel dimension to be modified
    #  new.d: new pixel dimension
    #
    #Returns:
    #  NIfTI object

    require(oro.nifti)
	pd <- pixdim(x)
	pd[index+1] <- new.d
	pixdim(x) <- pd
	return(x)

}

decompose_filename <- function (fn){
    #decompose_filename: Decomposes filename into filename and extension
    #Args:
    #       fn: filename
    #
    #Returns:array of string [<filename>, <extension>]
    #
    base_name <- tools::file_path_sans_ext(fn)
    ext <- tools::file_ext(fn)
    if (grepl("\\.gz$", fn)) {
        ext <- paste0(tools::file_ext(base_name), ".", ext)
        base_name <- tools::file_path_sans_ext(base_name)
    }
    return(c(base_name, ext))
}

thres.lesion <- function (lesion, t = 0){
    #thres.lesion: Thresholds lesion
    #Args:
    #  lesion: lesion image
    #  t: threshold (float, 0 - 1)
    #
    #Returns:
    #  new.les: thresholded lesion image
    #
    require(oro.nifti)
    new.les <- lesion
    if (missing(t)){
        t = 0
    }
    new.les[new.les <= t] = 0
    new.les[new.les > t] = 1
    return(new.les)
    
}

get_image_data <- function(img) {
  if (is(img, "antsImage")) {
    as.array(img)
  } else if (is(img, "nifti")) {
    img@.Data
  } else {
    stop("img must be either an oro.nifti or antsImage object.")
  }
}

voxel_volume_cc <- function(nifti_obj) {

  if (is(nifti_obj, "antsImage")) {
    pd <- antsGetSpacing(nifti_obj)[1:3]
    vox_mm3 <- prod(pd)  # ANTsR always uses mm
  } else {
    spatial_unit <- bitwAnd(oro.nifti::xyzt_units(nifti_obj), 7L)
    pd <- oro.nifti::pixdim(nifti_obj)[2:4]
    vox_mm3 <- prod(pd) * switch(as.character(spatial_unit),
      "1" = 1e9,
      "2" = 1,
      "3" = 1e-9,
      1
    )
  }
  vox_mm3 / 1000  # mm^3 -> cc
}

show_info <- function (txt, verbose){
    if (verbose){
        cat(sprintf('%s\n',txt))
    }
}

create.empty.map <- function (from.map)
{
	z <- from.map
	z[TRUE] <- 0
  #browser()
	datatype(z) <- 16 #float
	bitpix(z) <- 32 #32 bits per voxel
	return(z)
}

map_stat <- function(patchimg, stat, out_fn = NULL) {
  statmap <- create.empty.map(patchimg) #patchimg is the output of getUniqueLesionPatches in oro format
  n_patches <- length(stat)
  for (j in 1:n_patches){
    if (stat[j] != 0){
      cat(sprintf('Computing patch %d...\n',j))
      statmap[patchimg == j] <- stat[j]
    }
  }
  if (!is.null(out_fn)){
    wn(abs(statmap), out_fn)
  }
  return(statmap)
}

check_create_dir <- function(output_dir, verbose = TRUE)
 {
  if (!dir.exists(output_dir)) {
    if (verbose) show_info(paste('Creating output directory:', output_dir), verbose)
    dir.create(output_dir, recursive = TRUE)
  }
  return(output_dir)
}

sanitize_filename <- function(name) {
  # Define mappings for operators and symbolic characters
  operator_map <- c(
    ">"  = "[gt]",
    "<"  = "[lt]",
    ">=" = "[ge]",
    "<=" = "[le]",
    "==" = "=",
    "!=" = "[ne]",
    "&"  = "[and]",
    "|"  = "[or]",
    "%in%" = "[in]",
    "*"  = "[star]",
    "+"  = "[plus]",
    "/"  = "",
    "\\" = "",
    "'"  = "",
    "\"" = "" # Remove quotes
  )

  # Reserved filenames on Windows
  reserved_names <- c("CON", "PRN", "AUX", "NUL",
                      paste0("COM", 1:9),
                      paste0("LPT", 1:9))

  cleaned <- trimws(name)

  # Replace operators/symbols using map
  for (op in names(operator_map)) {
    cleaned <- gsub(op, operator_map[op], cleaned, fixed = TRUE)
  }

  # Replace any remaining invalid characters
  cleaned <- gsub("[<>:\"/\\\\|?*]", "_", cleaned)

  # Protect reserved filenames
  if (toupper(cleaned) %in% reserved_names) {
    cleaned <- paste0(cleaned, "_safe")
  }

  return(cleaned)
}

mni.coordinates <- function (coor, x, distance = FALSE)
{
	L <- dim(coor)[1]
	scalar = FALSE
	if (is.null(L)) #scalar
	{
		L <- 1
		scalar = TRUE
	}
	Ncol = 3
	if (distance)
	{
		Ncol = 4
	}
	out.coor <- matrix(nrow= L, ncol = Ncol)
	for (j in 1:L){
		if (scalar){
			xyz <- coor
			}
			else{
				xyz <- coor[j,]
			}
	
		out.coor[j,1:3] = oro.nifti::translateCoordinate(i=xyz, nim = x)
		if (distance) {out.coor[j,4] = sqrt(sum(xyz^2))}
	}
	return(out.coor)
}

