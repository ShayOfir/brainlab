# Small synthetic images (no patient data).
make_nifti <- function(arr) {
  x <- oro.nifti::nifti(array(as.numeric(arr), dim = dim(arr)))
  oro.nifti::pixdim(x)[2:4] <- 1
  x
}

# atlas object: a 2x2 column (index 1) through all 5 slices of a 10x10x5 grid
make_column_atlas <- function() {
  a <- array(0, c(10, 10, 5))
  a[4:5, 4:5, ] <- 1
  list(name = "test", img = make_nifti(a),
       LUT = data.frame(index = 1, Label = "CST", Side = "L", Label_NoSide = "CST"))
}
