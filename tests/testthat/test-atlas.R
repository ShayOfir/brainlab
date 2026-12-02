test_that("report.ROIs gives the extent per region (B4)", {
  a <- array(0, c(6, 6, 2)); a[1:2, 1:2, 1] <- 1; a[4:5, 4:5, 1] <- 2
  atlas <- list(img = make_nifti(a), LUT = data.frame(index = 1:2, Label = c("R1", "R2")))
  les <- array(0, c(6, 6, 2)); les[1, 1:2, 1] <- 1
  out <- report.ROIs(atlas, make_nifti(les))
  expect_equal(out$nVoxelsAbove0[out$index == 1], 2)
  expect_equal(out$Extent.NonZero[out$index == 1], 50)
  # q.thres no longer takes the quantile of a logical vector
  expect_silent(report.ROIs(atlas, make_nifti(les), q.thres = 0.5))
})
