test_that("trapz_over_slices integrates on the full, gap-free grid", {
  # values on slices 1 and 5 only: two triangles of area 0.5 (a naive trapz would give 4)
  expect_equal(trapz_over_slices(c(1, 5), c(1, 1), n_slices = 5), 1)
  expect_equal(trapz_over_slices(integer(0), numeric(0), 5), 0)
})

test_that("compute_CST_LL gives hand-computed values", {
  atlas <- make_column_atlas()
  les <- array(0, c(10, 10, 5)); les[4, 4:5, 3] <- 1        # 2 of 4 tract voxels in slice 3
  res <- compute_CST_LL(make_nifti(les), list(L = list(all = atlas)), side = "L",
                        template = "all", verbose = FALSE)
  expect_equal(res$total_pct, 2 / 20 * 100)                 # 2 of 20 tract voxels
  expect_equal(res$max_pct, 50)
  expect_equal(res$max_weighted, 2)                         # 2 * max_area 4 / slice_area 4
  expect_equal(res$total_weighted, 2)                       # triangle over slices 2..4
  expect_equal(res$max_area, 4)
})

test_that("compute_slice_overlap refuses mismatched grids", {
  atlas <- make_column_atlas()
  expect_error(compute_slice_overlap(atlas, make_nifti(array(0, c(10, 10, 4)))), "different grids")
})

test_that("compute_ROI_lesion_load reports the lesioned fraction", {
  atlas <- make_column_atlas()
  les <- array(0, c(10, 10, 5)); les[4:5, 4:5, 1] <- 1
  out <- compute_ROI_lesion_load(atlas, make_nifti(les))
  expect_equal(out$lesion_voxels, 4)
  expect_equal(out$lesion_frac, 4 / 20)
})
