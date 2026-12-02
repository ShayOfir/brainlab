test_that("thres.lesion binarises at t", {
  x <- make_nifti(array(c(0, 0.2, 0.6, 1), c(2, 2, 1)))
  expect_equal(c(thres.lesion(x, 0.5)@.Data), c(0, 0, 1, 1))
})

test_that("decompose_filename handles .nii.gz", {
  expect_equal(decompose_filename("a/b.nii.gz"), c("a/b", "nii.gz"))
  expect_equal(decompose_filename("b.hdr"), c("b", "hdr"))
})

test_that("get_subj_threshold accepts percentages and counts (B9)", {
  expect_equal(get_subj_threshold("10%"), 0.1)
  expect_equal(get_subj_threshold(4, n_lesions = 40), 0.1)
  expect_error(get_subj_threshold(4), "n_lesions")
  expect_error(get_subj_threshold("10"), "%")
})

test_that("sanitize_filename removes operators", {
  expect_false(grepl("[<>|*]", sanitize_filename("FMA >= 10 & side == 'L'")))
})

test_that("atlas_dir follows option, then env var", {
  withr_opt <- options(brainlab.atlas_dir = "X:/atlases/")
  on.exit(options(withr_opt))
  expect_equal(atlas_dir(), "X:/atlases")
  options(brainlab.atlas_dir = NULL)
  Sys.setenv(BRAINLAB_ATLAS_DIR = "Y:/a")
  on.exit(Sys.unsetenv("BRAINLAB_ATLAS_DIR"), add = TRUE)
  expect_equal(atlas_dir(), "Y:/a")
})

test_that("atlas_file returns local files and fails cleanly without download", {
  d <- tempfile("atlases"); dir.create(d)
  writeLines("atlas.name", file.path(d, "atlas_list.csv"))
  old <- options(brainlab.atlas_dir = d); on.exit(options(old))
  expect_equal(atlas_file("atlas_list.csv"), file.path(d, "atlas_list.csv"))
  expect_error(atlas_file("nope.nii.gz", download = FALSE), "not found")
})
