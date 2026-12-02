fake_patchinfo <- function(lesmat) list(patchmatrix = lesmat, patchindx = seq_len(ncol(lesmat)),
                                        patchimg.samples = NULL)

test_that("all wrapped LESYMAP methods run (B11)", {
  skip_if_not_installed("LESYMAP")
  set.seed(1)
  lesmat <- matrix(rbinom(30 * 4, 1, 0.4), ncol = 4)
  y <- rnorm(30) - 2 * lesmat[, 1]
  for (m in c("BMfast", "regresfast")) {
    res <- invoke_lesymap_method(m, fake_patchinfo(lesmat), y, "none", 0.05, 100, 1, FALSE)
    expect_true("statistic" %in% names(res), info = m)
    expect_length(res$statistic, 4)
  }
  res <- suppressWarnings(invoke_lesymap_method("chisq", fake_patchinfo(lesmat), as.numeric(y < 0), "none", 0.05, 100, 1, FALSE))
  expect_length(res$statistic, 4)
  expect_error(invoke_lesymap_method("nope", fake_patchinfo(lesmat), y, "none", 0.05, 100, 1, FALSE), "Unknown method")
})

test_that("perform_LSM runs end to end on synthetic lesions (B5-B10)", {
  skip_if_not_installed("LESYMAP")
  skip_if_not_installed("ANTsR")
  set.seed(2)
  les_dir <- tempfile("lesions"); dir.create(les_dir)
  out_dir <- tempfile("vlsm")
  n <- 24
  ids <- sprintf("s%02d", 1:n)
  score <- numeric(n)
  for (i in 1:n) {
    a <- array(0, c(12, 12, 6))
    hit <- i %% 2 == 0                                  # half the patients lesion the "critical" block
    if (hit) a[3:5, 3:5, 2:4] <- 1 else a[8:10, 8:10, 2:4] <- 1
    a[sample(6:7, 1), 6:7, 3] <- 1                      # some variability
    score[i] <- rnorm(1, if (hit) 5 else 10, 1)
    if (i != n) oro.nifti::writeNIfTI(make_nifti(a), file.path(les_dir, ids[i]))   # last patient: no lesion file (B7)
  }
  beh <- data.frame(id = ids, score = score, stringsAsFactors = FALSE)   # ID column not called 'pcode' (B10)
  plan <- data.frame(method = "BMfast", multipleComparison = "none", pThreshold = 0.05,
                     v = 1, dv = "score", stringsAsFactors = FALSE)       # dv only in the plan (B5)
  expect_warning(
    perform_LSM(behavior = beh, filter_cohort = list("score > -100"), folder = les_dir,
                analysis_plan = plan, output_dir = out_dir, subject_column = "id",
                minSubjectsPerVoxel = 3, verbose = FALSE),                 # count, not % (B9)
    "without a lesion file")
  res_files <- list.files(out_dir, recursive = TRUE)
  expect_true(any(grepl("stat", res_files)))
  # nothing written into the lesion folder (B6)
  expect_setequal(list.files(les_dir, recursive = TRUE), paste0(ids[-n], ".nii.gz"))
})
