# H1 (built-tree docs law) helper arms: prove the fail-closed gate FIRES when
# a lane declares the site tree REQUIRED and stays an honest skip otherwise.
# Mirrors the run-testthat-shard self-test convention: a control that never
# fires is a defect, so both arms are asserted.

test_that("H1 .ms_site_required reads the REQUIRED flag", {
  old <- Sys.getenv("MSUITER_DS2_SITE_REQUIRED", unset = NA_character_)
  on.exit(
    if (is.na(old)) {
      Sys.unsetenv("MSUITER_DS2_SITE_REQUIRED")
    } else {
      Sys.setenv(MSUITER_DS2_SITE_REQUIRED = old)
    },
    add = TRUE
  )

  Sys.unsetenv("MSUITER_DS2_SITE_REQUIRED")
  expect_false(.ms_site_required())

  Sys.setenv(MSUITER_DS2_SITE_REQUIRED = "1")
  expect_true(.ms_site_required())
})

test_that("H1 .ms_site_absent is fail-closed when the lane requires the tree", {
  old <- Sys.getenv("MSUITER_DS2_SITE_REQUIRED", unset = NA_character_)
  on.exit(
    if (is.na(old)) {
      Sys.unsetenv("MSUITER_DS2_SITE_REQUIRED")
    } else {
      Sys.setenv(MSUITER_DS2_SITE_REQUIRED = old)
    },
    add = TRUE
  )

  # REQUIRED + no tree => a DEFECT, never a silent skip.
  Sys.setenv(MSUITER_DS2_SITE_REQUIRED = "1")
  expect_error(
    .ms_site_absent("unit-probe"),
    regexp = "vacuously green",
    fixed = TRUE
  )

  # Not required => an honest skip, observed as a skip condition (not a stop).
  Sys.unsetenv("MSUITER_DS2_SITE_REQUIRED")
  cond <- tryCatch(
    {
      .ms_site_absent("unit-probe")
      NULL
    },
    skip = function(c) c,
    error = function(c) c
  )
  expect_s3_class(cond, "skip")
})
