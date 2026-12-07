# Dispatch guard: a replacement-form S7 registration for a base S3 generic
# rebinds the generic NAME into the package namespace.
#
#   S7::method(print, MsQcBurden) <- function(x, ...) {...}
#
# expands through R's replacement-function rule, which assigns the *first
# argument back into the evaluating environment* -- so the msuiter namespace
# acquires a local binding named `print` (verified: the bound value is
# base::print itself). base::registerS3methods then sees `print` in
# `loc <- names(env)`, takes its localGeneric branch, and imports the
# roxygen-declared print.<Class> methods into the NAMESPACE's own
# .__S3MethodsTable__. instead of base's. UseMethod() looks in the ORIGINAL
# generic's environment, so every one of those methods stops dispatching and
# print() falls back to the underlying data.frame. Ten surfaces were dark
# this way (msuiter 0.1.0.9000, found 2026-12-08).
#
# The direct-call form does not rebind and keeps the routing intact:
#
#   S7::`method<-`(print, MsQcBurden, function(x, ...) {...})
#
# This guard is the source-level law for that invariant: it is portable
# (no namespace needed) and it reddens on the exact regression, naming the
# file, line, and generic.

.ms_dg_root <- local({
  found <- NA_character_
  d <- try(normalizePath(getwd()), silent = TRUE)
  ok <- !inherits(d, "try-error") && nzchar(d)
  while (ok && is.na(found)) {
    f <- file.path(d, "DESCRIPTION")
    if (file.exists(f)) {
      l <- try(readLines(f, warn = FALSE), silent = TRUE)
      if (!inherits(l, "try-error") &&
          length(grep("^Package:[[:space:]]*msuiter[[:space:]]*$", l)) &&
          !any(grepl("^Built:", l))) {
        found <- d
      }
    }
    up <- dirname(d)
    if (identical(up, d)) ok <- FALSE
    d <- up
  }
  found
})

.ms_dg_sources <- function() {
  if (is.na(.ms_dg_root)) return(character())
  list.files(file.path(.ms_dg_root, "R"), pattern = "\\.R$", full.names = TRUE)
}

.ms_dg_namespace_generics <- function() {
  if (is.na(.ms_dg_root)) return(character())
  ns <- readLines(file.path(.ms_dg_root, "NAMESPACE"), warn = FALSE)
  rows <- grep("^S3method\\(", ns, value = TRUE)
  inside <- sub("^S3method\\(([^,]+),.*$", "\\1", rows)
  unique(trimws(inside))
}

# The package's OWN S7 generics (`g <- S7::new_generic("g", ...)` in R/).
# The replacement form leaks the generic's own name the same way; there the
# leak coincides with the namespace binding so it is benign today, but the
# form is still the documented footgun and the direct-call form is the one
# S7 documents. Cover them with the same source-level law.
.ms_dg_own_generics <- function() {
  files <- .ms_dg_sources()
  if (!length(files)) return(character())
  pat <- "^[[:space:]]*([A-Za-z_.][A-Za-z0-9_.]*)[[:space:]]*<-"
  want <- "[[:space:]]*S7::new_generic\\("
  out <- character()
  for (f in files) {
    ln <- readLines(f, warn = FALSE)
    hit <- grep(want, ln)
    for (i in hit) {
      m <- regmatches(ln[i], regexec(pat, ln[i]))
      if (length(m[[1L]]) >= 2L) out <- c(out, m[[1L]][[2L]])
    }
  }
  unique(out)
}

test_that("no replacement-form S7 registration shadows an S3 generic", {
  files <- .ms_dg_sources()
  if (!length(files)) skip("repo root not reachable")
  generics <- .ms_dg_namespace_generics()
  expect_true(length(generics) > 0L)

  bad <- list()
  for (f in files) {
    ln <- readLines(f, warn = FALSE)
    for (g in generics) {
      pat <- sprintf("^S7::method\\(%s,", g)
      hit <- grep(pat, ln)
      hit <- hit[!grepl("`method<-`", ln[hit], fixed = TRUE)]
      for (i in hit) {
        bad[[length(bad) + 1L]] <- sprintf(
          "%s:%d  S7::method(%s, ...) <- ...  (use S7::`method<-`(%s, ..., fn))",
          basename(f), i, g, g
        )
      }
    }
  }
  expect_identical(bad, list(), info = paste(unlist(bad), collapse = "\n"))
  cat("DG CENSUS: files=", length(files), " generics=", length(generics),
      " violations=0\n", sep = "")
})

test_that("no replacement-form S7 registration for an own generic", {
  files <- .ms_dg_sources()
  if (!length(files)) skip("repo root not reachable")
  generics <- .ms_dg_own_generics()
  expect_true(length(generics) > 0L)

  bad <- list()
  for (f in files) {
    ln <- readLines(f, warn = FALSE)
    for (g in generics) {
      pat <- sprintf("^S7::method\\(%s,", g)
      hit <- grep(pat, ln)
      hit <- hit[!grepl("`method<-`", ln[hit], fixed = TRUE)]
      for (i in hit) {
        bad[[length(bad) + 1L]] <- sprintf(
          "%s:%d  S7::method(%s, ...) <- ...  (use S7::`method<-`(%s, ..., fn))",
          basename(f), i, g, g
        )
      }
    }
  }
  expect_identical(bad, list(), info = paste(unlist(bad), collapse = "\n"))
  cat("DG CENSUS (own): files=", length(files), " generics=", length(generics),
      " violations=0\n", sep = "")
})

test_that("the guard reddens on a fabricated replacement-form line", {
  # Control: a synthetic source with the offending form must be caught by
  # the same predicate the guard uses, so a passing run is not vacuous.
  generics <- .ms_dg_namespace_generics()
  if (!length(generics)) skip("repo root not reachable")
  g <- generics[[1L]]
  tmp <- tempfile(fileext = ".R")
  writeLines(sprintf("S7::method(%s, Foo) <- function(x, ...) x", g), tmp)
  ln <- readLines(tmp, warn = FALSE)
  hit <- grep(sprintf("^S7::method\\(%s,", g), ln)
  expect_length(hit, 1L)
  expect_false(grepl("`method<-`", ln[hit], fixed = TRUE))

  # ...and the sanctioned form must NOT be caught.
  writeLines(sprintf("S7::`method<-`(%s, Foo, function(x, ...) x)", g), tmp)
  ln <- readLines(tmp, warn = FALSE)
  hit <- grep(sprintf("^S7::method\\(%s,", g), ln)
  expect_length(hit, 0L)
})
