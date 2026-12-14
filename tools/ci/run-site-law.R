#!/usr/bin/env Rscript
# H1 built-tree docs law driver (DS-2 US-2..US-5).
#
# The five built-tree consumers skip when no lane-built site tree is present.
# The weekly scheduled.yml `site` job is the one lane that really builds
# docs/dev, so this driver is invoked there after pkgdown::build_site():
# it REQUIRES the tree (MSUITER_DS2_SITE_REQUIRED=1) and runs exactly the five
# consumer files against it. A missing tree is a DEFECT (the helper gate
# stops), never a vacuous skip.
#
# usage: run-site-law.R --site=<dir> [--root=<dir>]
#   --site  the lane-built site tree (normally docs/dev). Defaults to
#           MSUITER_DS2_SITE_DIR, then docs/dev.

.args <- local({
  ca <- try(commandArgs(trailingOnly = TRUE), silent = TRUE)
  if (inherits(ca, "try-error")) {
    ca <- character()
  }
  ca <- as.character(ca)
  ca <- ca[nzchar(ca)]
  seps <- which(ca == "--args")
  if (length(seps)) {
    ca <- ca[(seps[1L] + 1L):length(ca)]
  }
  ca
})
.kv <- function(flag, default) {
  hit <- grep(paste0("^--?", flag, "="), .args)
  if (length(hit) == 0L) {
    default
  } else {
    sub(paste0("^--?", flag, "="), "", .args[hit[1L]])
  }
}

root <- .kv("root", getwd())
if (!file.exists(file.path(root, "DESCRIPTION"))) {
  root <- local({
    p <- normalizePath(getwd())
    while (!file.exists(file.path(p, "DESCRIPTION"))) {
      up <- dirname(p)
      if (identical(up, p)) {
        quit(status = 2L)
      }
      p <- up
    }
    p
  })
}

site <- .kv(
  "site",
  Sys.getenv("MSUITER_DS2_SITE_DIR", file.path(root, "docs", "dev"))
)
if (!dir.exists(site)) {
  # Fail LOUD here too: the driver was asked to prove a tree that is absent.
  cat(
    paste0("run-site-law: DEFECT site tree absent: ", site, "\n"),
    sep = "",
    file = stderr()
  )
  quit(status = 1L)
}
site <- normalizePath(site)
Sys.setenv(MSUITER_DS2_SITE_DIR = site, MSUITER_DS2_SITE_REQUIRED = "1")

# The five built-tree consumers plus the helper's own firing-control arms.
roster <- c(
  "site-claim-gate",
  "docs-bridge",
  "scenarios-gallery",
  "pkgdown-coherence",
  "peer-evidence",
  "site-law-helper"
)
filter <- paste(roster, collapse = "|")

if (
  !requireNamespace("testthat", quietly = TRUE) ||
    !requireNamespace("pkgload", quietly = TRUE)
) {
  cat(
    "run-site-law: DEFECT testthat/pkgload unavailable\n",
    sep = "",
    file = stderr()
  )
  quit(status = 2L)
}
suppressWarnings(suppressMessages(
  pkgload::load_all(root, quiet = TRUE, export_all = TRUE)
))
library(testthat)
old <- getwd()
setwd(root)
on.exit(setwd(old), add = TRUE)

res <- test_dir(
  file.path(root, "tests", "testthat"),
  filter = filter,
  stop_on_failure = FALSE,
  reporter = "summary"
)
df <- as.data.frame(res)
ran <- sum(df$passed) + sum(df$failed)
if (ran < 1L) {
  # Vacuous-green ban: a face that ran no test gates nothing.
  cat(
    "run-site-law: DEFECT zero site-law tests ran\n",
    sep = "",
    file = stderr()
  )
  quit(status = 1L)
}
failed <- sum(df$failed)
cat(
  paste0(
    "SITE-LAW: site=",
    site,
    " tests=",
    ran,
    " failed=",
    failed,
    " skipped=",
    sum(df$skipped),
    "\n"
  ),
  sep = ""
)
quit(status = if (failed > 0L) 1L else 0L)
