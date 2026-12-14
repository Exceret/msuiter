# H1 (built-tree docs law, DS-2 US-2..US-5): fail-closed site-tree presence.
#
# The five consumers -- test-site-claim-gate, test-docs-bridge,
# test-scenarios-gallery, test-pkgdown-coherence, test-peer-evidence --
# enforce their built-tree half only when a lane-built site tree is present
# (MSUITER_DS2_SITE_DIR, or docs/dev) and SKIP otherwise. No CI lane both
# built that tree AND exported the path, so every built-tree assertion was
# vacuously green -- which is WHY C1 never surfaced.
#
# The fix is fail-closed, not "build harder": the weekly scheduled.yml `site`
# job is the one lane that really builds docs/dev, so it now exports
# MSUITER_DS2_SITE_DIR together with MSUITER_DS2_SITE_REQUIRED=1. In that lane
# a missing tree is a DEFECT (stop), never a quiet skip. Without the flag (an
# ordinary R CMD check, a per-PR shard with no site) the absence stays an
# honest skip.
#
# This gate targets ONLY the built-tree halves. The line-based US-3 audience
# clause in test-pkgdown-coherence.R deliberately does not depend on the built
# tree and must not consume it.

# TRUE only when a lane has declared the built site tree REQUIRED.
.ms_site_required <- function() {
  nzchar(Sys.getenv("MSUITER_DS2_SITE_REQUIRED", ""))
}

# The one fail-closed absence decision shared by the five consumers. `who`
# names the consumer for the message; call it (in place of the bare skip)
# only after the consumer's .X_site_dir() has returned NA.
.ms_site_absent <- function(who) {
  if (.ms_site_required()) {
    stop(
      msg = paste0(
        "built-tree docs law (",
        who,
        "): MSUITER_DS2_SITE_REQUIRED is set but no lane-built site tree was",
        " found -- the built-tree assertions would be vacuously green.",
        " Refusing the silent skip."
      )
    )
  }
  skip("no lane-built site tree (R CMD check context)")
}
