# Evaluate `expr` under a collation order, then restore the session's own.
# testthat runs every test under "C".
in_collation <- function(collation, expr) {
  withr::local_collate(collation)
  force(expr)
}

# A collation that sorts "alpha" before "Beta", as most sessions do. Skips the
# test where the platform has none.
word_collation <- function() {
  for (loc in c("en_AU.UTF-8", "en_US.UTF-8", "English_United States.utf8")) {
    sorted <- suppressWarnings(tryCatch(
      in_collation(loc, sort(c("Beta", "alpha"))), error = function(e) NULL
    ))
    if (identical(sorted, c("alpha", "Beta"))) {
      return(loc)
    }
  }
  testthat::skip("no collation that ignores case")
}
