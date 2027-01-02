library(testthat)
library(masque)

# CRAN limits the check time, so the regression files (test-fix*) run where
# NOT_CRAN is set, as on GitHub Actions.
if (identical(Sys.getenv("NOT_CRAN"), "true")) {
  test_check("masque")
} else {
  test_check("masque", filter = "^(?!fix)", perl = TRUE)
}
