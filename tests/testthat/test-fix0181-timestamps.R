# conform_table(types = "auto") turns text into dates when every value is a
# plain date. A text timestamp keeps its time of day.

conformed_when <- function(x) {
  d <- data.frame(when = x, y = seq_along(x) + 0.5)
  conform_table(d, types = "auto", quiet = TRUE)$data$when
}

test_that("a text timestamp keeps its time of day", {
  stamps <- c(
    "2024-05-01 08:10", "2024-05-01 23:40",
    sprintf("2024-05-%02d %02d:%02d", 1:20, (1:20 * 7L) %% 24L,
            (1:20 * 13L) %% 60L)
  )
  for (x in list(stamps, sub(" ", "T", stamps), paste0(stamps, ":30"))) {
    expect_identical(conformed_when(x), x)
    # With repeated values the labels become a factor.
    expect_identical(as.character(conformed_when(c(x, x))), c(x, x))
  }
})

test_that("one timestamp among plain dates leaves the column as text", {
  x <- c("2024-05-01 08:10", as.character(as.Date("2024-05-02") + 0:18))
  expect_identical(conformed_when(x), x)
})

test_that("plain dates are converted and keep every value", {
  days <- as.Date("2024-05-01") + 0:19
  expect_identical(conformed_when(as.character(days)), days)
  expect_identical(
    conformed_when(c("2024-5-1", "2024-5-12")),
    as.Date(c("2024-05-01", "2024-05-12"))
  )
})
