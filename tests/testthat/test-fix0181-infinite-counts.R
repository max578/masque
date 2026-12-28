# Inf in a whole-number column stays Inf or takes another real value. It never
# becomes a missing cell, which the clone keeps as in the source.

na_added <- function(d, r, mode = "collaborate") {
  vapply(1:20, function(k) {
    s <- synthetic(mask(d, r, mode = mode, seed = k))
    sum(is.na(s$count))
  }, integer(1L))
}

count_table <- function(count) {
  data.frame(count = count, w = withr::with_seed(1L, stats::rnorm(60L)))
}

test_that("whole numbers with Inf gain no missing cell", {
  for (count in list(
    c(1:58, Inf, Inf), c(1:58, Inf, -Inf), as.numeric(1:60),
    c(1:58, Inf, Inf) + 0.5
  )) {
    d <- count_table(count)
    for (mode in c("local", "collaborate")) {
      r <- propose_roles(d, mode = mode, detect = FALSE)
      expect_identical(r$action[r$col == "count"], "scramble")
      expect_identical(na_added(d, r, mode), integer(20L), info = mode)
    }
  }
})

test_that("a count with Inf drawn once per site gains no missing cell", {
  site <- rep(1:30, each = 3L)
  for (top in c(Inf, 29)) {
    d <- data.frame(
      site = paste0("s", site), count = c(1:28, top, top)[site],
      y = withr::with_seed(1L, stats::rnorm(90L))
    )
    r <- propose_roles(d, mode = "collaborate", detect = FALSE)
    r <- set_role(r, "site", role = "design")
    grain <- recipe(mask(d, r, mode = "collaborate", seed = 1L))@grain[[1L]]
    expect_identical(grain$synthesised, "unit")
    expect_identical(na_added(d, r), integer(20L))
  }
})
