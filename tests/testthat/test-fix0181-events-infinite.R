# An infinite event time has no gap to draw. A noise draw left it on its real
# row while the status moved, so the clone gave the real status back row by row.

never_happened <- function(n = 60L) {
  withr::with_seed(6L, {
    s2 <- stats::rbinom(n, 1L, 0.5)
    t1 <- round(stats::rexp(n, 0.01), 1) + 0.1
    later <- t1 + round(stats::rexp(n, 0.02), 1) + 0.1
    data.frame(
      t1 = t1, s1 = 1L, t2 = ifelse(s2 == 1L, later, Inf), s2 = as.integer(s2)
    )
  })
}
two_events <- list(time = c("t1", "t2"), status = c("s1", "s2"))
mask_events <- function(d, mode = "null") {
  r <- hushed(propose_roles(d, mode = mode, detect = FALSE))
  r <- hushed(set_role(r, names(d), role = "outcome"))
  caught(mask(d, r, mode = mode, seed = 1L, events = two_events))
}

test_that("an infinite event time or status is refused in every mode", {
  d <- never_happened()
  both <- d
  both[1L, c("t1", "t2")] <- Inf
  before <- d
  before$t2 <- d$t1
  before$t1[1L] <- -Inf
  code <- d
  code$t2 <- d$t1
  code$s2 <- ifelse(d$s2 == 1L, Inf, 0)
  for (mode in c("null", "local", "collaborate")) {
    for (x in list(d, both, before, code)) {
      e <- mask_events(x, mode)$error
      expect_s3_class(e, "masque_bad_events_refusal")
      expect_match(said(e), "infinite")
    }
  }
})

test_that("the refusal's advice gives a clone whose times fit the statuses", {
  d <- never_happened()
  expect_match(said(mask_events(d)$error), "last time the row was seen")
  d$t2[d$s2 == 0L] <- d$t1[d$s2 == 0L]
  for (mode in c("null", "local", "collaborate")) {
    s <- synthetic(mask_events(d, mode)$value)
    expect_true(all(is.finite(s$t2)))
    expect_true(all(s$t2 >= s$t1))
    expect_identical(s$t2 == s$t1, s$s2 == 0L)
  }
})

test_that("an ordinary noise column keeps its infinite cells in place", {
  d <- never_happened()
  z <- caught(mask(d, hushed(propose_roles(d, detect = FALSE)), seed = 1L))
  expect_identical(is.infinite(synthetic(z$value)$t2), is.infinite(d$t2))
})
