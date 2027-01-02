# A clone keeps the correlation of 0/1 columns and other columns of few values.
# The copula's normal draw is cut into those values, which weakened it.

pair_source <- function(n = 2000L) {
  withr::with_seed(20261228L, {
    z1 <- stats::rnorm(n)
    data.frame(
      z1 = z1, z2 = 0.8 * z1 + 0.6 * stats::rnorm(n), e = stats::rnorm(n)
    )
  })
}

# Expect the mean correlation of `k` clones to lie within 0.03 of the source,
# plus four Monte Carlo standard errors.
expect_kept <- function(a, b, mode, k = 40L) {
  d <- data.frame(a = a, b = b)
  r <- propose_roles(d, mode = mode, detect = FALSE)
  stopifnot(r$action == "scramble")
  got <- vapply(seq_len(k), function(seed) {
    # A flag beside a measurement it decides is refused by the whole-row check.
    s <- synthetic(suppressWarnings(
      mask(d, r, mode = mode, seed = seed), classes = "masque_high_leakage"
    ))
    stats::cor(s$a, s$b)
  }, numeric(1L))
  off <- abs(mean(got) - stats::cor(a, b))
  expect_lt(off, 0.03 + 4 * stats::sd(got) / sqrt(k))
}

test_that("the correlation of two 0/1 columns is kept", {
  s <- pair_source()
  for (mode in c("local", "collaborate")) {
    expect_kept(as.integer(s$z1 > 0), as.integer(s$z2 > 0), mode)
    expect_kept(as.integer(s$z1 > 0), as.integer(s$z2 < 0), mode)
    expect_kept(as.integer(s$z1 > 1.6), as.integer(s$z2 > 1.6), mode)
  }
})

test_that("a 0/1 column and a measurement keep theirs", {
  s <- pair_source()
  a <- as.integer(s$z1 > 0)
  for (shift in c(1, 6)) {
    expect_kept(a, shift * a + s$e, "collaborate")
  }
})

test_that("scores from 1 to 5 and two measurements keep theirs", {
  s <- pair_source()
  score <- function(z) as.integer(cut(z, c(-Inf, -1, -0.3, 0.4, 1.2, Inf)))
  expect_kept(score(s$z1), score(s$z2), "local")
  expect_kept(s$z1, s$z2, "local")
  expect_kept(s$z1, s$z2, "collaborate")
})

test_that("0/1 columns drawn once per site keep theirs", {
  s <- pair_source(400L)
  site <- rep(seq_len(400L), each = 3L)
  d <- data.frame(
    site = paste0("s", site), a = as.integer(s$z1 > 0)[site],
    b = as.integer(s$z2 > 0)[site],
    y = withr::with_seed(1L, stats::rnorm(1200L))
  )
  r <- set_role(
    propose_roles(d, mode = "local", detect = FALSE), "site", role = "design"
  )
  got <- vapply(1:40, function(seed) {
    m <- mask(d, r, mode = "local", seed = seed)
    expect_identical(recipe(m)@grain[[1L]]$synthesised, "unit")
    u <- as.data.frame(synthetic(m))[!duplicated(d$site), ]
    stats::cor(u$a, u$b)
  }, numeric(1L))
  off <- abs(mean(got) - stats::cor(s$z1 > 0, s$z2 > 0))
  expect_lt(off, 0.03 + 4 * stats::sd(got) / sqrt(40))
})

test_that("the latent correlation of a median split follows the sine law", {
  # Two halves with correlation r come from a normal pair with sin(r * pi / 2).
  for (r in c(-0.9, -0.3, 0.1, 0.6, 0.9)) {
    same <- round(1000 * (1 + r) / 2)
    a <- rep(c(0, 1), each = 1000L)
    b <- c(rep(c(0, 1), c(same, 1000L - same)), rep(c(1, 0), c(same, 1000L - same)))
    z <- cbind(a, b)
    got <- .untie_correlation(stats::cor(z), z, c(TRUE, TRUE), c(FALSE, FALSE))
    expect_equal(got[1L, 2L], sin(r * pi / 2), tolerance = 0.01)
  }
})

test_that("the latent correlation is never below the observed one", {
  x <- withr::with_seed(5L, {
    base <- stats::rnorm(300L)
    cbind(
      flag = as.numeric(base > 1), copy = as.numeric(base > 1),
      reverse = as.numeric(base <= 1), score = round(base),
      rare = as.numeric(base + stats::rnorm(300L) > 2.5), base = base
    )
  })
  r <- stats::cor(x)
  got <- .untie_correlation(
    r, x, tied = colnames(x) != "base", skip = rep(FALSE, ncol(x))
  )
  expect_true(all(abs(got) >= abs(r) - 1e-6))
  expect_true(all(abs(got) <= 1 + 1e-6))
  expect_true(all(sign(got) == sign(r)))
  expect_identical(got, t(got))
  expect_equal(got["flag", "copy"], 1)
  expect_equal(got["flag", "reverse"], -1)
})
