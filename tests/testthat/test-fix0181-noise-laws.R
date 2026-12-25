# The three promises of a default clone's draws: numbers stay inside the 1st to
# 99th percentile, categories are uniform, standard draws read only the type.

quiet_masque <- function(expr) suppressMessages(suppressWarnings(expr))

noise_clone <- function(df, ...) {
  roles <- propose_roles(df, detect = FALSE)
  quiet_masque(synthetic(mask(df, roles, mode = "null", ...)))
}

test_that("an extreme value never reaches the clone", {
  v <- withr::with_seed(1L, c(-500, stats::rnorm(298L, 5), 500))
  df <- data.frame(b = rep(1:3, 100L), v = v)
  p <- stats::quantile(v, c(0.01, 0.99), names = FALSE)
  expect_true(p[1L] > 0 && p[2L] < 10)
  drawn <- unlist(lapply(1:20, function(s) noise_clone(df, seed = s)$v))
  expect_gte(min(drawn), p[1L])
  expect_lte(max(drawn), p[2L])
})

test_that("a rare level is as common in the clone as any other", {
  df <- data.frame(
    b = rep(1:4, 100L),
    group = rep(c("rare", "common"), c(8L, 392L)),
    grade = factor(rep(c("low", "mid", "high"), c(4L, 16L, 380L)))
  )
  m <- quiet_masque(mask(df, propose_roles(df, detect = FALSE), seed = 2L))
  # Five standard errors of a share over 400 uniform draws.
  for (col in c("group", "grade")) {
    share <- prop.table(table(synthetic(m)[[col]]))
    k <- length(unique(df[[col]]))
    expect_length(share, k)
    se <- sqrt((1 / k) * (1 - 1 / k) / 400)
    expect_true(all(abs(share - 1 / k) < 5 * se), info = col)
  }
})

test_that("a standard draw follows the law of its type, whatever the values", {
  n <- 2000L
  df <- withr::with_seed(3L, data.frame(
    b = rep(1:4, n / 4L),
    share = stats::runif(n, 0.90, 0.95),
    positive = 9000 + stats::rnorm(n),
    signed = stats::rnorm(n, -300, 40),
    count = stats::rpois(n, 700),
    whole = as.integer(round(stats::rnorm(n, -5000, 100)))
  ))
  s <- noise_clone(df, seed = 1L, noise = "standard")
  law <- list(
    share = function(q) stats::pbeta(q, 2, 2),
    positive = function(q) stats::pgamma(q, shape = 2, rate = 1),
    signed = stats::pnorm,
    count = function(q) stats::ppois(q, 5),
    whole = function(q) stats::pnorm(q + 0.5, 0, 5)
  )
  # Largest gap between the empirical and the stated distribution function;
  # 1.95 / sqrt(n) is the 0.1% point of the Kolmogorov-Smirnov distance.
  for (col in names(law)) {
    at <- sort(unique(s[[col]]))
    gap <- max(abs(stats::ecdf(s[[col]])(at) - law[[col]](at)))
    expect_lt(gap, 1.95 / sqrt(n), label = col)
  }
})

test_that("a standard draw is unchanged when the column is rescaled", {
  v <- withr::with_seed(4L, stats::rlnorm(200L))
  df <- data.frame(b = rep(1:4, 50L), v = v)
  far <- transform(df, v = 1000 * v + 0.5)
  expect_identical(
    noise_clone(df, seed = 1L, noise = "standard")$v,
    noise_clone(far, seed = 1L, noise = "standard")$v
  )
})
