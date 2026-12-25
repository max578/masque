# Floors count observed values, column by column, and a small stratum never
# returns its own values. The copula keeps each column's marginal.

.fl_roles <- function(df, mode = "collaborate") {
  r <- quiet_detection(propose_roles(df, mode = mode, detect = FALSE))
  r <- set_role(r, "trt", role = "treatment")
  set_role(r, setdiff(names(df), "trt"), role = "outcome", action = "scramble")
}

.fl_mask <- function(df, seed, mode = "collaborate", ...) {
  suppressWarnings(mask(
    df, .fl_roles(df, mode), mode = mode, seed = seed, conditional = TRUE,
    grain = FALSE, ...
  ))
}

test_that("a one-row treatment level does not get its own outcome back", {
  df <- withr::with_seed(1, data.frame(
    trt = c("solo", rep(c("a", "b", "c"), each = 10L)),
    y = c(500, stats::rnorm(30L, 100, 15)), stringsAsFactors = FALSE
  ))
  # Under the pooled column the real value comes back one time in 31.
  own <- vapply(1:40, function(s) {
    abs(synthetic(.fl_mask(df, s))$y[1L] - 500) < 50
  }, logical(1L))
  expect_lt(mean(own), 0.25)
})

test_that("an arm with one observed outcome does not get it back", {
  trt <- rep(sprintf("g%02d", 1:20), each = 6L)
  y <- withr::with_seed(13, round(stats::rnorm(120L, 100, 15), 2))
  one <- seq(1L, 60L, by = 6L)
  y[unlist(lapply(one, function(i) i + 1:5))] <- NA
  df <- data.frame(
    trt, y, x = withr::with_seed(14, round(stats::rnorm(120L, 50, 9), 2)),
    stringsAsFactors = FALSE
  )
  close <- vapply(1:20, function(s) {
    v <- synthetic(.fl_mask(df, s))
    expect_identical(is.na(v$y), is.na(df$y))
    mean(abs(v$y[one] - df$y[one]) < 0.05)
  }, numeric(1L))
  expect_lt(mean(close), 0.1)
  r <- .fl_roles(df)
  expect_warning(
    m <- suppressWarnings(
      mask(df, r, seed = 1L, conditional = TRUE, grain = FALSE),
      classes = "masque_conditional_degraded"
    ),
    class = "masque_conditional_sparse"
  )
  expect_true(any(grepl("fewer than 5 observed values", recipe(m)@warnings)))
})

test_that("a scrambled column with too few observed values is refused", {
  df <- withr::with_seed(2, data.frame(
    trt = rep(c("a", "b"), 20L), y = stats::rnorm(40L),
    x = c(12.34, 56.78, 91.01, rep(NA, 37L)), stringsAsFactors = FALSE
  ))
  r <- .fl_roles(df)
  err <- expect_error(mask(df, r, seed = 1L), class = "masque_too_few_rows_refusal")
  expect_match(conditionMessage(err), "x")
  expect_warning(
    mask(df, .fl_roles(df, "local"), seed = 1L), class = "masque_too_few_rows"
  )
  df$x <- NA_real_
  expect_no_error(suppressWarnings(mask(df, .fl_roles(df), seed = 1L)))
})

test_that("the unit floor counts units that hold a value", {
  df <- data.frame(
    site = rep(sprintf("s%02d", 1:20), each = 4L), rep = rep(1:4, 20L),
    stringsAsFactors = FALSE
  )
  df$rain <- rep(c(311, rep(NA, 19L)), each = 4L)
  df$elev <- rep(seq(100, 290, by = 10), each = 4L)
  r <- quiet_detection(propose_roles(df, mode = "collaborate", detect = FALSE))
  r <- set_role(r, "site", role = "design", action = "alias")
  r <- set_role(r, c("rain", "elev"), role = "covariate", action = "scramble")
  df$rain[5:8] <- 420
  expect_warning(
    m <- mask(df, r, seed = 1L), class = "masque_grain_small_units"
  )
  how <- unlist(lapply(recipe(m)@grain, function(g) {
    stats::setNames(rep(g$synthesised, length(g$cols)), g$cols)
  }))
  expect_identical(how[["rain"]], "row")
  expect_identical(how[["elev"]], "unit")
})

test_that("a rare binary column keeps its share beside another column", {
  n <- 200L
  df <- withr::with_seed(3, data.frame(
    flag = sample(rep(c(1, 0), c(10L, 190L))), z = stats::rnorm(n)
  ))
  share <- withr::with_seed(4, vapply(1:200, function(i) {
    mean(synthesise_numeric_local(df)$flag)
  }, numeric(1L)))
  se <- sqrt(0.05 * 0.95 / n / 200)
  expect_lt(abs(mean(share) - 0.05), 4 * se)
})
