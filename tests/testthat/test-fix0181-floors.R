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

# Twelve sites of 12 plots, half of them with `k` observed yields: the ladder
# drops `site`, whose main effect comes back as a shift.
.fl_sites <- function(i, k) {
  withr::with_seed(i, {
    s <- rep(1:12, each = 12L)
    trt <- rep(paste0("V", 1:4), 36L)
    y <- stats::rnorm(12L, 50, 5)[s] + stats::rnorm(144L, 0, 0.5) +
      rep(1:4, 36L)
    y[s > 6L & rep(1:12, 12L) > k] <- NA
    data.frame(site = paste0("S", s), trt = trt, yield = round(y, 2),
               stringsAsFactors = FALSE)
  })
}

.fl_site_clone <- function(df, seed, mode = "collaborate") {
  r <- quiet_detection(propose_roles(df, mode = mode, detect = FALSE))
  r <- set_role(r, "trt", role = "treatment")
  suppressWarnings(mask(df, r, mode = mode, seed = seed, conditional = TRUE))
}

test_that("a site with one or two observed yields does not give them back", {
  for (k in 1:2) {
    d <- vapply(1:12, function(i) {
      df <- .fl_sites(i, k)
      m <- .fl_site_clone(df, i)
      at <- which(df$site %in% paste0("S", 7:12) & !is.na(df$yield))
      s <- synthetic(m)$yield[at]
      y <- df$yield[at]
      other <- outer(s, y, "-")[outer(df$site[at], df$site[at], "!=")]
      c(own = stats::median(abs(s - y)), other = stats::median(abs(other)))
    }, numeric(2L))
    # The site SD is 5 and the residual SD 0.5: a leak lies near 0.3.
    expect_gt(stats::median(d["own", ]), 2)
    expect_gt(stats::median(d["own", ]) / stats::median(d["other", ]), 0.4)
  }
})

test_that("a site with enough observed yields still keeps its mean", {
  df <- .fl_sites(1, 12L)
  m <- .fl_site_clone(df, 1L)
  a <- tapply(df$yield, df$site, mean)
  b <- tapply(synthetic(m)$yield, df$site, mean)
  expect_gt(stats::cor(a, b), 0.9)
})

test_that("the floor of one column does not change the shift of another", {
  df <- .fl_sites(2, 1L)
  df$protein <- .fl_sites(3, 12L)$yield
  m <- .fl_site_clone(df, 1L)
  a <- tapply(df$protein, df$site, mean)
  b <- tapply(synthetic(m)$protein, df$site, mean)
  expect_gt(stats::cor(a, b), 0.9)
})

test_that("the audit counts observed values when it looks at small levels", {
  df <- .fl_sites(4, 4L)
  rec <- recipe(.fl_site_clone(df, 1L))
  terms <- masque:::.audit_row_terms(df, rec, df$yield)
  small <- df$site %in% paste0("S", 7:12) & !is.na(df$yield)
  expect_true(all(terms$small_rows[small]))
  full <- masque:::.audit_row_terms(df, rec, rep(1, nrow(df)))
  expect_false(any(full$small_rows))
})

# Twelve sites of four blocks of four plots; block SD 5, residual SD 1. The
# blocks are labelled as rep within site, or each with a label of its own.
.fl_blocks <- function(i, nested) {
  withr::with_seed(i, {
    d <- expand.grid(
      trt = paste0("G", 1:4), rep = paste0("R", 1:4), site = paste0("S", 1:12),
      stringsAsFactors = FALSE
    )
    cell <- rep(1:48, each = 4L)
    d$yield <- round(100 + stats::rnorm(48L, 0, 5)[cell] + stats::rnorm(192L), 2)
    if (!nested) {
      d$block <- paste0("B", cell)
      d$rep <- d$site <- NULL
    }
    d
  })
}

test_that("the audit grades small blocks alike however they are labelled", {
  grade <- function(i, nested) {
    m <- .fl_site_clone(.fl_blocks(i, nested), i)
    m@audit$leakage_class[m@audit$col == "yield"]
  }
  nested <- vapply(1:6, grade, "", nested = TRUE)
  expect_identical(vapply(1:6, grade, "", nested = FALSE), rep("high", 6L))
  expect_identical(nested, rep("high", 6L))
})
