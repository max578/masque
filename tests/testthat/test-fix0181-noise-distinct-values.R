# A noise column is drawn from its eleven-point summary only when it holds 12
# or more distinct finite values. With fewer, the summary is those values.

# A trial of 200 plots whose measured column `reading` cycles through
# `values`, far above anything a standard draw gives.
few_values_table <- function(values) {
  n <- 200L
  data.frame(
    block = factor(rep(1:4, n / 4L)),
    variety = factor(rep(c("a", "b"), n / 2L)),
    reading = values[1L + (seq_len(n) * 7L) %% length(values)],
    yield = round(4 + sin(seq_len(n) * 1.7) / 2, 3)
  )
}

# `k` distinct values from 1000 upwards, none of them whole.
spaced_values <- function(k) {
  1000.25 + 2.5 * (seq_len(k) - 1L)
}

# The default clone of `d` and the text of each small-sample warning raised.
null_clone <- function(d) {
  seen <- character()
  m <- withCallingHandlers(
    mask(d, propose_roles(d, detect = FALSE), seed = 1L, quiet = TRUE),
    masque_noise_small_sample = function(w) {
      seen <<- c(seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(clone = synthetic(m), recipe = recipe(m), warnings = seen)
}

test_that("the reading is proposed as a noise column", {
  d <- few_values_table(spaced_values(3L))
  r <- as.data.frame(propose_roles(d, detect = FALSE))
  expect_identical(r$action[r$col == "reading"], "noise")
  expect_identical(length(unique(d$reading)), 3L)
})

test_that("three values in 200 rows do not come back in the clone", {
  d <- few_values_table(spaced_values(3L))
  res <- null_clone(d)
  expect_identical(sum(res$clone$reading %in% d$reading), 0L)
  expect_true(all(res$clone$reading < 1000))
  expect_identical(is.na(res$clone$reading), is.na(d$reading))
})

test_that("a column of few distinct values warns and says how many", {
  d <- few_values_table(spaced_values(3L))
  res <- null_clone(d)
  expect_length(res$warnings, 1L)
  expect_match(res$warnings, "reading has 3 distinct finite values",
               fixed = TRUE)
  expect_match(res$warnings, "fewer than 12", fixed = TRUE)
  expect_true(any(grepl("reading has 3 distinct finite values",
                        res$recipe@warnings, fixed = TRUE)))
})

test_that("eleven distinct values take the standard draw, twelve do not", {
  eleven <- null_clone(few_values_table(spaced_values(11L)))
  expect_length(eleven$warnings, 1L)
  expect_true(all(eleven$clone$reading < 1000))

  d <- few_values_table(spaced_values(12L))
  twelve <- null_clone(d)
  expect_length(twelve$warnings, 0L)
  expect_true(all(twelve$clone$reading >= min(d$reading)))
  expect_true(all(twelve$clone$reading <= max(d$reading)))
})

test_that("one value in a long column is not copied to the clone", {
  d <- few_values_table(spaced_values(1L))
  res <- null_clone(d)
  expect_identical(sum(res$clone$reading %in% d$reading), 0L)
  expect_match(res$warnings, "reading has 1 distinct finite value,",
               fixed = TRUE)
})

test_that("three sowing dates do not come back in the clone", {
  d <- few_values_table(spaced_values(20L))
  d$sown <- as.Date("2021-05-03") + c(0L, 9L, 21L)[1L + seq_len(200L) %% 3L]
  res <- null_clone(d)
  expect_s3_class(res$clone$sown, "Date")
  expect_false(any(res$clone$sown %in% d$sown))
  expect_match(res$warnings, "sown has 3 distinct finite values",
               fixed = TRUE)
})

test_that("five whole-number values do not come back in the clone", {
  d <- few_values_table(spaced_values(20L))
  d$weight_g <- c(100L, 200L, 300L, 400L, 500L)[1L + seq_len(200L) %% 5L]
  res <- null_clone(d)
  expect_type(res$clone$weight_g, "integer")
  expect_false(any(res$clone$weight_g %in% d$weight_g))
  expect_match(res$warnings, "weight_g has 5 distinct finite values",
               fixed = TRUE)
})

test_that("missing and non-finite cells are not counted as values", {
  d <- few_values_table(spaced_values(11L))
  d$reading[c(5L, 50L)] <- NA
  d$reading[c(7L, 70L)] <- Inf
  res <- null_clone(d)
  expect_match(res$warnings, "reading has 11 distinct finite values",
               fixed = TRUE)
  expect_identical(is.na(res$clone$reading), is.na(d$reading))
  expect_identical(which(is.infinite(res$clone$reading)), c(7L, 70L))
})

# 24 sites of 5 plots, with a site-level column `rain` cycling through `values`.
site_table <- function(values) {
  site <- rep(seq_len(24L), each = 5L)
  data.frame(
    site = factor(sprintf("S%02d", site)),
    variety = factor(rep(c("a", "b", "c", "d", "e"), 24L)),
    rain = values[1L + (site * 7L) %% length(values)],
    yield = round(4 + sin(seq_len(120L) * 1.7) / 2, 3)
  )
}

test_that("a column drawn once per site counts its distinct site values", {
  d <- site_table(spaced_values(3L))
  res <- null_clone(d)
  expect_identical(sum(res$clone$rain %in% d$rain), 0L)
  expect_match(res$warnings, "rain has 3 distinct finite values",
               fixed = TRUE)
  per_site <- tapply(res$clone$rain, d$site, function(z) length(unique(z)))
  expect_true(all(per_site == 1L))

  d <- site_table(spaced_values(12L))
  res <- null_clone(d)
  expect_length(res$warnings, 0L)
  expect_true(all(res$clone$rain >= min(d$rain)))
})

test_that("noise = \"standard\" draws the same way and does not warn", {
  d <- few_values_table(spaced_values(3L))
  expect_no_warning(
    m <- mask(d, propose_roles(d, detect = FALSE), seed = 1L, quiet = TRUE,
              noise = "standard")
  )
  expect_identical(synthetic(m)$reading, null_clone(d)$clone$reading)
})
