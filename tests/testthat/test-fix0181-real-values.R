# A scrambled number is a real value or close to one, and related columns keep
# their relation, so real pairs can sit in rows the whole-row check passes. The
# owner is told whenever a clone that may be shared holds such a column.

patients <- function(seed = 1L) {
  withr::with_seed(seed, {
    marker <- round(stats::rnorm(200L, 50, 10), 2)
    data.frame(
      ill = as.integer(marker > 50), marker = marker,
      sex = stats::rbinom(200L, 1L, 0.5), age = round(stats::rnorm(200L, 50, 12))
    )
  })
}

collab <- function(d, ...) {
  r <- propose_roles(d, mode = "collaborate", detect = FALSE)
  r <- set_role(r, names(d), role = "covariate", action = "scramble")
  caught(masque::mask(d, r, mode = "collaborate", seed = 99L, ...))
}

test_that("real pairs the whole-row check cannot see come with a warning", {
  d <- patients()
  z <- collab(d)
  clone <- synthetic(z$value)
  ill <- clone[clone$ill == 1, ]
  real <- round(ill$marker, 2) %in% d$marker[d$ill == 1]
  expect_gt(mean(real), 0.9)
  j <- attr(audit_mask(z$value, print = FALSE), "joint")
  expect_identical(j$leakage_class[j$check == "whole_row"], "low")
  expect_true("masque_real_values" %in% z$warnings)
  expect_match(recipe(z$value)@warnings, "marker, sex, age", all = FALSE)
})

test_that("the default and local modes do not raise it", {
  d <- patients()
  for (mode in c("null", "local")) {
    r <- propose_roles(d, mode = mode, detect = FALSE)
    z <- caught(masque::mask(d, r, mode = mode, seed = 99L))
    expect_false("masque_real_values" %in% z$warnings)
  }
})

test_that("a scrambled number in a default clone raises it", {
  r <- propose_roles(patients(), detect = FALSE)
  r <- set_role(r, "marker", role = "covariate", action = "scramble")
  z <- caught(masque::mask(patients(), r, seed = 99L))
  expect_true("masque_real_values" %in% z$warnings)
})

test_that("noise on every number clears it", {
  r <- propose_roles(patients(), mode = "collaborate", detect = FALSE)
  r <- set_role(r, names(patients()), role = "covariate", action = "noise")
  z <- caught(masque::mask(patients(), r, mode = "collaborate", seed = 99L))
  expect_false("masque_real_values" %in% z$warnings)
})

test_that("a set raises it once and names the tables", {
  tabs <- list(visit = patients(1L), lab = patients(2L))
  roles <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  z <- caught(masque::mask_set(tabs, roles = roles, mode = "collaborate", seed = 99L))
  expect_identical(sum(z$warnings == "masque_real_values"), 1L)
  expect_warning(
    suppressWarnings(
      masque::mask_set(tabs, roles = roles, mode = "collaborate", seed = 99L),
      classes = "masque_table_not_linked"
    ),
    "visit \\(.*lab \\(", class = "masque_real_values"
  )
})

# The text of the one warning of this class, as R prints it: cut at 1000 bytes.
real_line <- function(expr) {
  msg <- NULL
  withCallingHandlers(suppressMessages(expr), warning = function(w) {
    if (inherits(w, "masque_real_values")) msg <<- c(msg, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  msg
}
as_proposed <- function(d, mode = "collaborate") {
  propose_roles(d, mode = mode, detect = FALSE)
}

test_that("scrambled dates are named, as they are all real", {
  d <- withr::with_seed(3L, data.frame(
    birth = as.Date("1930-01-01") + sample(0:25000, 80L),
    seen = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * sample(1:9000, 80L),
    marker = round(stats::rnorm(80L, 50, 10), 2)
  ))
  m <- suppressWarnings(masque::mask(d, as_proposed(d), mode = "collaborate", seed = 4L))
  expect_true(all(synthetic(m)$birth %in% d$birth))
  msg <- real_line(masque::mask(d, as_proposed(d), mode = "collaborate", seed = 4L))
  expect_match(msg, "close to one: marker\\.")
  expect_match(msg, "date .* real .*: birth, seen\\.")

  dates <- d[c("birth", "seen")]
  msg <- real_line(
    masque::mask(dates, as_proposed(dates), mode = "collaborate", seed = 4L)
  )
  expect_match(msg, "birth, seen")
  expect_no_match(msg, "closely related")

  r <- set_role(as_proposed(d), names(d), action = "noise")
  expect_null(real_line(masque::mask(d, r, mode = "collaborate", seed = 4L)))

  msg <- real_line(masque::mask_set(
    list(a = d, b = dates), mode = "collaborate", seed = 4L, quiet = TRUE
  ))
  expect_length(msg, 1L)
  expect_match(msg, "a \\(marker\\)")
  expect_match(msg, "a \\(birth, seen\\), b \\(birth, seen\\)")
})

test_that("the advice comes first and the whole line fits what R prints", {
  wide <- function(k, prefix = "measurement_number_", n = 20L) {
    d <- as.data.frame(matrix(withr::with_seed(k, round(stats::rnorm(n * k), 2)), n))
    stats::setNames(d, sprintf("%s%03d", prefix, seq_len(k)))
  }
  d <- cbind(wide(90L), stats::setNames(
    as.data.frame(lapply(1:60, function(i) as.Date("2020-01-01") + (1:20) * i)),
    sprintf("date_of_visit_number_%03d", 1:60)
  ))
  m <- NULL
  msg <- real_line(
    m <- masque::mask(d, as_proposed(d), mode = "collaborate", seed = 1L)
  )
  expect_lt(nchar(msg, "bytes"), 950L)
  expect_match(msg, "^For a clone you will share, use ")
  expect_match(msg, "measurement_number_001, .* and [0-9]+ more")
  expect_match(msg, "date_of_visit_number_001, .* and [0-9]+ more")
  # The recipe names every one.
  kept <- grep("^For a clone you will share", recipe(m)@warnings, value = TRUE)
  expect_match(kept, "measurement_number_090", fixed = TRUE)
  expect_match(kept, "date_of_visit_number_060", fixed = TRUE)

  one <- stats::setNames(wide(1L), strrep("\u00e9", 900L))
  msg <- real_line(
    masque::mask(one, as_proposed(one), mode = "collaborate", seed = 1L)
  )
  expect_lt(nchar(msg, "bytes"), 950L)

  tabs <- lapply(1:30, function(i) wide(12L, sprintf("assay%02d_value_", i)))
  names(tabs) <- sprintf("laboratory_table_%02d", 1:30)
  msg <- real_line(
    masque::mask_set(tabs, mode = "collaborate", seed = 1L, quiet = TRUE)
  )
  expect_lt(nchar(msg, "bytes"), 950L)
  expect_match(msg, "laboratory_table_01 (12 columns)", fixed = TRUE)
  expect_match(msg, "and [0-9]+ more")
})

test_that("the advice never names the mode already in use", {
  d <- patients()
  r <- set_role(as_proposed(d, "null"), "marker", role = "covariate", action = "scramble")
  msg <- real_line(masque::mask(d, r, seed = 9L))
  expect_match(msg, "the action \"noise\"", fixed = TRUE)
  expect_no_match(msg, "default mode", fixed = TRUE)
  msg <- real_line(masque::mask(d, as_proposed(d), mode = "collaborate", seed = 9L))
  expect_match(msg, "default mode", fixed = TRUE)
  expect_match(msg, "the action \"noise\"", fixed = TRUE)
})

test_that("a refused write never advises the mode already in use", {
  d <- withr::with_seed(5L, data.frame(kg = round(stats::runif(120L, 1, 9), 2)))
  d$lb <- round(d$kg * 2.204623, 2)
  refusal <- function(mode) {
    r <- set_role(as_proposed(d, mode), names(d), role = "outcome", action = "scramble")
    m <- suppressWarnings(masque::mask(d, r, mode = mode, seed = 2L))
    tryCatch(
      .gate_release(m), masque_blocked_write = function(e) conditionMessage(e)
    )
  }
  expect_match(refusal("collaborate"), "default mode")
  null_msg <- refusal("null")
  expect_match(null_msg, "Write blocked")
  expect_no_match(null_msg, "default mode")
})

test_that("event status columns are treated alike under both actions", {
  d <- withr::with_seed(6L, data.frame(
    time = round(stats::rexp(150L, 1 / 400)) + 1, status = stats::rbinom(150L, 1L, 0.5),
    age = round(stats::rnorm(150L, 60, 9))
  ))
  ev <- list(time = "time", status = "status")
  base <- set_role(as_proposed(d), names(d), role = "outcome", action = "noise")
  line <- function(r) {
    real_line(masque::mask(d, r, mode = "collaborate", seed = 3L, events = ev))
  }
  expect_null(line(base))
  expect_null(line(set_role(base, "status", action = "scramble")))
  msg <- line(set_role(base, c("time", "status"), action = "scramble"))
  expect_match(msg, "close to one: time\\.")
})

test_that("the owner's column names are shown, and empty columns are not", {
  d <- patients()
  d$blank <- NA_real_
  names(d)[2L] <- "yield (t/ha)"
  msg <- real_line(masque::mask(d, as_proposed(d), mode = "collaborate", seed = 9L))
  expect_match(msg, "yield (t/ha)", fixed = TRUE)
  expect_no_match(msg, "blank", fixed = TRUE)
  msg <- real_line(masque::mask_set(
    list(one = d), mode = "collaborate", seed = 9L, quiet = TRUE
  ))
  expect_match(msg, "yield (t/ha)", fixed = TRUE)
  expect_no_match(msg, "blank", fixed = TRUE)
})
