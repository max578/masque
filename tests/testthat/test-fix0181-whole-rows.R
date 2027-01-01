# The whole-row check reads a jittered number at the recorded precision, so it
# counts the real rows of a clone. It is HIGH when they exceed chance, however
# often a real row occurs and however few different rows are possible.

# Percent of clone rows that are real rows at the decimals `digits`.
real_rows <- function(clone, original, digits) {
  key <- function(x) {
    do.call(paste, Map(
      function(v, p) sprintf("%.*f", p, round(v, p)),
      as.list(x)[names(digits)], digits
    ))
  }
  100 * mean(key(clone) %in% key(original))
}

# One yield recorded in three units.
units_table <- function() {
  y <- withr::with_seed(4711L, round(stats::rnorm(200L, 5, 1), 2))
  data.frame(
    plot_kg = round(y * 1.44, 2), t_ha = y, bags = round(y * 14.7, 1)
  )
}
unit_digits <- c(plot_kg = 2, t_ha = 2, bags = 1)

whole_row <- function(d, mode = "collaborate", ...) {
  r <- propose_roles(d, mode = mode, detect = FALSE)
  r <- set_role(r, names(d)[vapply(d, is.numeric, NA)], role = "covariate",
                action = "scramble")
  if ("gen" %in% names(d)) r <- set_role(r, "gen", role = "treatment")
  # A seed no table here is drawn with: the clone would share its random draws.
  z <- caught(mask(d, r, mode = mode, seed = 99L, ...))
  j <- attr(audit_mask(z$value, original = d, print = FALSE), "joint")
  j <- as.data.frame(j[j$check == "whole_row", ])
  list(m = z$value, warnings = z$warnings, observed = j$observed,
       grade = j$leakage_class, notes = j$notes)
}

test_that("a jittered clone of tied columns is HIGH", {
  d <- units_table()
  z <- whole_row(d)
  real <- real_rows(synthetic(z$m), d, unit_digits)
  expect_gt(real, 90)
  expect_equal(z$observed, real, tolerance = 0.02)
  expect_identical(z$grade, "high")
  expect_true("masque_high_leakage" %in% z$warnings)
})

test_that("so is a conditional one, within the treatment", {
  d <- cbind(gen = factor(rep(sprintf("G%02d", 1:40), 5L)), units_table())
  z <- whole_row(d, conditional = TRUE)
  expect_gt(z$observed, 90)
  expect_identical(z$grade, "high")
})

test_that("a local clone, which has no jitter, is counted as before", {
  d <- units_table()
  z <- whole_row(d, "local")
  expect_equal(z$observed, real_rows(synthetic(z$m), d, unit_digits))
  expect_identical(z$grade, "low")
  expect_match(z$notes, "HIGH when shared")
})

test_that("unrelated columns stay low", {
  d <- withr::with_seed(2L, as.data.frame(lapply(units_table(), sample)))
  z <- whole_row(d)
  expect_lt(real_rows(synthetic(z$m), d, unit_digits), 2)
  expect_identical(z$grade, "low")
  g <- cbind(gen = factor(rep(sprintf("G%02d", 1:40), 5L)), d)
  expect_false(whole_row(g, conditional = TRUE)$grade == "high")
})

# Six related yes/no columns: 64 rows are possible, and 300 people share them.
six_flags <- function() {
  withr::with_seed(2L, {
    f <- stats::rnorm(300L)
    d <- lapply(seq(-0.8, 0.8, length.out = 6L), function(cut) {
      as.integer(0.9 * f + sqrt(0.19) * stats::rnorm(300L) > cut)
    })
    stats::setNames(as.data.frame(d), paste0("flag", 1:6))
  })
}

test_that("a table where few rows are possible is HIGH too", {
  d <- six_flags()
  z <- whole_row(d)
  expect_gt(z$observed, 90)
  expect_identical(z$grade, "high")
  expect_true("masque_high_leakage" %in% z$warnings)
  expect_match(whole_row(d, "local")$notes, "HIGH when shared")
})

# A measurement in two units beside a yes/no column. Only 56 of 200 people were
# measured; the others hold `rest`.
part_measured <- function(seed, rest) {
  withr::with_seed(seed, {
    mgdl <- rep(rest, 200L)
    mgdl[sample(200L, 56L)] <- round(stats::rnorm(56L, 110, 25), 1)
    data.frame(
      mgdl = mgdl, mmol = round(mgdl / 18.016, 2),
      smoker = stats::rbinom(200L, 1L, if (is.na(rest)) 0.5 else 0.05)
    )
  })
}

test_that("real rows are HIGH where most rows share one value or are missing", {
  for (rest in c(0, NA)) {
    for (seed in 1:5) {
      d <- part_measured(seed, rest)
      z <- whole_row(d)
      clone <- synthetic(z$m)
      clone <- clone[!is.na(clone$mgdl) & clone$mgdl > 20, ]
      expect_gt(real_rows(clone, d, c(mgdl = 1, mmol = 2, smoker = 0)), 25)
      expect_identical(z$grade, "high")
      expect_true("masque_high_leakage" %in% z$warnings)
      expect_error(
        suppressMessages(handover(z$m, withr::local_tempfile())),
        "whole-row match"
      )
    }
  }
})

test_that("a yes/no column beside a precise measurement is HIGH", {
  d <- withr::with_seed(1L, {
    a <- stats::rbinom(300L, 1L, 0.5)
    data.frame(a = a, y = round(6 * a + stats::rnorm(300L), 3))
  })
  z <- whole_row(d)
  expect_gt(real_rows(synthetic(z$m), d, c(a = 0, y = 3)), 50)
  expect_identical(z$grade, "high")
})

# `yes` of `n` people, those with the highest marker, have the disease. With
# `decided = FALSE` the same yes cells are spread over the people at random.
rare_yes <- function(n, yes, seed, decided = TRUE) {
  withr::with_seed(seed, {
    marker <- round(stats::rnorm(n, 50, 10), 2)
    ill <- as.integer(rank(-marker, ties.method = "first") <= yes)
    data.frame(ill = if (decided) ill else sample(ill), marker = marker)
  })
}

test_that("a rare yes that a measurement decides is HIGH and not written", {
  for (yes in c(30L, 15L, 6L, 3L, 2L)) {
    for (seed in 1:3) {
      d <- rare_yes(300L, yes, seed)
      z <- whole_row(d)
      clone <- synthetic(z$m)
      ill <- clone[clone$ill == 1, ]
      expect_gt(real_rows(ill, d, c(ill = 0, marker = 2)), 60)
      expect_identical(z$grade, "high")
      expect_true("masque_high_leakage" %in% z$warnings)
      expect_error(
        suppressMessages(handover(z$m, withr::local_tempfile())),
        "whole-row match"
      )
    }
  }
  expect_match(whole_row(rare_yes(300L, 15L, 1L), "local")$notes,
               "HIGH when shared")
})

test_that("a shuffled copy is HIGH however rare yes is, from two yes rows", {
  copy_grade <- function(yes) {
    d <- rare_yes(300L, yes, 1L, decided = FALSE)
    copy <- S7::set_props(whole_row(d)$m, synthetic = d[300:1, ])
    j <- caught(attr(audit_mask(copy, original = d, print = FALSE), "joint"))
    j$value$leakage_class[j$value$check == "whole_row"]
  }
  for (yes in c(30L, 15L, 6L, 3L, 2L)) expect_identical(copy_grade(yes), "high")
  # One yes row lands on its real row too often by chance to be judged.
  expect_identical(copy_grade(1L), "low")
})

test_that("a rare yes unrelated to the measurement stays low", {
  for (yes in c(30L, 15L, 6L)) {
    for (seed in 1:3) {
      z <- whole_row(rare_yes(300L, yes, seed, decided = FALSE))
      expect_identical(z$grade, "low")
    }
  }
})

test_that("two or three yes/no columns whose every row is possible stay low", {
  for (k in 2:3) {
    expect_identical(whole_row(six_flags()[seq_len(k)])$grade, "low")
  }
})

# Every row held `times` times, or one to four times when `times` is NULL.
repeated <- function(d, times) {
  k <- if (is.null(times)) rep_len(1:4, nrow(d)) else rep(times, nrow(d))
  d <- d[rep(seq_len(nrow(d)), k), , drop = FALSE]
  rownames(d) <- NULL
  d
}

test_that("a clone of real rows is HIGH when each row occurs several times", {
  whole <- withr::with_seed(10L, stats::runif(150L, 300, 700))
  tables <- list(
    decimal = units_table(),
    whole = data.frame(kg = round(whole), lb = round(whole * 2.2046)),
    flag = withr::with_seed(1L, {
      a <- stats::rbinom(150L, 1L, 0.5)
      data.frame(a = a, y = round(6 * a + stats::rnorm(150L), 2))
    })
  )
  for (d in tables) {
    for (times in list(2L, 4L, NULL)) {
      z <- whole_row(repeated(d, times))
      expect_identical(z$grade, "high")
      expect_true("masque_high_leakage" %in% z$warnings)
    }
  }
})

test_that("so is a conditional one", {
  d <- cbind(gen = factor(rep(sprintf("G%02d", 1:20), 10L)), units_table())
  z <- whole_row(repeated(d, 2L), conditional = TRUE)
  expect_identical(z$grade, "high")
})

test_that("repeating every row does not change the grade of six flags", {
  expect_identical(whole_row(repeated(six_flags(), 2L))$grade, "high")
})

test_that("a copy is HIGH where one label names each row", {
  d <- data.frame(sex = rep(c("f", "m"), c(30L, 20L)), town = sprintf("T%02d", 1:50))
  r <- set_role(propose_roles(d, mode = "collaborate", detect = FALSE),
                names(d), role = "covariate", action = "scramble")
  m <- caught(mask(d, r, mode = "collaborate", seed = 99L))$value
  copy <- S7::set_props(m, synthetic = d[50:1, ])
  j <- caught(attr(audit_mask(copy, original = d, print = FALSE), "joint"))$value
  expect_identical(j$leakage_class[j$check == "whole_row"], "high")
})

test_that("a clone number is read as an original one within half a step", {
  x <- c(0.1, 0.2, 0.5, 1.1, NA, Inf)
  y <- c(0.14, 0.16, 0.31, 1.06, 9, NA, -Inf)
  expect_equal(.undo_jitter(y, x), c(0.1, 0.2, 0.31, 1.1, 9, NA, -Inf))
  expect_identical(.undo_jitter(c(1.2, 2), 1:3), c(1.2, 2))
  expect_identical(.undo_jitter(c(1.2, 2), c(0.5, 0.5)), c(1.2, 2))
})
