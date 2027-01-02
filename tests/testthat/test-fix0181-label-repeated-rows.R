# A label held by one person or plot stays a one-row label when the original
# lists that row more than once (0.18.0 graded it low).
label_grade <- function(d, col = "town", ...) {
  r <- propose_roles(d, mode = "collaborate", detect = FALSE)
  if ("variety" %in% names(d)) r <- set_role(r, "variety", role = "treatment")
  r <- set_role(r, col, role = "covariate", action = "scramble")
  a <- suppressWarnings(mask(d, r, mode = "collaborate", seed = 2L))@audit
  as.list(as.data.frame(a)[a$col == col, ])
}
towns <- function() {
  withr::with_seed(1L, data.frame(
    town = c("Rare", rep(c("A", "B", "C"), length.out = 59L)),
    y = round(stats::rnorm(60L, 5), 2)
  ))
}

test_that("a one-person label is high however often its row occurs", {
  d <- towns()
  for (k in 1:3) {
    a <- label_grade(d[rep(seq_len(60L), each = k), ])
    expect_identical(a$leakage_class, "high", info = paste("rows times", k))
    expect_identical(a$freq_min, k)
  }
  expect_match(a$notes, "one real row, listed more than once", fixed = TRUE)
})

test_that("an identifier left out of the clone does not hide the repeat", {
  d <- towns()[rep(seq_len(60L), each = 2L), ]
  d$patient_id <- sprintf("V%03d", seq_len(nrow(d)))
  expect_identical(label_grade(d)$leakage_class, "high")
})

test_that("a label whose rows differ, or are missing its value, is not a repeat", {
  d <- towns()
  d$town[1:2] <- "Rare"
  expect_identical(label_grade(d[rep(seq_len(60L), each = 2L), ])$leakage_class, "low")
  d <- towns()
  d$town[1L] <- NA
  expect_identical(label_grade(d[rep(seq_len(60L), each = 2L), ])$leakage_class, "low")
})

test_that("identical replicates of a trial are not refused", {
  d <- data.frame(
    variety = rep(sprintf("G%02d", 1:20), each = 4L),
    colour = rep(c("amber", rep(c("white", "red"), length.out = 19L)), each = 4L)
  )
  expect_identical(label_grade(d, "colour")$leakage_class, "low")
})

test_that("a column of labels alone is graded on its counts, as before", {
  d <- data.frame(town = rep(c("A", "B", "C"), times = c(2L, 20L, 20L)))
  expect_identical(label_grade(d)$leakage_class, "low")
})

test_that("noise clears the grade, and a key named in links keeps it", {
  d <- towns()[rep(seq_len(60L), each = 2L), ]
  r <- propose_roles(d, mode = "collaborate", detect = FALSE)
  r <- set_role(r, "town", role = "covariate", action = "noise")
  a <- suppressWarnings(mask(d, r, mode = "collaborate", seed = 2L))@audit
  expect_identical(a$leakage_class[a$col == "town"], "low")

  look <- data.frame(town = unique(d$town), rain = c(310.5, 402.1, 288.4, 350.9))
  look <- look[rep(1:4, each = 2L), ]
  tabs <- list(people = d, towns = look)
  ms <- suppressWarnings(mask_set(tabs, mode = "collaborate", seed = 2L, links = "town"))
  a <- audit_mask(ms, print = FALSE)
  for (nm in names(tabs)) {
    expect_identical(a[[nm]]$leakage_class[a[[nm]]$col == "town"], "high", info = nm)
  }
})
