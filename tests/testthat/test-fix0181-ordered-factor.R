# An ordered factor that is coded comes out unordered in the clone and in
# apply_recipe(), so one model has the same terms on both. unmask() gives the
# order back.

severity_levels <- c("low", "mid", "high")

severity_table <- function(ordered) {
  withr::with_seed(31L, {
    severity <- factor(
      sample(severity_levels, 300L, TRUE), severity_levels, ordered = ordered
    )
    data.frame(
      severity = severity,
      yield = 5 - as.integer(severity) + stats::rnorm(300L, sd = 0.3)
    )
  })
}

model_terms <- function(d) {
  names(stats::coef(stats::lm(yield ~ severity, data = d)))
}

test_that("the clone and the translated table give one class and one model", {
  for (mode in c("null", "collaborate")) {
    for (ordered in c(TRUE, FALSE)) {
      d <- severity_table(ordered)
      r <- propose_roles(d, mode = mode, detect = FALSE)
      m <- mask(d, r, mode = mode, seed = 8L)
      real <- apply_recipe(d, recipe(m))
      expect_identical(class(synthetic(m)$severity), "factor", info = mode)
      expect_identical(class(real$severity), "factor", info = mode)
      expect_identical(model_terms(real), model_terms(synthetic(m)))
      expect_identical(unmask(real, recipe(m))$severity, d$severity, info = mode)
      expect_identical(
        unmask(real$severity, recipe(m), column = "severity"), d$severity
      )
    }
  }
})

test_that("an ordered factor drawn once per site is unordered too", {
  site <- rep(1:30, each = 3L)
  soil <- withr::with_seed(1L, factor(
    sample(severity_levels, 30L, TRUE), severity_levels, ordered = TRUE
  ))
  d <- data.frame(
    site = paste0("s", site), soil = soil[site],
    y = withr::with_seed(1L, stats::rnorm(90L))
  )
  r <- set_role(propose_roles(d, detect = FALSE), "site", role = "design")
  m <- mask(d, r, seed = 2L)
  expect_identical(recipe(m)@grain[[1L]]$synthesised, "unit")
  real <- apply_recipe(d, recipe(m))
  expect_identical(class(synthetic(m)$soil), "factor")
  expect_identical(class(real$soil), "factor")
  expect_identical(unmask(real, recipe(m))$soil, d$soil)
})

test_that("a linked ordered factor gets its own order back, not that of the text", {
  tabs <- list(
    a = data.frame(
      dose = factor(rep(severity_levels, 4L), severity_levels, ordered = TRUE),
      y = seq_len(12L) / 7
    ),
    b = data.frame(dose = rep(c(severity_levels, "none"), 3L), z = 1:12 + 0.5)
  )
  r <- lapply(tabs, propose_roles, detect = FALSE)
  r <- lapply(r, set_role, "dose", role = "treatment", action = "alias")
  m <- mask_set(tabs, roles = r, seed = 1L, quiet = TRUE)
  back <- unmask(synthetic(m), recipe(m))
  expect_identical(back$a$dose, tabs$a$dose)
})

test_that("a kept or shuffled ordered factor keeps its order", {
  d <- severity_table(TRUE)
  for (action in c("keep", "scramble")) {
    r <- set_role(
      propose_roles(d, mode = "local", detect = FALSE), "severity",
      action = action
    )
    s <- synthetic(mask(d, r, mode = "local", seed = 8L))
    expect_identical(levels(s$severity), severity_levels, info = action)
    expect_true(is.ordered(s$severity), info = action)
  }
})
