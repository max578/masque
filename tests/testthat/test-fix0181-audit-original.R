# audit_mask(original = ) audits the object as it stands against that table,
# also where an audit is stored.

audited <- function() {
  d <- withr::with_seed(3L, data.frame(
    block = rep(1:4, each = 10L),
    variety = factor(rep(sprintf("V%d", 1:5), 8L)),
    yield = round(stats::rnorm(40L, 5), 2),
    soil = sample(c("clay", "loam"), 40L, TRUE)
  ))
  r <- propose_roles(d, mode = "collaborate", detect = FALSE)
  list(d = d, m = hushed(mask(d, r, mode = "collaborate", seed = 1L)))
}

test_that("the stored and the recomputed audit agree on an unchanged clone", {
  z <- audited()
  expect_equal(
    audit_mask(z$m, original = z$d, print = FALSE),
    audit_mask(z$m, print = FALSE)
  )
})

test_that("a clone column replaced by the real values is seen", {
  z <- audited()
  clone <- data.table::copy(synthetic(z$m))
  data.table::set(clone, j = "yield", value = z$d$yield)
  z$m@synthetic <- clone
  a <- audit_mask(z$m, original = z$d, print = FALSE)
  expect_identical(a$exact_match_pct[a$col == "yield"], 100)
  expect_false(a$leakage_class[a$col == "yield"] == "low")
})

test_that("a set is audited again too, with the same grades when unchanged", {
  tabs <- list(
    plots = audited()$d,
    soils = data.frame(block = 1:4, ph = c(6.1, 6.8, 5.9, 7.2))
  )
  tabs$plots$block <- factor(tabs$plots$block)
  tabs$soils$block <- factor(tabs$soils$block)
  roles <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  roles <- lapply(roles, set_role, "block", role = "design", action = "alias")
  roles$soils <- set_role(roles$soils, "ph", action = "drop")
  m <- hushed(mask_set(
    tabs, roles = roles, mode = "collaborate", seed = 1L, quiet = TRUE
  ))
  again <- audit_mask(m, original = tabs, print = FALSE)
  expect_equal(again, audit_mask(m, print = FALSE))
  expect_error(
    audit_mask(m, original = tabs["plots"], print = FALSE),
    class = "masque_bad_original_refusal"
  )
})
