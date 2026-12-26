# A join the source had and the clone set does not must be named in a warning,
# with advice that restores it.

wards <- sprintf("W%02d", 1:12)

# Two tables that share the key `ward`, given as the key column of each.
ward_pair <- function(a, b) {
  withr::with_seed(7, list(
    a = data.frame(ward = a, y = round(stats::rnorm(length(a)), 3)),
    b = data.frame(ward = b, z = round(stats::rnorm(length(b)), 3))
  ))
}

# The set clone of a call and the text of its not-linked warnings, on one line.
lost_joins <- function(...) {
  said <- character()
  m <- withCallingHandlers(
    mask_set(..., seed = 1L, quiet = TRUE),
    masque_table_not_linked = function(w) {
      text <- cli::ansi_strip(conditionMessage(w))
      said <<- c(said, gsub("\\s+", " ", text))
      invokeRestart("muffleWarning")
    },
    masque_detected_role_not_applied = function(w) invokeRestart("muffleWarning")
  )
  list(m = m, said = said)
}

# Whether each key value carries one code, the same in both tables.
joins <- function(m, tabs, col = "ward") {
  s <- synthetic(m)
  one <- function(nm) {
    tapply(as.character(s[[nm]][[col]]), tabs[[nm]][[col]], function(x) {
      if (length(unique(x)) == 1L) x[1L] else NA_character_
    })
  }
  identical(as.vector(one("a")), as.vector(one("b"))) && !anyNA(one("a"))
}

test_that("a key that is a covariate in every table is named", {
  tabs <- ward_pair(rep(wards, 10L), rep(wards, 6L))
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  out <- lost_joins(tabs, roles = r)
  expect_length(out$said, 1L)
  expect_match(out$said, "\"ward\" is not linked in \"a\" and \"b\"")
  expect_false(joins(out$m, tabs))
  # Each piece of advice restores the join.
  named <- lost_joins(tabs, roles = r, links = "ward")
  expect_length(named$said, 0L)
  expect_true(joins(named$m, tabs))
  r <- lapply(r, set_role, "ward", role = "design", action = "alias")
  stated <- lost_joins(tabs, roles = r)
  expect_length(stated$said, 0L)
  expect_true(joins(stated$m, tabs))
})

test_that("a whole-number key that is a covariate in every table is named", {
  tabs <- ward_pair(rep(1:12, 10L), rep(as.numeric(1:12), 6L))
  for (mode in c("local", "collaborate")) {
    r <- lapply(tabs, propose_roles, mode = mode, detect = FALSE)
    out <- lost_joins(tabs, roles = r)
    expect_length(out$said, 1L)
    expect_match(out$said, "simulated as a measurement", label = mode)
    expect_true(joins(lost_joins(tabs, roles = r, links = "ward")$m, tabs))
  }
})

test_that("a shared measurement and labels with no value in common are not named", {
  tabs <- ward_pair(rep(wards, 10L), rep(paste0("X", 1:12), 6L))
  tabs$a$dose <- rep(c(0.5, 1.5, 2.5), 40L)
  tabs$b$dose <- rep(c(0.5, 1.5, 2.5), 24L)
  tabs$a$count <- rep(1:20, 6L)
  tabs$b$count <- rep(11:34, 3L)
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  expect_length(lost_joins(tabs, roles = r)$said, 0L)
})

test_that("the clone that loses a default-dropped key is named", {
  tabs <- ward_pair(rep(wards, 10L), wards)
  for (mode in c("null", "collaborate")) {
    r <- lapply(tabs, propose_roles, mode = mode, detect = FALSE)
    out <- lost_joins(tabs, roles = r)
    expect_false("ward" %in% names(synthetic(out$m)$b))
    expect_length(out$said, 1L)
    expect_match(out$said, "not linked in \"a\"", label = mode)
    expect_match(out$said, "dropped by default in \"b\"", label = mode)
  }
})

# Three tables with a coded `site`, and `gen` a treatment in the first only.
gen_tables <- function() {
  one <- function(nm) {
    x <- data.frame(
      site = rep(wards, each = 10L), gen = rep(paste0("g", 1:10), 12L),
      y = round(sin(1:120 * nchar(nm)), 3)
    )
    stats::setNames(x, c("site", "gen", nm))
  }
  list(a = one("y"), b = one("zz"), c = one("www"))
}

gen_roles <- function(tabs) {
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  r <- lapply(r, set_role, "site", role = "design", action = "alias")
  r$a <- set_role(r$a, "gen", role = "treatment")
  r
}

test_that("the advice on `links` names the automatic links too", {
  tabs <- gen_tables()[c("a", "b")]
  r <- gen_roles(tabs)
  out <- lost_joins(tabs, roles = r)
  expect_length(out$said, 1L)
  expect_match(out$said, "links = c(\"site\", \"gen\")", fixed = TRUE)
  expect_no_match(out$said, "also codes")
  # Followed as written, it keeps the first join and adds the second.
  m <- lost_joins(tabs, roles = r, links = c("site", "gen"))$m
  expect_true(joins(m, tabs, "site"))
  expect_true(joins(m, tabs, "gen"))
})

test_that("the advice says when `links` would bring back a dropped column", {
  tabs <- gen_tables()
  r <- gen_roles(tabs)
  r$c <- set_role(r$c, "site", action = "drop")
  out <- lost_joins(tabs, roles = r)
  expect_length(out$said, 1L)
  expect_match(out$said, "also codes \"site\" in \"c\"")
  m <- lost_joins(tabs, roles = r, links = c("site", "gen"))$m
  expect_true("site" %in% names(synthetic(m)$c))
})

test_that("a covariate named in `links` is high where one row holds a level", {
  tabs <- ward_pair(rep(wards, 10L), wards)
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  r$b <- set_role(r$b, "ward", role = "covariate", action = "alias")
  m <- suppressWarnings(
    mask_set(tabs, roles = r, links = "ward", seed = 1L, quiet = TRUE),
    classes = "masque_high_leakage"
  )
  graded <- vapply(m@audit, function(x) x$leakage_class[x$col == "ward"], "")
  expect_identical(graded, c(a = "medium", b = "high"))
})

test_that("the note of a linked noise column does not call it a noise draw", {
  tabs <- ward_pair(rep(wards, 10L), rep(wards, 6L))
  r <- lapply(tabs, propose_roles, mode = "null", detect = FALSE)
  m <- mask_set(tabs, roles = r, links = "ward", seed = 1L, quiet = TRUE)
  note <- m@audit$a$notes[m@audit$a$col == "ward"]
  expect_match(note, "linked")
  expect_no_match(note, "noise")
})

test_that("a warning names a table whose name holds braces and quotes", {
  tabs <- ward_pair(rep(wards, 10L), rep(wards, 6L))
  names(tabs) <- c("a", "b \"{x}")
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  out <- lost_joins(tabs, roles = r)
  expect_length(out$said, 1L)
  expect_match(out$said, "{x}", fixed = TRUE)
  expect_match(out$said, "pass `links = \"ward\"`", fixed = TRUE)
})
