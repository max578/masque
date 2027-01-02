# A join the source had and the clone set does not must be named in a warning,
# with advice that restores it and says what it shows.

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

# The remedy the warning gives, for each table.
as_key <- function(roles, cols) {
  lapply(roles, set_role, cols, role = "design", action = "alias")
}

test_that("a key that is a covariate in every table is named", {
  tabs <- ward_pair(rep(wards, 10L), rep(wards, 6L))
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  out <- lost_joins(tabs, roles = r)
  expect_length(out$said, 1L)
  expect_match(out$said, "\"ward\" is not linked in \"a\", \"b\": .*redrawn")
  expect_false(joins(out$m, tabs))
  stated <- lost_joins(tabs, roles = as_key(r, "ward"))
  expect_length(stated$said, 0L)
  expect_true(joins(stated$m, tabs))
})

test_that("the warning says what the remedy shows and gives no `links` value", {
  tabs <- ward_pair(rep(wards, 10L), rep(wards, 6L))
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  out <- lost_joins(tabs, roles = r)
  expect_match(out$said, "which rows share a value")
  expect_no_match(out$said, "links =", fixed = TRUE)
})

test_that("several lost keys share one warning, and its remedy restores all", {
  tabs <- ward_pair(rep(wards, 10L), rep(wards, 6L))
  tabs$a$lot <- rep(paste0("L", 1:6), each = 20L)
  tabs$b$lot <- rep(paste0("L", 1:6), 12L)
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  r <- lapply(r, set_role, c("ward", "lot"), role = "covariate", action = "alias")
  out <- lost_joins(tabs, roles = r)
  expect_length(out$said, 1L)
  expect_match(out$said, "\"ward\" is not linked")
  expect_match(out$said, "\"lot\" is not linked")
  stated <- lost_joins(tabs, roles = as_key(r, c("ward", "lot")))
  expect_length(stated$said, 0L)
  expect_true(joins(stated$m, tabs, "ward"))
  expect_true(joins(stated$m, tabs, "lot"))
})

test_that("a whole-number key of a lookup table is named", {
  tabs <- ward_pair(rep(1:12, 10L), as.numeric(1:12))
  for (mode in c("local", "collaborate")) {
    r <- lapply(tabs, propose_roles, mode = mode, detect = FALSE)
    r <- lapply(r, set_role, "ward", role = "covariate", action = "scramble")
    out <- lost_joins(tabs, roles = r)
    expect_length(out$said, 1L)
    expect_match(out$said, "simulated as a number", label = mode)
    expect_match(out$said, "Convert a numeric key to a factor first")
    keyed <- lapply(tabs, function(x) transform(x, ward = factor(ward)))
    r <- lapply(keyed, propose_roles, mode = mode, detect = FALSE)
    expect_true(joins(lost_joins(keyed, roles = as_key(r, "ward"))$m, keyed))
  }
})

test_that("flags, counts and scores of two samples are not named", {
  n <- 200L
  d <- withr::with_seed(3, data.frame(
    low = stats::rbinom(n, 1L, 0.3), visits = stats::rpois(n, 1),
    score = sample(1:5, n, TRUE), weight = round(stats::rnorm(n, 3000, 500))
  ))
  tabs <- list(a = d[1:100, ], b = d[101:200, ])
  for (mode in c("local", "collaborate")) {
    r <- lapply(tabs, propose_roles, mode = mode, detect = FALSE)
    r <- lapply(r, set_role, names(d), role = "covariate", action = "scramble")
    expect_length(lost_joins(tabs, roles = r)$said, 0L)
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
    expect_match(out$said, "in \"b\": dropped from the clone", label = mode)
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

test_that("the remedy for one key keeps the automatic links", {
  tabs <- gen_tables()[c("a", "b")]
  r <- gen_roles(tabs)
  out <- lost_joins(tabs, roles = r)
  expect_length(out$said, 1L)
  expect_match(out$said, "\"gen\" is not linked")
  expect_no_match(out$said, "\"site\"")
  m <- lost_joins(tabs, roles = as_key(r, "gen"))$m
  expect_true(joins(m, tabs, "site"))
  expect_true(joins(m, tabs, "gen"))
})

test_that("a column the owner dropped is called dropped, not masked", {
  tabs <- c(
    ward_pair(rep(wards, 10L), rep(wards, 6L)),
    list(c = data.frame(ward = rep(paste0("X", 1:12), 2L), v = sin(1:24)))
  )
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  r$c <- set_role(r$c, "ward", action = "drop")
  out <- lost_joins(tabs, roles = r, links = "ward")
  expect_false("ward" %in% names(synthetic(out$m)$c))
  expect_match(out$said, "\"ward\" is not linked in \"c\": dropped")
})

test_that("noise set by the owner in every table is not named", {
  tabs <- ward_pair(rep(wards, 10L), rep(wards, 6L))
  for (mode in c("null", "collaborate")) {
    r <- lapply(tabs, propose_roles, mode = mode, detect = FALSE)
    r <- lapply(r, set_role, "ward", role = "covariate", action = "noise")
    expect_length(lost_joins(tabs, roles = r)$said, 0L)
  }
})

test_that("a covariate named in `links` is high where one row holds a level", {
  keys <- list(labels = wards, numbers = 101:112)
  for (what in names(keys)) {
    tabs <- ward_pair(rep(keys[[what]], 10L), keys[[what]])
    for (mode in c("null", "collaborate")) {
      action <- if (mode == "null") "noise" else "scramble"
      r <- lapply(tabs, propose_roles, mode = mode, detect = FALSE)
      r <- lapply(r, set_role, "ward", role = "covariate", action = action)
      m <- suppressWarnings(
        mask_set(tabs, roles = r, links = "ward", seed = 1L, quiet = TRUE),
        classes = "masque_high_leakage"
      )
      where <- paste(what, mode)
      for (audit in list(m@audit, audit_mask(m, tabs, print = FALSE))) {
        graded <- vapply(audit, function(x) x$leakage_class[x$col == "ward"], "")
        expect_identical(graded, c(a = "medium", b = "high"), label = where)
      }
      expect_error(
        write_set(m, withr::local_tempdir()), "ward", label = where
      )
    }
  }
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
})
