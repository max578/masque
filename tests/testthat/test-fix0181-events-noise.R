# Event times with the action noise come from the summary of each gap, so a
# default clone repeats a real time no more often than chance.

noise_events <- list(
  time = c("t_rec", "t_dth"), status = c("s_rec", "s_dth")
)

# Whole days over about 0 to 9000, so that a chance match is rare.
follow_up <- function(n = 60L) {
  withr::with_seed(42L, {
    s_rec <- stats::rbinom(n, 1L, 0.6)
    s_dth <- stats::rbinom(n, 1L, 0.4)
    t_rec <- round(1 + stats::rexp(n, 1 / 900))
    later <- t_rec + 1 + round(stats::rexp(n, 1 / 1500))
    data.frame(
      arm = rep(c("A", "B"), n / 2), t_rec = t_rec, s_rec = s_rec,
      t_dth = ifelse(s_rec == 1L, later, t_rec), s_dth = s_dth
    )
  })
}

event_roles <- function(d) {
  r <- hushed(propose_roles(d, detect = FALSE))
  r <- set_role(r, "arm", role = "treatment")
  set_role(r, setdiff(names(d), "arm"), role = "outcome")
}

event_clone <- function(d, seed, ...) {
  mask(d, event_roles(d), seed = seed, events = noise_events, ...)
}

test_that("a clone time is a real time no more often than chance", {
  d <- follow_up()
  expect_true(all(event_roles(d)$action[-1L] == "noise"))
  # Draws from the eleven published points, made here with base R.
  points <- stats::quantile(d$t_rec, c(0.01, 1:9 / 10, 0.99), names = FALSE)
  u <- withr::with_seed(1L, stats::runif(20000L))
  chance <- mean(round(stats::approx(0:10 / 10, points, u)$y) %in% d$t_rec)
  s <- lapply(1:20, function(k) synthetic(event_clone(d, k)))
  hit <- mean(vapply(s, function(x) mean(x$t_rec %in% d$t_rec), numeric(1L)))
  expect_lt(hit, chance + 0.05)
  # The longest follow-up belongs to one person.
  top <- vapply(s, function(x) max(x$t_dth), numeric(1L))
  expect_false(any(top == max(d$t_dth)))
})

test_that("times stay in order, with their zero gaps, counts and storage", {
  d <- follow_up()
  d$t_rec <- as.integer(d$t_rec)
  for (noise in c("summary", "standard")) {
    for (k in 1:10) {
      s <- synthetic(event_clone(d, k, noise = noise))
      expect_true(all(s$t_dth >= s$t_rec), info = noise)
      expect_true(all(s$t_rec >= 0), info = noise)
      expect_identical(s$t_dth[s$s_rec == 0L], as.numeric(s$t_rec[s$s_rec == 0L]))
      expect_identical(table(s$s_rec, s$s_dth), table(d$s_rec, d$s_dth))
      expect_type(s$t_rec, "integer")
    }
  }
})

test_that("noise = 'standard' puts the gaps on the fixed scale", {
  d <- follow_up()
  s <- synthetic(event_clone(d, 1L, noise = "standard"))
  # A Poisson(5) draw passes 40 with probability below 1e-15.
  expect_lt(max(s$t_rec), 40)
  expect_lt(max(s$t_dth), 80)
})

test_that("a rare status pattern needs no pooling and copies no time", {
  d <- follow_up()
  d$s_dth <- 0L
  d$s_dth[1:2] <- 1L
  z <- caught(event_clone(d, 1L))
  expect_null(z$error)
  expect_false("masque_events_pooled" %in% z$warnings)
})

test_that("the audit and the recipe say how event columns were made", {
  d <- follow_up()
  d$y <- withr::with_seed(2L, stats::rnorm(60L))
  m <- event_clone(d, 1L)
  note <- stats::setNames(m@audit$notes, m@audit$col)
  expect_match(note[["y"]], "independent draws")
  expect_match(note[["t_rec"]], "sum of gaps, each drawn on its own")
  expect_match(note[["s_rec"]], "real status patterns, moved between rows")
  expect_match(recipe(m)@warnings, "gaps drawn from a summary", all = FALSE)
  again <- audit_mask(m, original = d, print = FALSE)
  expect_identical(again$notes, m@audit$notes)
})
