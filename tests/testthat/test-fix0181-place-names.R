# In collaborate mode the real names of places never stay in a clone unasked. A
# column named as a site or a trial is coded in place. Another place column that
# detection is unsure of is coded as an ordinary column, with a warning.

place_names <- c("Roseworthy", "Minnipa", "Loxton", "Kapunda", "Clare")

# Each place grows each of eight varieties `reps` times.
place_trial <- function(col, reps = 1L, text = FALSE) {
  d <- expand.grid(
    rep = seq_len(reps), variety = paste0("v", 1:8), place = place_names,
    stringsAsFactors = !text
  )
  d$yield <- withr::with_seed(1L, round(stats::rnorm(nrow(d), 3, 0.5), 2))
  names(d)[3L] <- col
  if (reps == 1L) d$rep <- NULL
  d
}

plan_of <- function(roles, col) {
  paste(roles$role[roles$col == col], roles$action[roles$col == col], sep = "/")
}

shows_names <- function(clone, col) {
  any(as.character(clone[[col]]) %in% place_names)
}

# Whether each real label has one code, and each code one label.
in_place <- function(x, y) {
  pairs <- unique(data.frame(as.character(x), as.character(y)))
  !anyDuplicated(pairs[[1L]]) && !anyDuplicated(pairs[[2L]])
}

test_that("a column named as a site or trial is coded in place", {
  cols <- c("site", "trial", "env", "Site Name", "trial_site", "environment")
  for (col in cols) {
    for (reps in c(1L, 3L)) {
      for (detect in c(TRUE, FALSE)) {
        d <- place_trial(col, reps, text = detect)
        r <- hushed(propose_roles(d, mode = "collaborate", detect = detect))
        expect_identical(plan_of(r, col), "design/alias", info = col)
        nm <- make.names(col)
        m <- hushed(mask(d, r, mode = "collaborate", seed = 1L))
        expect_false(shows_names(synthetic(m), nm), info = col)
        expect_true(in_place(d[[col]], synthetic(m)[[nm]]), info = col)
        back <- unmask(synthetic(m), recipe(m))
        expect_identical(as.character(back[[col]]), as.character(d[[col]]))
      }
    }
  }
})

test_that("two place columns of a trial with a site are coded without a leak", {
  d <- place_trial("site", 2L)
  d$location <- factor(paste0("Loc ", d$site))
  z <- caught(masque(
    d, mode = "collaborate", seed = 1L, ask = FALSE, quiet = TRUE
  ))
  s <- synthetic(z$value)
  expect_false(shows_names(s, "site"))
  expect_false(any(as.character(s$location) %in% levels(d$location)))
})

test_that("the owner's keep is respected, and a number stays as it is", {
  d <- place_trial("site")
  r <- hushed(propose_roles(d, mode = "collaborate"))
  kept <- set_role(r, "site", action = "keep")
  s <- synthetic(hushed(mask(d, kept, mode = "collaborate", seed = 1L)))
  expect_identical(as.character(s$site), as.character(d$site))

  # A keep stated on a table proposed for local mode is an edit as well.
  local <- hushed(propose_roles(d, mode = "local"))
  expect_identical(plan_of(local, "site"), "design/keep")
  moved <- hushed(roles_validate(local, d, mode = "collaborate"))
  expect_identical(plan_of(moved, "site"), "design/alias")
  stated <- set_role(local, "site", action = "keep")
  moved <- hushed(roles_validate(stated, d, mode = "collaborate"))
  expect_identical(plan_of(moved, "site"), "design/keep")

  d$site <- as.integer(d$site)
  r <- hushed(propose_roles(d, mode = "collaborate"))
  expect_identical(plan_of(r, "site"), "design/keep")
})

test_that("a role or an action set to its default codes the names too", {
  d <- place_trial("site")
  r <- hushed(propose_roles(d, mode = "collaborate"))
  expect_identical(
    plan_of(set_role(r, "site", role = "design"), "site"), "design/alias"
  )
  r$action[r$col == "site"] <- NA
  filled <- hushed(roles_validate(r, d, mode = "collaborate"))
  expect_identical(plan_of(filled, "site"), "design/alias")
  # Other design labels still take keep.
  expect_identical(
    plan_of(set_role(r, "variety", role = "design"), "variety"), "design/keep"
  )
})

test_that("an unsure place column is coded, shuffled and warned about", {
  for (col in c("farm", "region", "location")) {
    d <- place_trial(col)
    out <- withr::local_tempfile(fileext = ".csv")
    z <- caught(masque(
      d, mode = "collaborate", seed = 1L, ask = FALSE, quiet = TRUE, out = out
    ))
    expect_true("masque_detected_role_not_applied" %in% z$warnings, info = col)
    s <- synthetic(z$value)
    expect_false(shows_names(s, col), info = col)
    expect_false(in_place(d[[col]], s[[col]]), info = col)
    expect_identical(plan_of(recipe(z$value)@roles, col), "covariate/alias")
    expect_false(any(grepl(place_names[1L], readLines(out))), info = col)
  }
})

test_that("the call in the warning hides the names and keeps the layout", {
  d <- place_trial("farm")
  w <- NULL
  r <- withCallingHandlers(
    propose_roles(d, mode = "collaborate"),
    masque_detected_role_not_applied = function(e) {
      w <<- e
      invokeRestart("muffleWarning")
    }
  )
  call <- "set_role(roles, \"farm\", role = \"design\", action = \"alias\")"
  expect_identical(w$calls, call)
  expect_match(conditionMessage(w), call, fixed = TRUE)
  confirmed <- eval(parse(text = call), list(roles = r, set_role = set_role))
  z <- caught(mask(d, confirmed, mode = "collaborate", seed = 1L))
  s <- synthetic(z$value)
  expect_identical(z$warnings, character())
  expect_false(shows_names(s, "farm"))
  expect_true(in_place(d$farm, s$farm))
  # Each farm grows each variety once, as in the source.
  expect_true(all(table(s$farm, s$variety) == 1L))
})

test_that("two competing place columns are coded, in one table and in a set", {
  farms <- c("Smith", "Jones", "Nguyen", "Rossi")
  d <- expand.grid(
    farm = farms, variety = paste0("V", 1:6), plot = 1:2,
    stringsAsFactors = TRUE
  )
  d$region <- factor(c("Mallee", "Wimmera")[(as.integer(d$farm) > 2) + 1L])
  d$plot <- NULL
  d$yield <- withr::with_seed(2L, round(stats::rnorm(48L, 3, 0.5), 2))
  one <- caught(masque(
    d, mode = "collaborate", seed = 1L, ask = FALSE, quiet = TRUE
  ))
  set <- caught(mask_set(
    list(a = d, b = data.frame(k = 1:20, v = 1:20 + 0.5)),
    mode = "collaborate", seed = 1L, quiet = TRUE
  ))
  for (z in list(one, set)) {
    s <- synthetic(z$value)
    if (!is.data.frame(s)) s <- s$a
    shown <- unlist(lapply(s, as.character))
    expect_false(any(c(farms, "Mallee", "Wimmera") %in% shown))
    expect_identical(sum(z$warnings == "masque_detected_role_not_applied"), 1L)
  }
  expect_match(
    set$texts[set$warnings == "masque_detected_role_not_applied"],
    "set_role(roles[[\"a\"]], \"farm\", role = \"design\", action = \"alias\")",
    fixed = TRUE
  )
})

test_that("a plan made for another mode warns when it is used in collaborate", {
  d <- place_trial("farm")
  for (mode in c("null", "local")) {
    r <- hushed(propose_roles(d, mode = mode))
    z <- caught(mask(d, r, mode = "collaborate", seed = 1L))
    expect_identical(
      sum(z$warnings == "masque_detected_role_not_applied"), 1L, info = mode
    )
    expect_false(shows_names(synthetic(z$value), "farm"), info = mode)
  }
  # A column already named by the proposal is not named again.
  gen <- expand.grid(rep = 1:4, gen = paste0("L", 1:10))
  gen$yield <- withr::with_seed(8L, stats::rnorm(40L))
  r <- hushed(propose_roles(gen, mode = "null"))
  z <- caught(mask(gen, r, mode = "collaborate", seed = 1L))
  expect_false("masque_detected_role_not_applied" %in% z$warnings)
})

test_that("a sure farm column is coded in place without a warning", {
  d <- place_trial("farm", 3L)
  z <- caught(propose_roles(d, mode = "collaborate"))
  expect_identical(plan_of(z$value, "farm"), "design/alias")
  expect_identical(z$warnings, character())
})

test_that("the default mode codes an unsure place in place, as before", {
  d <- place_trial("farm")
  z <- caught(propose_roles(d, mode = "null"))
  expect_identical(plan_of(z$value, "farm"), "design/alias")
  expect_identical(z$warnings, character())
})
