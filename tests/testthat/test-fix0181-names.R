# Names are data: never evaluated in a message, and read the same way by the
# proposal, the coordinate guard, the plan file and the audit.

.nm_bad <- "Yield {t/ha} {options(masque_ran = TRUE)}"

.nm_shown <- function(expr) {
  out <- character()
  txt <- utils::capture.output(withCallingHandlers(
    tryCatch(expr, error = function(e) out <<- c(out, conditionMessage(e))),
    message = function(m) {
      out <<- c(out, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      out <<- c(out, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  ))
  gsub("\\s+", " ", cli::ansi_strip(paste(c(txt, out), collapse = " ")))
}

.nm_expect_literal <- function(expr, what) {
  withr::local_options(masque_ran = NULL)
  shown <- .nm_shown(expr)
  expect_null(getOption("masque_ran"), label = what)
  expect_match(shown, "{t/ha}", fixed = TRUE, label = what)
  # cli reports a brace it tried to run and could not.
  expect_no_match(shown, "Could not evaluate", label = what)
}

test_that("a header holding braces prints as written and is never run", {
  withr::local_options(cli.width = 500L, width = 500L)
  df <- expand.grid(gen = sprintf("g%02d", 1:8), block = 1:4)
  names(df)[2L] <- .nm_bad
  df$y <- withr::with_seed(1, stats::rnorm(32L))
  det <- detect_design(df)
  det@warnings <- paste("check", .nm_bad)
  .nm_expect_literal(print(det), "detect_design")
  met <- detect_design(df)
  met@env_cols <- met@group_cols <- .nm_bad
  .nm_expect_literal(.print_met_scope(met), "multi-environment scope")
  for (slot in c("treatment_col", "block_cols", "env_cols")) {
    d2 <- detect_design(df)
    S7::prop(d2, slot) <- .nm_bad
    d2@scope_status <- if (slot == "env_cols") "review_required" else d2@scope_status
    .nm_expect_literal(print(d2), slot)
  }

  r <- quiet_detection(propose_roles(df, mode = "collaborate", detect = FALSE))
  r$role[r$col == .nm_bad] <- "id"
  r$action[r$col == .nm_bad] <- "scramble"
  .nm_expect_literal(roles_validate(r, df), "roles_validate")

  plain <- data.frame(gen = rep(letters[1:4], 8L), y = withr::with_seed(2, stats::rnorm(32L)))
  m <- suppressWarnings(mask(
    plain, set_role(quiet_detection(propose_roles(plain)), "gen", role = "treatment"), seed = 1L
  ))
  rec <- recipe(m)
  rec@warnings <- paste("note on", .nm_bad)
  .nm_expect_literal(print(rec), "recipe warnings")
  rec@level_maps <- stats::setNames(list(c(a = "b")), .nm_bad)
  .nm_expect_literal(reveal_maps(rec), "reveal_maps")

  aud <- audit_mask(m, print = FALSE)
  aud$col[1L] <- .nm_bad
  .nm_expect_literal(.print_audit(aud, "null", table = .nm_bad), "audit")

  one <- data.frame(key = sprintf("k%02d", 1:20), v = withr::with_seed(3, stats::rnorm(20L)))
  tabs <- stats::setNames(list(one, one), c(.nm_bad, "other"))
  rs <- lapply(tabs, function(t) {
    set_role(quiet_detection(propose_roles(t, detect = FALSE)), "key", role = "design", action = "alias")
  })
  .nm_expect_literal(
    ms <- mask_set(tabs, roles = rs, seed = 1L, quiet = FALSE), "mask_set"
  )
  .nm_expect_literal(print(ms), "print masque_set")
  .nm_expect_literal(print(recipe(ms)), "print bundle")
  .nm_expect_literal(masque(tabs, seed = 1L, ask = FALSE), "masque on a set")
})

test_that("a control spec, controls and a plan print names as written", {
  withr::local_options(cli.width = 500L, width = 500L)
  bad <- function(what) paste(what, .nm_bad)
  df <- expand.grid(gen = sprintf("g%02d", 1:6), block = 1:4, site = 1:3)
  df$y <- withr::with_seed(1, stats::rnorm(72L))
  df$rain <- withr::with_seed(2, stats::rnorm(72L))
  names(df) <- c(bad("gen"), bad("block"), bad("site"), bad("y"), bad("rain"))
  spec <- control_spec(
    on = bad("gen"), target = bad("y"), effect = list(sd = 0.5),
    strata = bad("site"), grain = stats::setNames(list(bad("site")), bad("rain")),
    n = 2L, seed = 1L
  )
  .nm_expect_literal(print(spec), "spec")
  shifts <- stats::setNames(c(1, -1), c(bad("a"), "b"))
  .nm_expect_literal(
    print(control_spec(on = "gen", target = "y", effect = shifts, n = 2L, seed = 1L)),
    "level names of an effect"
  )
  .nm_expect_literal(
    print(control_spec(on = "gen", unit = bad("plot"), n = 2L, seed = 1L)), "unit"
  )

  r <- quiet_detection(propose_roles(df, mode = "collaborate", detect = FALSE))
  r <- set_role(r, bad("gen"), role = "treatment")
  r <- set_role(r, c(bad("block"), bad("site")), role = "design", action = "keep")
  r <- set_role(r, bad("y"), role = "outcome")
  r <- set_role(r, bad("rain"), role = "covariate")
  ctl <- suppressWarnings(controls(df, r, spec))
  # The rain column varies within a site, so the object also carries a note.
  expect_length(ctl@notes, 1L)
  .nm_expect_literal(print(ctl), "controls")

  plan <- masque_plan(r, controls = stats::setNames(list(spec), bad("main")))
  .nm_expect_literal(print(plan), "plan")
  skip_if_not_installed("yaml")
  path <- withr::local_tempfile(fileext = ".yaml")
  save_plan(plan, path)
  .nm_expect_literal(print(read_plan(path)), "plan from a file")
})

test_that("an unused argument and a recipe header are shown as written", {
  df <- data.frame(gen = rep(letters[1:4], 8L), y = withr::with_seed(2, stats::rnorm(32L)))
  extra <- stats::setNames(list(1), .nm_bad)
  .nm_expect_literal(do.call(mask, c(list(df), extra)), "mask")
  .nm_expect_literal(do.call(mask_set, c(list(list(a = df, b = df)), extra)), "mask_set")
  rec <- recipe(quiet_detection(mask(df, propose_roles(df), seed = 1L)))
  rec@masque_version <- .nm_bad
  .nm_expect_literal(print(rec), "recipe version")
  rs <- recipe(quiet_detection(mask_set(list(a = df, b = df), seed = 1L, quiet = TRUE)))
  rs@masque_version <- .nm_bad
  .nm_expect_literal(print(rs), "bundle version")
})

test_that("coordinate names are read across separators, digits and case", {
  coord <- c(
    "lat", "latitude", "lon", "longitude", "gps_x", "long", "Long", "easting",
    "northing", "utm", "WGS84", "decimal_lat", "site_lat", "site_lon",
    "lat_dd", "GPS_S", "X.lat", "SiteLat", "lat1", "Lat1", "lon_dd", "lng",
    "utm_e", "LONG", "site.long", "SiteLong", "long_dd", "decimalLatitude"
  )
  plain <- c(
    "long_term_yield", "plate", "lateral", "latency", "latent_heat", "flat",
    "longevity", "belong", "platelet", "slat", "yield", "row", "x", "y",
    "salon", "translation"
  )
  expect_identical(coord[!.is_coord_name(coord)], character())
  expect_identical(plain[.is_coord_name(plain)], character())
  df <- as.data.frame(lapply(stats::setNames(coord, coord), function(i) {
    withr::with_seed(5, 138 + stats::runif(30L) / 100)
  }), check.names = FALSE)
  for (mode in c("null", "collaborate", "local")) {
    r <- propose_roles(df, mode = mode, detect = FALSE)
    expect_identical(unique(r$action), "drop", label = mode)
    expect_true(all(r$pii_suspected))
  }
  for (nm in c("site_lat", "lng", "utm_e")) {
    d <- stats::setNames(data.frame(v = df[[1L]], z = df[[2L]]), c(nm, "z"))
    r <- set_role(propose_roles(d, detect = FALSE), nm, action = "keep")
    expect_error(suppressWarnings(mask(d, r)), class = "masque_unmasked_coords")
  }
})

test_that("personal names with other spellings are flagged", {
  pii <- c("date_of_birth", "birth_date", "birthday", "DateOfBirth", "mobile", "mobile_no", "medicare_no")
  expect_true(all(.is_pii_name(pii)))
  expect_false(any(.is_pii_name(c("mobile_nitrogen", "birth_weight", "yield"))))
  r <- propose_roles(data.frame(PatientID = 1:30, v = stats::rnorm(30L)), detect = FALSE)
  expect_identical(r$role[1L], "id")
  expect_identical(r$action[1L], "drop")
})

test_that("the personal-data flag survives a plan file", {
  skip_if_not_installed("yaml")
  df <- data.frame(
    contact_email = sprintf("p%02d@example.org", 1:30),
    gen = rep(letters[1:5], 6L), y = withr::with_seed(6, stats::rnorm(30L)),
    stringsAsFactors = FALSE
  )
  r <- propose_roles(df, mode = "collaborate", detect = FALSE)
  r <- set_role(r, "gen", role = "treatment")
  r <- set_role(r, "contact_email", action = "keep")
  path <- withr::local_tempfile(fileext = ".yaml")
  save_plan(masque_plan(r), path)
  grade <- function(plan) {
    a <- audit_mask(suppressWarnings(mask(df, plan, mode = "collaborate", seed = 1L)), print = FALSE)
    a$leakage_class[a$col == "contact_email"]
  }
  expect_identical(grade(read_plan(path)), "high")
  # A file from 0.18.0 holds no flag; the names give it back.
  old <- yaml::read_yaml(path)
  old$roles <- lapply(old$roles, function(x) x[c("col", "role", "action", "kind")])
  yaml::write_yaml(old, path)
  expect_identical(grade(read_plan(path)), "high")
  # A roles table without the column is graded by name too.
  bare <- as.data.frame(r)[c("col", "role", "action", "kind")]
  a <- audit_mask(suppressWarnings(mask(df, bare, mode = "collaborate", seed = 1L)), print = FALSE)
  expect_identical(a$leakage_class[a$col == "contact_email"], "high")
})

test_that("set_role() on a table without a mode takes the null defaults", {
  df <- data.frame(farm = sprintf("f%02d", 1:30), y = stats::rnorm(30L))
  r <- propose_roles(df, detect = FALSE)
  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(r, path, row.names = FALSE)
  back <- set_role(utils::read.csv(path), "farm", role = "id")
  expect_identical(back$action[back$col == "farm"], "drop")
})

test_that("an unknown key in a coords entry stops the call", {
  df <- data.frame(lat = -34.5, lon = 138.7, y = withr::with_seed(7, stats::rnorm(30L)))
  r <- set_role(propose_roles(df, detect = FALSE), c("lat", "lon"), action = "keep")
  err <- expect_error(
    mask(df, r, coords = list(lat = "lat", lon = "lon", minkm = 50)),
    class = "masque_bad_coords_refusal"
  )
  expect_match(conditionMessage(err), "minkm")
  expect_error(
    mask(df, r, coords = list(list(lat = "lat", lon = "lon", 50))),
    class = "masque_bad_coords_refusal"
  )
  expect_no_error(suppressWarnings(mask(df, r, coords = list(
    lat = "lat", lon = "lon", min_km = 1, max_km = 2, on_land = FALSE
  ))))
})

test_that("a table with row names passes its own integrity check", {
  r <- propose_roles(mtcars, mode = "local", detect = FALSE)
  rec <- recipe(suppressWarnings(mask(mtcars, r, mode = "local", seed = 1L)))
  expect_no_error(suppressMessages(apply_recipe(mtcars, rec)))
  holed <- mtcars
  holed$mpg[3L] <- NA
  expect_error(apply_recipe(holed, rec), class = "masque_integrity_refusal")
})

test_that("`long` as a separate word is a coordinate, as in 0.18.0", {
  coord <- c(
    "long (deg)", "long..deg.", "Long.", "long.x", "long.y", "Long (E)",
    "long [WGS84]", "long.centroid", "paddock long.", "long_x", "long_y",
    "Long_E", "long_m", "long_deg_", "long_degrees", "latlon", "LatLon"
  )
  plain <- c(
    "long_term_yield", "long.term.yield", "long term yield", "LongTermMean",
    "long_grain", "longevity", "belong.x", "oblong"
  )
  expect_identical(coord[!.is_coord_name(coord)], character())
  expect_identical(plain[.is_coord_name(plain)], character())
  v <- withr::with_seed(7, 138 + stats::runif(30L) / 100)
  for (nm in c("long.x", "Long.", "long (deg)")) {
    d <- stats::setNames(data.frame(v = v, z = rev(v)), c(nm, "z"))
    for (mode in c("null", "collaborate")) {
      r <- propose_roles(d, mode = mode, detect = FALSE)
      expect_identical(r$action[1L], "drop", label = paste(nm, mode))
      r <- set_role(r, nm, action = "keep")
      expect_error(
        suppressWarnings(mask(d, r, mode = mode)),
        class = "masque_unmasked_coords"
      )
    }
  }
})
