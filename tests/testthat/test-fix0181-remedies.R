# What a refusal or warning advises can be followed and clears the finding.

contacts <- function() {
  withr::with_seed(4L, data.frame(
    contact_email = sprintf("grower%d@example.org", 1:40),
    rare = factor(c("one", rep(c("two", "three", "four"), 13L))),
    yield = round(stats::rnorm(40L, 5), 2)
  ))
}

flagged_roles <- function() {
  r <- hushed(propose_roles(contacts(), mode = "collaborate", detect = FALSE))
  r <- set_role(r, "contact_email", role = "covariate", action = "keep")
  set_role(r, "rare", role = "covariate", action = "alias")
}

mask_contacts <- function(r) {
  hushed(mask(contacts(), r, mode = "collaborate", seed = 1L))
}

test_that("the write refusal advises what clears each finding", {
  e <- caught(.gate_release(mask_contacts(flagged_roles())))$error
  expect_s3_class(e, "masque_blocked_write")
  expect_match(said(e), "action = \"drop\"", fixed = TRUE)
  expect_no_match(said(e), "Re-role, alias, or drop")

  r <- set_role(flagged_roles(), c("contact_email", "rare"), action = "drop")
  expect_no_error(.gate_release(mask_contacts(r)))
  # Noise clears the one-row label, and not the personal column.
  r <- set_role(flagged_roles(), "contact_email", action = "drop")
  r <- set_role(r, "rare", action = "noise")
  expect_no_error(.gate_release(mask_contacts(r)))
  r <- set_role(flagged_roles(), c("contact_email", "rare"), action = "noise")
  expect_identical(.audit_high_cols(mask_contacts(r)), "contact_email")
})

test_that("a flagged column that links names is cleared as advised", {
  hosp <- sprintf("H%02d", 1:20)
  tables <- list(
    p = data.frame(hospital = rep(hosp, 5L), crp = 1:100 / 7),
    h = data.frame(hospital = hosp, beds = 101:120)
  )
  roles <- lapply(tables, function(d) {
    hushed(propose_roles(d, mode = "collaborate"))
  })
  set_of <- function(tables, roles, links) {
    hushed(mask_set(tables, roles, mode = "collaborate", links = links,
                    seed = 1L, quiet = TRUE))
  }
  e <- caught(.gate_release(set_of(tables, roles, "hospital")))$error
  expect_s3_class(e, "masque_blocked_write")
  expect_match(said(e), "take it out of `links` or out of the table",
               fixed = TRUE)
  dropped <- roles
  dropped$h <- set_role(dropped$h, "hospital", action = "drop")
  expect_no_error(.gate_release(set_of(tables, dropped, NULL)))
  tables$h$hospital <- NULL
  roles$h <- hushed(propose_roles(tables$h, mode = "collaborate"))
  z <- caught(set_of(tables, roles, NULL))
  expect_no_error(.gate_release(z$value))
})

test_that("a short column is not advised to be kept", {
  d <- data.frame(site = letters[1:4], rain = c(401.5, 288.2, 265.9, 571.3))
  r <- propose_roles(d, mode = "collaborate", detect = FALSE)
  e <- caught(mask(d, r, mode = "collaborate", seed = 1L))$error
  expect_s3_class(e, "masque_too_few_rows_refusal")
  expect_match(said(e), "Drop that column")
  expect_match(said(e), "`keep` would show its real values", fixed = TRUE)
})

sited <- function() {
  data.frame(
    site = rep(letters[1:5], 3L), lat = -34 - 1:15 / 7, lon = 138 + 1:15 / 9,
    yield = 1:15 / 4
  )
}
kept_coords <- function() {
  r <- hushed(propose_roles(sited(), detect = FALSE))
  set_role(r, c("lat", "lon"), action = "keep")
}

test_that("a set is not advised arguments that it refuses", {
  d <- sited()
  e <- caught(mask_set(
    list(plots = d), list(plots = kept_coords()), seed = 1L, quiet = TRUE
  ))$error
  expect_s3_class(e, "masque_unmasked_coords")
  expect_no_match(said(e), "allow_unmasked_coords")
  expect_match(said(e), "action = \"drop\"", fixed = TRUE)
  expect_match(said(e), "mask_set", fixed = TRUE)
  # mask() takes both arguments and still names them.
  e <- caught(mask(d, kept_coords(), seed = 1L))$error
  expect_match(said(e), "allow_unmasked_coords")
})

test_that("a site that finds no land gets advice that mask() can follow", {
  skip_if_not_installed("maps")
  d <- sited()
  d$lat <- -50
  d$lon <- 110
  z <- caught(mask(d, kept_coords(), seed = 1L, coords = c(lat = "lat", lon = "lon")))
  txt <- said(z$texts[z$warnings == "masque_geo_unplaced"])
  expect_match(txt, "Widen the radii")
  expect_no_match(txt, "Increase `?max_tries")
})

test_that("a set refuses a plan and says what separate calls lose", {
  d <- sited()
  p <- masque_plan(hushed(propose_roles(d, detect = FALSE)))
  e <- caught(mask_set(list(a = d, b = d), list(a = p, b = p), seed = 1L))$error
  expect_s3_class(e, "masque_plan_unsupported_refusal")
  expect_match(said(e), "plan@roles", fixed = TRUE)
  expect_match(said(e), "no longer join")
  z <- caught(mask_set(
    list(a = d, b = d), list(a = p@roles, b = p@roles), seed = 1L, quiet = TRUE
  ))
  expect_null(z$error)
})
