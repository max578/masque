# Tables of a set are linked on a column when their values overlap pairwise.
# A table whose values overlap no other is left out of the link, with a warning.

link_sites <- sprintf("S%02d", 1:12)

# Twelve sites in a plot table and a site table, with no random draw.
linked_pair <- function() {
  list(
    plots = data.frame(
      site = rep(link_sites, 3L),
      y1 = round(4 + sin(seq_len(36L) * 1.7) / 2, 3)
    ),
    sites = data.frame(
      site = link_sites,
      rain = 400 + 17 * seq_len(12L)
    )
  )
}

# The pair and a third table with a `site` column that holds other sites.
pair_and_outsider <- function() {
  c(linked_pair(), list(other = data.frame(
    site = sprintf("Z%02d", 1:12),
    z = round(cos(seq_len(12L) * 1.3), 3)
  )))
}

# Roles with `site` stated as a design column in every table: labels are
# aliased, and a number or a date can only be kept.
link_roles <- function(tabs) {
  lapply(tabs, function(x) {
    r <- propose_roles(x, detect = FALSE)
    labels <- is.character(x$site) || is.factor(x$site)
    set_role(r, "site", role = "design", action = if (labels) "alias" else "keep")
  })
}

# The set clone with the not-linked warning muffled.
quiet_set <- function(tabs, ...) {
  suppressWarnings(
    mask_set(tabs, roles = link_roles(tabs), seed = 1L, quiet = TRUE, ...),
    classes = "masque_table_not_linked"
  )
}

# Number of the twelve sites that carry the same alias in two tables.
same_alias <- function(m, a = "plots", b = "sites") {
  rec <- recipe(m)@recipes
  sum(rec[[a]]@level_maps$site[link_sites] ==
        rec[[b]]@level_maps$site[link_sites])
}

test_that("two tables that share their sites are linked", {
  m <- quiet_set(linked_pair())
  expect_length(recipe(m)@links, 1L)
  expect_identical(same_alias(m), 12L)
})

test_that("a third table with other sites leaves the first two linked", {
  m <- quiet_set(pair_and_outsider())
  links <- recipe(m)@links
  expect_length(links, 1L)
  expect_identical(links[[1L]]$name, "site")
  expect_setequal(links[[1L]]$tables, c("plots", "sites"))
  expect_identical(same_alias(m), 12L)
})

test_that("a join on the clone pairs each plot with its own site", {
  tabs <- pair_and_outsider()
  clone <- synthetic(quiet_set(tabs))
  # Rows keep their place, so the real site of each clone row is known here.
  plots <- data.frame(code = as.character(clone$plots$site),
                      plot_site = tabs$plots$site)
  sites <- data.frame(code = as.character(clone$sites$site),
                      site = tabs$sites$site)
  joined <- merge(plots, sites, by = "code")
  expect_identical(nrow(joined), 36L)
  expect_identical(joined$plot_site, joined$site)
})

test_that("the outside table joins to no row, as in the source", {
  tabs <- pair_and_outsider()
  expect_identical(nrow(merge(tabs$plots, tabs$other, by = "site")), 0L)
  clone <- synthetic(quiet_set(tabs))
  expect_identical(nrow(merge(clone$plots, clone$other, by = "site")), 0L)
  expect_identical(nrow(merge(clone$sites, clone$other, by = "site")), 0L)
  expect_false(any(clone$other$site %in% tabs$other$site))
})

test_that("a table left out of a link is named in a warning quiet keeps", {
  tabs <- pair_and_outsider()
  expect_warning(
    mask_set(tabs, roles = link_roles(tabs), seed = 1L, quiet = TRUE),
    "other", class = "masque_table_not_linked"
  )
  expect_no_warning(
    mask_set(linked_pair(), roles = link_roles(linked_pair()), seed = 1L,
             quiet = TRUE)
  )
})

# Two plots at each of `sites`, with a measurement of 2 * length(sites) values.
chain_table <- function(sites, shift) {
  n <- 2L * length(sites)
  data.frame(
    site = rep(sites, 2L),
    v = round(sin(seq_len(n) + shift), 3) + 20 * seq_len(n)
  )
}

test_that("tables that overlap in a chain form one link", {
  tabs <- list(
    north = chain_table(link_sites[1:8], 0),
    centre = chain_table(link_sites[5:12], 1),
    south = chain_table(c(link_sites[9:12], sprintf("Z%02d", 1:4)), 2)
  )
  expect_identical(length(intersect(tabs$north$site, tabs$south$site)), 0L)
  expect_no_warning(
    m <- mask_set(tabs, roles = link_roles(tabs), seed = 1L, quiet = TRUE)
  )
  links <- recipe(m)@links
  expect_length(links, 1L)
  expect_setequal(links[[1L]]$tables, c("north", "centre", "south"))
  # One code per site over the three tables, and 16 sites in all.
  maps <- lapply(recipe(m)@recipes, function(r) r@level_maps$site)
  codes <- unlist(unname(maps))
  per_site <- tapply(codes, names(codes), function(z) length(unique(z)))
  expect_true(all(per_site == 1L))
  expect_identical(length(unique(codes)), 16L)
})

test_that("a named link is made between the tables that overlap", {
  tabs <- pair_and_outsider()
  m <- quiet_set(tabs, links = "site")
  expect_length(recipe(m)@links, 1L)
  expect_identical(same_alias(m), 12L)
})

test_that("a named link of mixed type stops the call", {
  tabs <- linked_pair()
  tabs$plots$site <- rep(1:12, 3L)
  tabs$sites$site <- as.character(1:12)
  expect_error(
    mask_set(tabs, seed = 1L, links = "site", quiet = TRUE),
    "site", class = "masque_bad_links_refusal"
  )
})

test_that("a named link with no shared value stops the call", {
  tabs <- pair_and_outsider()[c("plots", "other")]
  expect_error(
    mask_set(tabs, roles = link_roles(tabs), seed = 1L, links = "site",
             quiet = TRUE),
    "site", class = "masque_bad_links_refusal"
  )
})

test_that("same-named columns that share nothing are left alone unasked", {
  tabs <- pair_and_outsider()[c("plots", "other")]
  expect_no_warning(
    m <- mask_set(tabs, roles = link_roles(tabs), seed = 1L, quiet = TRUE)
  )
  expect_length(recipe(m)@links, 0L)
})

# The pair and a third table whose `site` column holds `values`.
pair_and_third <- function(values) {
  c(linked_pair(), list(other = data.frame(
    site = values, z = round(cos(seq_len(12L) * 1.3), 3)
  )))
}

test_that("a third table of another type leaves the first two linked", {
  others <- list(
    integer = 101:112, double = 101:112 + 0.5,
    date = as.Date("2024-05-01") + 0:11, text_numbers_as_integer = 1:12
  )
  for (what in names(others)) {
    tabs <- pair_and_third(others[[what]])
    expect_warning(
      m <- mask_set(tabs, roles = link_roles(tabs), seed = 1L, quiet = TRUE),
      "other.*type", class = "masque_table_not_linked"
    )
    expect_setequal(recipe(m)@links[[1L]]$tables, c("plots", "sites"))
    expect_identical(same_alias(m), 12L, label = what)
    named <- quiet_set(tabs, links = "site")
    expect_identical(same_alias(named), 12L, label = what)
  }
})

test_that("a table that shares a value only across types is left out", {
  tabs <- linked_pair()
  tabs$plots$site <- rep(as.character(1:12), 3L)
  tabs$sites$site <- as.character(1:12)
  tabs$other <- data.frame(site = 1:12, z = round(cos(seq_len(12L)), 3))
  expect_warning(
    m <- mask_set(tabs, roles = link_roles(tabs), seed = 1L, quiet = TRUE),
    "other.*type", class = "masque_table_not_linked"
  )
  expect_setequal(recipe(m)@links[[1L]]$tables, c("plots", "sites"))
})

# The pair, and two tables that share a numeric `site` treatment.
two_typed_pairs <- function(action) {
  tabs <- linked_pair()
  tabs$codes <- data.frame(site = 101:112, z = round(cos(seq_len(12L)), 3))
  tabs$soils <- data.frame(site = 112:101, w = round(sin(seq_len(12L)), 3))
  r <- link_roles(tabs)
  for (nm in c("codes", "soils")) {
    r[[nm]] <- set_role(r[[nm]], "site", role = "treatment", action = action)
  }
  list(tabs = tabs, roles = r)
}

test_that("two linked pairs of different type keep codes of their own", {
  x <- two_typed_pairs("alias")
  expect_no_warning(m <- mask_set(x$tabs, roles = x$roles, seed = 1L, quiet = TRUE))
  expect_identical(
    lapply(recipe(m)@links, `[[`, "tables"),
    list(c("plots", "sites"), c("codes", "soils"))
  )
  expect_identical(same_alias(m), 12L)
  maps <- lapply(recipe(m)@recipes, function(r) r@level_maps$site)
  id <- as.character(101:112)
  expect_identical(maps$codes[id], maps$soils[id])
  expect_length(intersect(maps$codes[id], maps$plots[link_sites]), 0L)
  back <- unmask(synthetic(m), recipe(m))
  expect_equal(as.integer(as.character(back$codes$site)), 101:112)
})

test_that("a kept numeric pair is not coded with the labels", {
  x <- two_typed_pairs("keep")
  m <- suppressWarnings(
    mask_set(x$tabs, roles = x$roles, seed = 1L, quiet = TRUE),
    classes = "masque_high_leakage"
  )
  expect_length(recipe(m)@links, 1L)
  expect_identical(synthetic(m)$codes$site, 101:112)
})

test_that("a noise column in a third table leaves the first two linked", {
  tabs <- pair_and_third(link_sites)
  r <- link_roles(tabs)
  r$other <- set_role(r$other, "site", role = "covariate", action = "noise")
  expect_warning(
    m <- mask_set(tabs, roles = r, seed = 1L, quiet = TRUE),
    "other.*noise", class = "masque_table_not_linked"
  )
  expect_setequal(recipe(m)@links[[1L]]$tables, c("plots", "sites"))
  expect_identical(same_alias(m), 12L)
  # Naming the column links the noise table too, one row per site there.
  expect_warning(
    n <- mask_set(tabs, roles = r, seed = 1L, quiet = TRUE, links = "site"),
    "site", class = "masque_high_leakage"
  )
  expect_setequal(recipe(n)@links[[1L]]$tables, names(tabs))
})

test_that("a key drawn as noise beside a coded one is named in a warning", {
  tabs <- linked_pair()
  r <- link_roles(tabs)
  r$sites <- set_role(r$sites, "site", role = "covariate", action = "noise")
  expect_warning(
    m <- mask_set(tabs, roles = r, seed = 1L, quiet = TRUE),
    "sites.*noise", class = "masque_table_not_linked"
  )
  expect_length(recipe(m)@links, 0L)
  # Noise in every table is an ordinary measured column: nothing to say.
  r$plots <- set_role(r$plots, "site", role = "covariate", action = "noise")
  expect_no_warning(mask_set(tabs, roles = r, seed = 1L, quiet = TRUE))
})

# Two tables keyed by `grower`, a personal name, or by another name.
key_pair <- function(key = "grower") {
  tabs <- list(
    a = data.frame(k = rep(link_sites, 3L), y = round(sin(1:36), 3)),
    b = data.frame(k = link_sites, area = 50 + 3 * seq_len(12L))
  )
  lapply(tabs, function(x) stats::setNames(x, c(key, names(x)[2L])))
}

test_that("a shared column the owner drops is dropped from every table", {
  tabs <- key_pair()
  for (mode in c("null", "collaborate", "local")) {
    r <- lapply(tabs, propose_roles, mode = mode, detect = FALSE)
    r <- lapply(r, set_role, "grower", action = "drop")
    m <- mask_set(tabs, roles = r, seed = 1L, quiet = TRUE)
    expect_identical(lapply(synthetic(m), names), list(a = "y", b = "area"), label = mode)
    expect_length(recipe(m)@links, 0L)
    expect_identical(recipe(m)@recipes$a@roles$action[1L], "drop")
    # An edit of the table counts as well as set_role().
    r <- lapply(tabs, propose_roles, mode = mode, detect = FALSE)
    r <- lapply(r, function(x) {
      x$action[1L] <- "drop"
      x
    })
    m <- mask_set(tabs, roles = r, seed = 1L, quiet = TRUE)
    expect_identical(lapply(synthetic(m), names), list(a = "y", b = "area"), label = mode)
  }
})

test_that("a drop in one table leaves the link between the others", {
  tabs <- c(key_pair(), list(c = key_pair()$b))
  r <- lapply(tabs, function(x) {
    set_role(propose_roles(x, detect = FALSE), "grower", role = "design", action = "alias")
  })
  r$c <- set_role(r$c, "grower", action = "drop")
  expect_no_warning(m <- mask_set(tabs, roles = r, seed = 1L, quiet = TRUE))
  expect_identical(recipe(m)@links[[1L]]$tables, c("a", "b"))
  expect_identical(names(synthetic(m)$c), "area")
})

test_that("a column dropped for its personal name is not kept by a link", {
  tabs <- key_pair("farmer")
  m <- mask_set(tabs, seed = 1L, quiet = TRUE)
  expect_identical(lapply(synthetic(m), names), list(a = "y", b = "area"))
  # Naming it in `links` asks for the codes, and a warning says so.
  n <- suppressWarnings(
    mask_set(tabs, seed = 1L, quiet = TRUE, links = "farmer"),
    classes = c("masque_high_leakage", "masque_link_overrides_drop")
  )
  expect_true("farmer" %in% names(synthetic(n)$b))
  expect_length(recipe(n)@links, 1L)
})

test_that("a noise table that shares nothing with a link is named too", {
  reasons <- list(type = 101:112, match = sprintf("Z%02d", 1:12))
  for (why in names(reasons)) {
    tabs <- pair_and_third(reasons[[why]])
    r <- link_roles(tabs)
    r$other <- set_role(r$other, "site", role = "covariate", action = "noise")
    expect_warning(
      m <- mask_set(tabs, roles = r, seed = 1L, quiet = TRUE),
      paste0("other.*", why), class = "masque_table_not_linked"
    )
    expect_identical(same_alias(m), 12L, label = why)
  }
})

# Three trials that share `site`. The yields of the first two share values, as
# rounded yields do; the third lies apart.
trial_set <- function() {
  yields <- function(n, shift) round(4 + shift + sin(seq_len(n) * 1.7), 1)
  list(
    a = data.frame(site = rep(link_sites, 4L), yield = yields(48L, 0)),
    b = data.frame(site = rep(link_sites, 3L), yield = yields(36L, 0.1)),
    c = data.frame(site = rep(link_sites, 2L), yield = yields(24L, 500))
  )
}

test_that("a measured column that shares values is not linked or coded", {
  tabs <- trial_set()
  expect_gt(length(intersect(tabs$a$yield, tabs$b$yield)), 0L)
  for (mode in c("collaborate", "local", "null")) {
    for (role in c("outcome", "covariate")) {
      for (k in 2:3) {
        r <- lapply(tabs[seq_len(k)], function(x) {
          x <- propose_roles(x, mode = mode, detect = FALSE)
          x <- set_role(x, "site", role = "design", action = "alias")
          set_role(x, "yield", role = role)
        })
        where <- paste(mode, role, k)
        expect_no_warning(
          m <- mask_set(tabs[seq_len(k)], roles = r, seed = 1L, quiet = TRUE)
        )
        numeric <- vapply(synthetic(m), function(x) is.numeric(x$yield), NA)
        expect_true(all(numeric), label = where)
        links <- vapply(recipe(m)@links, `[[`, "", "name")
        expect_identical(unname(links), "site", label = where)
      }
    }
  }
})

test_that("a measured column is not coded under roles from another mode", {
  tabs <- trial_set()
  for (from in c("null", "collaborate")) {
    to <- setdiff(c("null", "collaborate"), from)
    r <- lapply(tabs, propose_roles, mode = from, detect = FALSE)
    m <- mask_set(tabs, roles = r, mode = to, seed = 1L, quiet = TRUE)
    numeric <- vapply(synthetic(m), function(x) is.numeric(x$yield), NA)
    expect_true(all(numeric), label = paste(from, "to", to))
  }
})

test_that("a numeric key is linked when it is coded, or named in `links`", {
  tabs <- list(
    a = data.frame(paddock = rep(101:112, 3L), y = round(sin(1:36), 3)),
    b = data.frame(paddock = 101:112, area = 50 + 3 * seq_len(12L))
  )
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  drawn <- lapply(r, set_role, "paddock", role = "covariate")
  expect_warning(
    m <- mask_set(tabs, roles = drawn, seed = 1L, quiet = TRUE),
    "\"paddock\" is not linked", class = "masque_table_not_linked"
  )
  expect_length(recipe(m)@links, 0L)
  coded <- lapply(r, set_role, "paddock", role = "treatment", action = "alias")
  runs <- list(
    coded = mask_set(tabs, roles = coded, seed = 1L, quiet = TRUE),
    named = suppressWarnings(
      mask_set(tabs, roles = drawn, links = "paddock", seed = 1L, quiet = TRUE),
      classes = "masque_high_leakage"
    )
  )
  for (what in names(runs)) {
    s <- synthetic(runs[[what]])
    expect_length(recipe(runs[[what]])@links, 1L)
    expect_identical(as.character(s$a$paddock),
                     rep(as.character(s$b$paddock), 3L), label = what)
  }
})

test_that("a number coded in one table and simulated in another is named", {
  tabs <- list(
    a = data.frame(rate = rep(101:112, 3L), y = round(sin(1:36), 3)),
    b = data.frame(rate = 101:112, area = 50 + 3 * seq_len(12L))
  )
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  r$a <- set_role(r$a, "rate", role = "treatment", action = "alias")
  r$b <- set_role(r$b, "rate", role = "covariate")
  expect_warning(
    m <- mask_set(tabs, roles = r, seed = 1L, quiet = TRUE),
    "\"b\".*simulated", class = "masque_table_not_linked"
  )
  expect_length(recipe(m)@links, 0L)
  expect_type(synthetic(m)$b$rate, "integer")
})

test_that("roles from another mode are resolved before the tables are linked", {
  tabs <- list(
    plots = data.frame(
      site = rep(link_sites, each = 8L),
      soil = rep(c("clay", "loam", "sand"), length.out = 96L),
      yield = round(5 + sin(seq_len(96L) * 1.7), 2)
    ),
    sites = data.frame(
      site = link_sites, soil = rep(c("clay", "loam", "sand"), 4L),
      rain = 300 + 17 * seq_along(link_sites)
    )
  )
  for (from in c("local", "collaborate")) {
    r <- lapply(tabs, propose_roles, mode = from, detect = FALSE)
    m <- suppressMessages(
      mask_set(tabs, roles = r, mode = "null", seed = NULL, quiet = TRUE)
    )
    s <- synthetic(m)
    code <- s$sites$site[match(tabs$plots$site, tabs$sites$site)]
    expect_identical(as.character(s$plots$site), as.character(code), label = from)
    # `soil` is a covariate: drawn as noise, never coded in place.
    links <- vapply(recipe(m)@links, `[[`, "", "name")
    expect_identical(unname(links), "site", label = from)
  }
})

test_that("an action left NA takes its default before the tables are linked", {
  tabs <- list(
    a = data.frame(site = rep(link_sites, 4L), y = round(sin(1:48), 3)),
    b = data.frame(site = link_sites, z = 50 + 3 * seq_along(link_sites))
  )
  r <- lapply(tabs, propose_roles, mode = "local", detect = FALSE)
  r <- lapply(r, function(x) {
    x$action[x$col == "site"] <- NA_character_
    x
  })
  m <- mask_set(tabs, roles = r, seed = 1L, quiet = TRUE)
  expect_length(recipe(m)@links, 0L)
  expect_identical(as.character(synthetic(m)$a$site), tabs$a$site)
})

test_that("a warning about supplied roles is given once per table", {
  tabs <- list(
    a = data.frame(site = rep(link_sites, 4L), y = round(sin(1:48), 3)),
    b = data.frame(site = link_sites, z = 50 + 3 * seq_along(link_sites))
  )
  r <- lapply(tabs, function(x) {
    x <- propose_roles(x, mode = "local", detect = FALSE)
    attr(x, "proposed_actions") <- NULL
    x
  })
  n <- 0L
  withCallingHandlers(
    mask_set(tabs, roles = r, mode = "null", seed = 1L, quiet = TRUE,
             allow_kept_outcome = TRUE),
    masque_roles_mode_mismatch = function(w) {
      n <<- n + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(n, 2L)
})

# Two trials with a soil class and a clinical grade in common, but no key.
covariate_set <- function() {
  classes <- c("clay", "loam", "sand")
  withr::with_seed(5, list(
    a = data.frame(
      soil = sample(classes, 120L, TRUE), wet = sample(c(TRUE, FALSE), 120L, TRUE),
      y = round(stats::rnorm(120L, 5), 2)
    ),
    b = data.frame(
      soil = sample(classes, 90L, TRUE), wet = sample(c(TRUE, FALSE), 90L, TRUE),
      z = round(stats::rnorm(90L, 5), 2)
    )
  ))
}

# Whether two columns split the rows into the same groups.
same_groups <- function(x, y) {
  x <- as.character(x)
  y <- as.character(y)
  identical(match(x, unique(x)), match(y, unique(y)))
}

test_that("a shared categorical covariate is redrawn, not coded in place", {
  tabs <- covariate_set()
  for (mode in c("null", "collaborate")) {
    for (action in c("alias", "scramble", "noise")) {
      r <- lapply(tabs, propose_roles, mode = mode, detect = FALSE)
      r <- lapply(r, set_role, c("soil", "wet"), role = "covariate", action = action)
      where <- paste(mode, action)
      n <- 0L
      m <- withCallingHandlers(
        mask_set(tabs, roles = r, seed = 1L, quiet = TRUE),
        masque_table_not_linked = function(w) {
          n <<- n + 1L
          invokeRestart("muffleWarning")
        }
      )
      # Noise in every table is what was asked for, so nothing is said.
      expect_identical(n, if (action == "noise") 0L else 1L, label = where)
      expect_length(recipe(m)@links, 0L)
      for (nm in names(tabs)) {
        expect_false(same_groups(synthetic(m)[[nm]]$soil, tabs[[nm]]$soil), label = where)
        expect_false(same_groups(synthetic(m)[[nm]]$wet, tabs[[nm]]$wet), label = where)
      }
    }
  }
})

test_that("an unconfirmed `gen` keeps no row pattern in a set", {
  tabs <- list(
    plots = data.frame(
      site = rep(link_sites, each = 10L), gen = rep(paste0("g", 1:10), 12L),
      y = round(sin(1:120), 3)
    ),
    lab = data.frame(gen = rep(paste0("g", 1:10), 3L), p = round(cos(1:30), 3))
  )
  for (mode in c("null", "collaborate")) {
    m <- suppressWarnings(
      quiet_detection(mask_set(tabs, mode = mode, seed = 1L, quiet = TRUE)),
      classes = "masque_table_not_linked"
    )
    expect_identical(recipe(m)@recipes$plots@roles$role[2L], "covariate")
    expect_false(same_groups(synthetic(m)$plots$gen, tabs$plots$gen), label = mode)
    # Confirmed as the treatment, it is a key again.
    r <- quiet_detection(lapply(tabs, propose_roles, mode = mode))
    r <- lapply(r, set_role, "gen", role = "treatment")
    k <- mask_set(tabs, roles = r, seed = 1L, quiet = TRUE)
    expect_identical(vapply(recipe(k)@links, `[[`, "", "name"), "gen", label = mode)
    expect_true(same_groups(synthetic(k)$plots$gen, tabs$plots$gen), label = mode)
  }
})

test_that("a covariate named in `links` is coded, and the audit says so", {
  tabs <- covariate_set()
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  m <- mask_set(tabs, roles = r, links = "soil", seed = 1L, quiet = TRUE)
  expect_true(same_groups(synthetic(m)$a$soil, tabs$a$soil))
  expect_false(same_groups(synthetic(m)$a$wet, tabs$a$wet))
  for (audit in list(m@audit$a, audit_mask(m, tabs, print = FALSE)$a)) {
    soil <- audit[audit$col == "soil", ]
    expect_identical(soil$leakage_class, "medium")
    expect_match(soil$notes, "linked")
    expect_identical(audit$leakage_class[audit$col == "wet"], "low")
  }
})

test_that("a coded key beside a covariate of the same name is named", {
  tabs <- linked_pair()
  r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  r$plots <- set_role(r$plots, "site", role = "design", action = "alias")
  r$sites <- set_role(r$sites, "site", role = "covariate", action = "scramble")
  expect_warning(
    m <- suppressWarnings(
      mask_set(tabs, roles = r, seed = 1L, quiet = TRUE),
      classes = "masque_high_leakage"
    ),
    "\"sites\".*redrawn", class = "masque_table_not_linked"
  )
  expect_length(recipe(m)@links, 0L)
})

test_that("a named numeric key may sit in a table of few rows", {
  tabs <- list(
    plots = data.frame(paddock = rep(1:4, 8L), y = round(sin(1:32), 3)),
    paddocks = data.frame(paddock = 1:4, soil = c("clay", "loam", "sand", "silt"))
  )
  for (mode in c("null", "collaborate")) {
    r <- lapply(tabs, propose_roles, mode = mode, detect = FALSE)
    r <- lapply(r, set_role, "paddock", role = "covariate")
    r$paddocks <- set_role(r$paddocks, "soil", action = "drop")
    expect_warning(
      m <- mask_set(tabs, roles = r, links = "paddock", seed = 1L, quiet = TRUE),
      "paddock", class = "masque_high_leakage"
    )
    s <- synthetic(m)
    expect_identical(as.character(s$plots$paddock),
                     rep(as.character(s$paddocks$paddock), 8L), label = mode)
    # Not named, it would be simulated from four values: still refused.
    expect_error(
      suppressWarnings(mask_set(tabs, roles = r, seed = 1L, quiet = TRUE)),
      class = "masque_too_few_rows_refusal"
    )
  }
})
