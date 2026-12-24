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

# Roles with `site` stated as an aliased design column in every table.
link_roles <- function(tabs) {
  lapply(tabs, function(x) {
    r <- propose_roles(x, detect = FALSE)
    set_role(r, "site", role = "design", action = "alias")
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
