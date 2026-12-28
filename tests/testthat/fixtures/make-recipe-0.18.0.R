# Writes the recipe fixture read by test-fix0181-numeric-keys.R.
#
# Run once, by hand, in a library that holds masque 0.18.0 as released on
# CRAN. The test suite never runs this file. It writes two files beside
# itself:
#
#   recipe-0.18.0.rds           a recipe as save_recipe() of 0.18.0 wrote it
#   recipe-0.18.0-expected.rds  the input table, its clone, and the input as
#                               apply_recipe() of 0.18.0 translated it
#
# usage: Rscript make-recipe-0.18.0.R <output directory>

out_dir <- commandArgs(trailingOnly = TRUE)[[1L]]
stopifnot(utils::packageVersion("masque") == "0.18.0")

# A trial with no random numbers in it. as.character() writes 100000 as
# "1e+05", and so do the level maps of this release.
original <- data.frame(
  plot = as.numeric(99977:100000),
  rate = rep(c(100000, 200000, 300000), 8L),
  variety = rep(c("bolac", "Mace", "Scepter", "axe"), each = 6L),
  yield = round(4 + sin(1:24), 2),
  stringsAsFactors = FALSE
)

roles <- masque::propose_roles(original, mode = "local", detect = FALSE)
roles <- masque::set_role(roles, "plot", role = "id", action = "alias")
roles <- masque::set_role(
  roles, c("rate", "variety"), role = "treatment", action = "scramble"
)
roles <- masque::set_role(roles, "yield", role = "outcome", action = "scramble")

masked <- masque::mask(original, roles, mode = "local", seed = 4L)
rec <- masque::recipe(masked)
stopifnot("1e+05" %in% names(rec@level_maps$rate))
suppressMessages(
  masque::save_recipe(rec, file.path(out_dir, "recipe-0.18.0.rds"))
)
saveRDS(
  list(
    original = original,
    clone = as.data.frame(masque::synthetic(masked)),
    translated = as.data.frame(masque::apply_recipe(original, rec))
  ),
  file.path(out_dir, "recipe-0.18.0-expected.rds")
)
