#' Make a synthetic copy of one table
#'
#' Takes one data frame and a user-edited `roles` table (from
#' [propose_roles()], possibly adjusted with [set_role()]) and produces
#' a synthetic clone according to each column's `action`. Returns a
#' `masque` S7 object holding the synthetic data and a private
#' `masque_recipe`.
#'
#' By default (`mode = "null"`), every outcome and covariate is simulated
#' independently. Each numeric column keeps only an eleven-point summary:
#' its 1st percentile, deciles and 99th percentile. Only the experimental
#' design and the pattern of missing values are kept exactly, and category
#' labels are replaced by codes. Identifier, free-text and
#' unsupported columns are dropped. The clone carries no relationship between
#' columns, so it suits writing and testing code, not estimating effects.
#'
#' `mode = "local"` keeps structure (a Gaussian copula over the numeric
#' columns, empirical marginals, real labels by default) and marks the
#' synthetic for owner development only; the reminder is recorded on the
#' recipe and shown when the object prints.
#' `mode = "collaborate"` keeps that structure, hides labels, jitters
#' re-simulated numerics
#' within their measurement resolution (stochastically rounding
#' integers) and runs [audit_mask()] automatically. Null mode runs the audit
#' too. In both, a HIGH finding is
#' raised as a classed warning (`masque_high_leakage`) and blocks the
#' package-managed writers ([masque()]'s `out`, [write_set()]) until it
#' is resolved or explicitly overridden. A scrambled number is a real value
#' of its column, or close to one, and columns keep their relations. A scrambled
#' date is a real one, on another row. In both modes a clone that holds such
#' numbers or dates raises `masque_real_values`. Closely related columns can show
#' values that belong together in a real row, and the audit does not check
#' that. Which columns are aliased,
#' kept, or dropped is decided by the `action` column of `roles` -
#' [propose_roles()] resolves mode-appropriate defaults, so the table
#' you reviewed is the plan that runs.
#'
#' The mode changes the transformations and decides whether the audit runs.
#' Whether a synthetic table is appropriate for a given collaborator,
#' environment or jurisdiction is a release decision for the data
#' owner. masque informs that decision. It does not make it.
#'
#' @section Behaviour by action:
#'
#' \describe{
#'   \item{`keep`}{The column passes through with its values, class, factor
#'     levels, time zone and units. Other attributes, such as variable labels,
#'     are left out. `clean = "auto"` trims blanks around labels
#'     first.}
#'   \item{`scramble`}{Numeric outcome / covariate columns are
#'     re-simulated jointly via a Gaussian copula on the global Pearson
#'     covariance, with empirical-quantile marginals. Categorical, date,
#'     and text columns are row-permuted within non-NA positions, class
#'     preserved. Treatment columns get a seeded label permutation -
#'     the assignment structure never moves.}
#'   \item{`alias`}{As `scramble` where applicable, plus opaque label
#'     substitution: treatments become `trt_NNN` (`<col>_trt_NNN` when
#'     two or more treatments are aliased. A numeric treatment becomes
#'     text, and [unmask()] restores its exact values), categorical
#'     covariates `<col>_LNNN`, design labels `<col>_DNNN` (in place -
#'     structure intact), ids `<col>_INNN` (in place - row linkage
#'     intact), text values `<col>_TNNN`. A key [mask_set()] shares across
#'     tables becomes `<col>_KNNN`. `NNN` has at least three digits, and
#'     `<col>` is the alias of the name when `alias_names` hides it.}
#'   \item{`drop`}{Column excluded from the synthetic, in every mode. In a set,
#'     a column named in the `links` of [mask_set()] stays as a coded key.}
#'   \item{`noise`}{Outcome, covariate and date columns only. The column is
#'     replaced by independent draws, row by row, that use nothing from its
#'     values except a coarse summary (see `noise`). Categorical columns are
#'     drawn uniformly over their levels, which are replaced by codes
#'     `<col>_LNNN`. A logical column stays logical and is drawn uniformly
#'     over the values it holds, so a logical that is always `TRUE` stays
#'     `TRUE` (with a `masque_noise_single_value` warning). A column constant
#'     within a design unit gets one draw per unit. The default for these
#'     roles in null mode.}
#' }
#'
#' An ordered factor whose levels are replaced by codes is an unordered factor
#' in the clone and after [apply_recipe()], because codes are given out at
#' random. [unmask()] restores the order. Use `keep` if your code depends on
#' the order.
#'
#' Summary noise needs at least 12 distinct finite values, since eleven or
#' fewer are recovered exactly from the eleven summary points. A numeric or
#' date column with fewer takes the standard draw instead, which is on a fixed
#' scale and ignores the values (see `noise`), with a
#' `masque_noise_small_sample` warning. A score from 1 to 5 is such a column,
#' however many rows it has, and its clone can leave the range 1 to 5. For a
#' column constant within a design unit, the values counted are those of the
#' units. A logical column needs 12 observed cells.
#'
#' The NA mask of every retained column is preserved cell-by-cell. A `NaN` cell
#' counts as missing and becomes `NA`. In a noise column `Inf` and `-Inf` cells
#' also stay in place. Convert a
#' `POSIXlt` column with [as.POSIXct()] first. An `integer64` column that
#' would be read (any action other than `keep` or `drop`) is refused with
#' `masque_integer64_refusal`; convert it with `as.numeric()` or
#' `as.character()` first. RNG state is preserved across the call. Null
#' mode draws from a stream of its own, so a null clone and a local or
#' collaborate clone made with the same seed are not paired row by row.
#'
#' @param df A data frame, or the `masque_conformance` object returned by
#'   [conform_table()], whose `data` element is then masked. Its cleaning
#'   record and its merges and type changes go on the recipe, so
#'   [apply_recipe()] replays them; `clean` is not applied a second time.
#' @param roles A roles table from [propose_roles()] (possibly edited), or a
#'   [masque_plan()]. A plan supplies `coords`, `events`, `conditional`,
#'   `ladder`, `grain` and `alias_names` where the call leaves them out, and its
#'   control specs are resolved on `df` and written back to the recipe.
#'   Tables from masque <= 0.5.0 are upgraded with a deprecation
#'   warning; see [roles_validate()].
#' @param mode One of `"null"`, `"local"` or `"collaborate"`. When omitted,
#'   inherit `attr(roles, "mode")`, falling back to `"null"` (with a
#'   `masque_mode_unset` warning) for a roles table with no mode provenance.
#'   A conditional clone needs `"local"` or `"collaborate"`; under `"null"`
#'   it is refused with `masque_null_conditional_refusal`. An explicit
#'   downgrade from `"null"` or `"collaborate"` to `"local"` raises a
#'   classed `masque_mode_downgrade` warning. A table of fewer than five rows
#'   in which any column would be re-simulated (a scrambled covariate,
#'   outcome, date or text column, a numeric or date noise column, or an
#'   `events` spec) is refused in null and collaborate mode with
#'   `masque_too_few_rows_refusal`, because such a clone is the original
#'   values resampled, or drawn from a summary that is close to them; local
#'   mode warns with `masque_too_few_rows`. A logical noise column counts,
#'   since it is drawn over the values it holds. Kept, aliased and dropped
#'   columns are not re-simulated, and factor and character noise draws
#'   codes only, so a short lookup table of those masks in any mode. The same
#'   refusal covers a longer table in which a scrambled column has only one to
#'   four observed values.
#' @param seed `NULL` (default), an integer, or the key of an earlier recipe.
#'   With `NULL` each call draws a fresh 256-bit key from the operating system,
#'   so two calls give two clones, whatever `set.seed()` was called before. The
#'   recipe holds the key; pass it as `seed` to repeat the clone
#'   ([reveal_maps()] shows it). An integer repeats the clone for the same
#'   generator kind (see [RNGkind()]) and, where labels mix case or hold
#'   punctuation, in a session that sorts text the same way
#'   (`Sys.getlocale("LC_COLLATE")`). It can also be found from the clone
#'   alone, and then gives away every alias map. Use one only for a clone that
#'   stays with the owner.
#' @param clean Label and column-name hygiene before masking, passed to
#'   [clean_table()]: one of `"auto"` (default - trim whitespace and
#'   report near-duplicate labels), `"report"` (report only), or `"off"`
#'   (skip). Invalid column names are legalised in **every** mode -- an
#'   invalid name silently rewritten during synthesis corrupts the clone --
#'   and the repair is raised as a `masque_name_repaired` warning. The
#'   `roles` table's column references are remapped to the legalised names,
#'   the fixes are recorded in the recipe, and [apply_recipe()] /
#'   [unmask()] reverse them on the round-trip.
#' @param alias_names Hide the column names themselves. `FALSE` (the
#'   default) keeps them. `TRUE` replaces every retained column name with
#'   an opaque alias (`col_001`, `col_002`, ... in column order). A
#'   character vector names just the columns to alias. The
#'   original-to-alias map is stored in the recipe and inverted by
#'   [apply_recipe()] / [unmask()], so a pipeline written against the
#'   aliased synthetic round-trips. Alias the names when the schema itself
#'   is sensitive.
#' @param conditional `FALSE` (default), `TRUE`, `"design"`, or a character
#'   vector of column names. The *collaborate-grade conditional clone*.
#'   When `FALSE`, scrambled
#'   numeric columns are re-simulated from one global Gaussian copula -
#'   marginals and global covariance survive, but the treatment-to-outcome
#'   relationship does not, so a causal model fitted on the clone recovers
#'   a null effect. When `TRUE`, the numeric block is re-simulated *within
#'   each treatment-by-design stratum*, so a row's synthetic outcome
#'   inherits the location of the treatment that row carries. A causal
#'   model fitted on the conditional clone recovers the real treatment
#'   effect within sampling tolerance. The conditioning columns (treatment
#'   plus retained design) are recorded on the recipe.
#'
#'   The stratum is chosen by a **coarsening ladder**. Treatment crossed
#'   with every retained design column is the finest rung, but on a
#'   replicated factorial that rung holds one row per cell, which is too
#'   thin to synthesise. The ladder then drops design columns, in the order
#'   set by `ladder`, until the cells hold at least five rows; treatment
#'   columns are never dropped. Whatever remains below that floor is pooled
#'   into a global fallback. In null and collaborate mode a column with fewer
#'   than five observed values in a stratum is drawn from the whole column
#'   there, with a `masque_conditional_sparse` warning. The rung reached is
#'   recorded on the recipe as `conditioning_used`, the columns given up as
#'   `conditioning_dropped`,
#'   the pooled share as `fallback_frac`, and any coarsening or residual
#'   pooling raises a classed `masque_conditional_degraded` warning --
#'   including the case where no treatment or design column survives at
#'   all, in which case the clone is the pooled copula.
#'
#'   `"design"` conditions on the retained design columns alone. The clone
#'   keeps the design means, block and environment variance, while a treatment
#'   effect is not carried: a real effect moves into the residual, as it does
#'   when an owner permutes the treatment for a negative control, so the clone
#'   stands in for those negatives. The residual is not the one a real fit has.
#'   Linked `events` are stratified only by treatment columns of the partition,
#'   so `"design"` and a design-only partition do not keep their design means.
#'   A character vector of names gives the partition explicitly, from the
#'   retained design and treatment columns, and runs through the same ladder;
#'   treatment columns are still never dropped. The single word `"design"`
#'   always means this option, even where a column has that name.
#' @param ladder How the coarsening ladder orders the design columns it may
#'   drop, and what it keeps of a dropped one. `"hierarchy"` (the default)
#'   drops plot coordinates (`row`, `col`, `range`, `plot`) first, then
#'   blocking columns, then environment columns (`site`, `year`, `county`,
#'   `trial`, ...), so an environment is never dropped before the replicates
#'   inside it; within the last two tiers the column explaining the least
#'   variance in the numeric block (adjusted for its number of levels) goes
#'   first. The main effect of every dropped column, and of each pair of
#'   dropped blocking or environment columns (the replicate inside a county
#'   is a different block from the same label in the next county), is
#'   estimated by least squares beside the stratum that was kept, removed
#'   before the within-stratum copula and added back after it. A clone that
#'   conditions on genotype alone therefore still has the original's
#'   environment, replicate and block means. Rows pooled into the fallback
#'   stratum keep the stratum columns' main effects the same way, which is
#'   how a three-replicate variety trial keeps its genotype means. A level
#'   with a single row is pooled with the other singletons before the fit,
#'   so no row's own outcome is carried. The terms carried are recorded on
#'   the recipe as `conditioning_shifted`. The interaction of a dropped column
#'   with a kept treatment is not carried, so a multi-environment clone can keep
#'   its genotype and environment means and lose the genotype-by-environment
#'   pattern. Shrinkage of a shift uses the mean level size, so on unbalanced
#'   columns the small levels are shrunk less than their own size would give.
#'   `"levels"`
#'   is the ladder of masque 0.11.1 to 0.12.0: columns are dropped in
#'   decreasing order of distinct values and a dropped column leaves no
#'   trace in the clone.
#' @param coords Optional geographic-coordinate declaration. Supply one or more
#'   latitude/longitude pairs and each is coarsened in place by an on-land
#'   jitter (see [jitter_coordinates()]) instead of being copula-scrambled into
#'   implausible locations. The values must be decimal degrees. Eastings and
#'   northings in metres are refused. A pair is a named vector `c(lat = "lat_col",
#'   lon = "lon_col")` or a named list that also carries jitter parameters
#'   (`by`, `method`, `min_km`, `max_km`, `sd_km`, `on_land`); a single pair
#'   may be passed bare, and several pairs as a list of pairs. Defaults to a
#'   donut of 5-20 km on land. A declared column must have the action `keep`
#'   in `roles`; any other action, including the `drop` that
#'   [propose_roles()] proposes for a coordinate-named column, is refused
#'   with a `masque_coords_action_refusal` error. One displacement
#'   is drawn per **site** and broadcast to that site's rows: `by` names the
#'   columns of `df` that identify a site, and is omitted when rows sharing an
#'   identical input coordinate already identify one. A declared pair always
#'   survives masking, coarsened; the recipe records the parameters and the site
#'   grouping it was coarsened under, and [apply_recipe()] retargets to the real
#'   coordinates. Several published jitters of the same point average toward
#'   it: keep the seed, which the recipe records, and do not publish more than
#'   one jittered release of the same sites. An integer seed has 31 bits: where a
#'   clone shows site labels and holds two pairs at one place, it can be found by
#'   search.
#' @param events Optional linked time-to-event outcomes. One spec per group of
#'   linked events, `list(time = c(...), status = c(...))`, with the time and
#'   status columns listed in the order the events occur; pass several specs
#'   as a list. Every column must have role `outcome` and action `scramble` or
#'   `noise`, times must be numeric and in order in `df`, status columns must hold
#'   whole-numbered codes, and none may be missing or infinite. The times are turned into
#'   gaps between successive events, the rows' status patterns are permuted
#'   (within treatment when `conditional = TRUE`), and scrambled gaps are
#'   re-simulated within each status pattern by the empirical copula, then
#'   summed back into times. Times therefore stay ordered, a gap that every
#'   row of a pattern holds at zero stays zero, and the count of each status
#'   pattern is exact. A summed final time is capped at the longest final
#'   time observed in the rows its gaps were drawn from (the pattern, within
#'   treatment when conditional), so no clone row runs past the observed
#'   follow-up. Only the final time and the times tied to it move; a row
#'   whose earlier time already passes the cap is scaled down as a whole,
#'   which keeps its order and its zero gaps. The recipe records how many
#'   rows were capped. A pattern with fewer than five rows draws each of its
#'   free gaps from every pattern in which that gap is free, with a
#'   `masque_events_pooled` warning; when no other pattern has the gap free,
#'   `mask()` stops.
#'
#'   With the action `noise`, the default in null mode, each gap is drawn as
#'   noise instead, over all the rows whose status pattern has it, from its own
#'   summary or on the standard scale (see `noise`). The times stay ordered, a
#'   gap that is zero in a pattern stays zero, and no time is capped. The status
#'   patterns are the real ones, moved between rows, so the clone shows how many
#'   rows have each pattern. In both cases no hazard model is fitted and no covariate-to-event
#'   relation is kept.
#' @param grain Single logical (default `TRUE`). Synthesise each column at
#'   its **grain**: a scrambled covariate, outcome or date column, or an
#'   aliased categorical covariate, that holds at most one distinct
#'   non-missing value within every unit of a retained design column, or of a
#'   pair of them (`site:year`), is re-simulated once per unit and each unit's
#'   new value is written to that unit's rows. The grain is the coarsest such
#'   unit with
#'   at least two units and at least two rows per unit on average; a unit with
#'   no value stays missing. Numeric columns of one grain are drawn jointly
#'   through the copula on the unit-level table (with collaborate-mode
#'   jitter against the unit-level values), and categorical and date columns
#'   are permuted across units, then aliased where their action is `alias`.
#'   The clone therefore keeps one value per unit, the frequencies of a
#'   categorical across units, and the correlation among columns of the same
#'   grain. It does **not** keep the correlation between a grained column
#'   and row-level columns, and grained columns are not conditioned on
#'   treatment when `conditional = TRUE`. In local mode the unit values are
#'   drawn from the original unit values. In collaborate mode a grain with
#'   fewer than five units is synthesised row by row instead, with a
#'   `masque_grain_small_units` warning. That does not hide the values: the
#'   clone still shows the few real ones, and [audit_mask()] grades a scrambled
#'   column of that kind medium. Decimal numbers with fewer than five different
#'   values over more units get the same warning and grade, and show roughly.
#'   Whole numbers show almost exactly, and over five or more units they get
#'   neither. Use the action `noise` or `drop` to hide them.
#'   Each grain is recorded on the recipe
#'   (`grain`) with a line in its warnings. `FALSE` synthesises every column
#'   row by row, as masque 0.15 did; detected grains are still recorded.
#'   Coordinates declared to `coords`, `events` columns and linked columns
#'   are never grained.
#' @param allow_unmasked_coords Single logical. A masked table must not carry
#'   a real coordinate, so by default `mask()` **stops** when a column whose
#'   name says coordinate (`gps`, `lat`, `lon`, `easting`, ...) would be
#'   written through unmasked, and warns when a column detected only by the
#'   shape of its values would be. State otherwise by declaring a pair in
#'   decimal degrees to `coords` (coarsened), giving the column the action
#'   `drop`, or -- having decided the coordinate is not sensitive --
#'   setting this to `TRUE`, which is recorded on the recipe. With `scramble` or
#'   `noise` the call runs, but [audit_mask()] grades a column with a coordinate
#'   name HIGH and the clone is not written. [mask_set()] takes neither `coords`
#'   nor this argument: drop the columns there.
#' @param allow_kept_outcome Single logical. In collaborate mode an outcome
#'   with the action `keep` carries its real values beside the re-simulated
#'   columns, so [audit_mask()] grades it HIGH and the collaborate write gate
#'   stops it. Having decided the real outcome may be shared, set this to
#'   `TRUE`: the column is then graded medium and the choice is recorded on
#'   the recipe. Null mode grades it the same way; local mode is unaffected.
#' @param noise The draw behind the `noise` action: `"summary"` (default)
#'   draws each numeric or date column independently from its 1st
#'   percentile, deciles and 99th percentile, interpolated linearly, so every
#'   draw lies between the 1st and 99th percentiles. Whole numbers stay
#'   whole, and the rounding can take a value just outside those
#'   percentiles. For a column constant within a design unit, the percentiles
#'   are those of the unit values, so a unit with few rows counts as much as a
#'   large one. A column with fewer than 12 distinct finite values takes the
#'   standard draw (see Details). `"standard"` reads only the column's type
#'   and draws on a fixed
#'   scale: a proportion from Beta(2, 2), a non-negative number from
#'   Gamma(2, 1), other numbers from N(0, 1), 0/1 values from Bernoulli(0.5),
#'   counts from Poisson(5) and dates uniformly within the year 2000.
#'   The means and spreads of the real values play no part. Categorical columns are drawn uniformly over their
#'   levels either way.
#' @param quiet Single logical. `TRUE` silences the `masque_mode_downgrade`
#'   warning raised when a roles table prepared for `"null"` or
#'   `"collaborate"` is used in `"local"` mode, for a plan that is
#'   deliberately shared across modes. No other warning is affected; a
#'   HIGH-leakage finding is always raised.
#' @param .shared_maps Internal. A named list of pre-computed
#'   `original -> alias` level maps for cross-table linked columns, set
#'   by [mask_set()]. Not for direct use.
#' @param .cleaning Internal. The cleaning record of a table [mask_set()]
#'   has already cleaned; `mask()` then skips its own cleaning and stores
#'   this record on the recipe. Not for direct use.
#' @param ... Must be empty. An unused argument, for example a misspelled
#'   name, is an error.
#'
#' @return A `masque` S7 object. Use [synthetic()] and [recipe()] to
#'   extract the components. The synthetic table is a new `data.table`, with
#'   no key, index or other table attribute of `df`.
#'
#' @examples
#' r <- propose_roles(iris, detect = FALSE)
#' r <- set_role(r, "Sepal.Length", role = "outcome")
#' m <- mask(iris, r, seed = 1)
#' head(synthetic(m))
#'
#' # Structure (a copula over the numeric columns) is opt-in.
#' r_local <- propose_roles(iris, mode = "local")
#' m_local <- mask(iris, r_local, seed = 1)
#' head(synthetic(m_local))
#'
#' @seealso [propose_roles()], [set_role()], [roles_validate()],
#'   [synthetic()], [recipe()], [roles()], [reveal_maps()], [audit_mask()],
#'   [data_card()].
#'
#' @export
mask <- function(df,
                 roles,
                 mode = c("null", "local", "collaborate"),
                 seed = NULL,
                 clean = c("auto", "report", "off"),
                 alias_names = FALSE,
                 conditional = FALSE,
                 ladder = c("hierarchy", "levels"),
                 coords = NULL,
                 events = NULL,
                 grain = TRUE,
                 allow_unmasked_coords = FALSE,
                 allow_kept_outcome = FALSE,
                 noise = c("summary", "standard"),
                 quiet = FALSE,
                 .shared_maps = list(),
                 .cleaning = NULL,
                 ...) {
  # A misspelled argument silently swallowed by `...` looks like success;
  # error on anything unused.
  if (...length() > 0L) {
    dot_names <- names(list(...))
    dot_names <- dot_names[nzchar(dot_names)]
    unused <- if (length(dot_names)) {
      .cli_literal(paste0(" ", paste0("`", dot_names, "`", collapse = ", ")))
    } else {
      ""
    }
    label <- if (...length() == 1L) "argument" else "arguments"
    cli::cli_abort(c(
      paste0("Unused ", label, unused, " passed to `mask()`."),
      i = "Check for misspelled argument names."
    ), class = c("masque_unused_arg_refusal", "orchestra_refusal"))
  }

  # Undo any RNG change made inside mask() on exit, whichever path made it.
  withr::local_preserve_seed()
  seed <- .resolve_seed(seed)

  # A plan fills the arguments the call leaves out.
  plan <- NULL
  if (!missing(roles) && S7::S7_inherits(roles, .plan_class)) {
    plan <- roles
    if (!identical(plan@vocabulary, "source")) {
      .plan_refuse(
        c(
          "This plan is in clone vocabulary.",
          i = "It describes a clone for {.fn controls}, and cannot mask a table."
        ),
        "vocabulary"
      )
    }
    roles <- plan@roles
    if (missing(coords) && length(plan@coords)) coords <- plan@coords
    if (missing(events) && length(plan@events)) events <- plan@events
    if (missing(conditional)) conditional <- plan@conditional
    if (missing(ladder)) ladder <- plan@ladder
    if (missing(grain)) grain <- plan@grain
    if (missing(alias_names)) alias_names <- plan@alias_names
  }

  # Only mask_set() passes a cleaning record.
  in_set <- !is.null(.cleaning)

  # A conformance object carries its own cleaning and the judged decisions;
  # both go on the recipe so apply_recipe() can replay them.
  conform_rec <- NULL
  if (inherits(df, "masque_conformance")) {
    conform_rec <- .conform_record(df)
    if (is.null(.cleaning)) .cleaning <- .cleaning_record(df$cleaning)
    df <- df$data
  }
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "`df` must be a data frame; got {.cls {class(df)[1]}}.",
      class = c("masque_bad_df_refusal", "orchestra_refusal")
    )
  }
  .check_conditional_arg(conditional)
  if (!is.logical(grain) || length(grain) != 1L || is.na(grain)) {
    cli::cli_abort(
      "`grain` must be a single `TRUE` or `FALSE`.",
      class = c("masque_bad_grain_refusal", "orchestra_refusal")
    )
  }
  if (!is.character(ladder) || !length(ladder) ||
    !all(ladder %in% c("hierarchy", "levels"))) {
    cli::cli_abort(
      "`ladder` must be {.val hierarchy} or {.val levels}.",
      class = c("masque_bad_ladder_refusal", "orchestra_refusal")
    )
  }
  ladder <- ladder[1L]
  # Check the shape of `roles` before reading its mode, so a wrong argument
  # is reported as such and not as a missing `mode` attribute.
  if (missing(roles)) {
    cli::cli_abort(c(
      "`roles` is missing.",
      i = paste0(
        "Build one with {.fn propose_roles}, or call {.fn masque} for the ",
        "guided path."
      )
    ), class = c("masque_missing_roles_refusal", "orchestra_refusal"))
  }
  if (!is.data.frame(roles)) {
    cli::cli_abort(
      "`roles` must be a data frame; got {.cls {class(roles)[1]}}.",
      class = c("masque_bad_roles_refusal", "orchestra_refusal")
    )
  }
  if (!is.logical(quiet) || length(quiet) != 1L || is.na(quiet)) {
    cli::cli_abort(
      "`quiet` must be a single `TRUE` or `FALSE`.",
      class = c("masque_bad_quiet_refusal", "orchestra_refusal")
    )
  }
  if (missing(mode)) {
    roles_mode <- attr(roles, "mode")
    if (is.null(roles_mode)) {
      cli::cli_warn(c(
        paste0(
          "No {.arg mode} was supplied and {.arg roles} carries no mode ",
          "provenance."
        ),
        "i" = paste0(
          "Defaulting to {.val null}. If this table was prepared for ",
          "{.val local} or {.val collaborate} or lost its attributes (for ",
          "example via a {.fn data.table} copy or a CSV round-trip), pass ",
          "{.code mode =} explicitly."
        )
      ), class = "masque_mode_unset")
      mode <- "null"
    } else {
      mode <- roles_mode
    }
  }
  mode <- match.arg(mode, .modes())
  noise <- .check_noise_arg(noise)
  if (identical(mode, "null") && !isFALSE(conditional)) {
    cli::cli_abort(c(
      paste0(
        "A conditional clone needs structure that {.val null} mode does ",
        "not keep."
      ),
      i = paste0(
        "Pass {.code mode = \"local\"} or {.code mode = \"collaborate\"} ",
        "to condition re-simulated columns on the design."
      )
    ), class = c("masque_null_conditional_refusal", "orchestra_refusal"))
  }
  clean <- match.arg(clean)
  warnings_acc <- character()

  # Names are legalised in every clean mode, since a rewritten name breaks the
  # round trip; whitespace trimming follows `clean`. A caller that cleaned
  # already (mask_set(), conform_table()) passes its record instead.
  if (is.null(.cleaning)) {
    cl <- clean_table(df, clean = clean, quiet = TRUE)
    df <- cl$data
    .cleaning <- .cleaning_record(cl)
  } else {
    df <- .as_owned_dt(df)
  }
  name_map <- .cleaning$name_map
  given_cols <- roles$col
  roles <- .align_roles_cols(roles, name_map, names(df))
  cleaning_rec <- if (length(name_map) || length(.cleaning$level_fixes) ||
    .near_dup_count(.cleaning) > 0L) {
    .cleaning
  } else {
    NULL
  }
  if (length(name_map)) {
    warnings_acc <- c(warnings_acc, .name_repair_message(name_map))
  }

  roles <- withCallingHandlers(
    roles_validate(roles, df, mode = mode),
    masque_mode_downgrade = function(w) {
      if (isTRUE(quiet)) invokeRestart("muffleWarning")
    },
    masque_detected_role_not_applied = function(w) {
      # The printed call has to name the column as the owner's table does.
      cols <- given_cols[match(w$cols, roles$col)]
      if (!identical(cols, w$cols)) {
        .warn_detected_not_applied(
          cols, w$suggested, mode, actions = w$actions
        )
        invokeRestart("muffleWarning")
      }
    }
  )
  roles <- roles[match(names(df), roles$col), , drop = FALSE]

  # Declared coordinates skip the copula; they are jittered after synthesis.
  coord_specs <- .normalise_coords(coords, df)
  coord_cols <- .coord_cols(coord_specs)
  if (length(coord_cols)) {
    .coords_require_keep(roles, coord_cols)
  }

  # Linked event outcomes skip the copula; they are re-simulated as gaps.
  event_specs <- .normalise_events(events, df, roles)

  # Refuse a real coordinate the caller has not declared; declared pairs are
  # jittered below.
  if (!is.logical(allow_unmasked_coords) ||
    length(allow_unmasked_coords) != 1L) {
    cli::cli_abort(
      "`allow_unmasked_coords` must be a single logical.",
      class = c("masque_bad_allow_unmasked_coords_refusal", "orchestra_refusal")
    )
  }
  .guard_unmasked_coords(
    df, roles, coord_cols, allow_unmasked_coords, in_set = in_set
  )
  if (!is.logical(allow_kept_outcome) || length(allow_kept_outcome) != 1L ||
    is.na(allow_kept_outcome)) {
    cli::cli_abort(
      "`allow_kept_outcome` must be a single `TRUE` or `FALSE`.",
      class = c("masque_bad_allow_kept_outcome_refusal", "orchestra_refusal")
    )
  }
  .refuse_integer64(df, roles)
  warnings_acc <- c(
    warnings_acc, .check_row_floor(
      df, roles[!roles$col %in% names(.shared_maps), , drop = FALSE], mode,
      event_specs
    )
  )

  # Columns constant within a design unit are synthesised once per unit.
  event_cols <- unlist(lapply(event_specs, function(s) c(s$time, s$status)))
  grain_res <- .resolve_grain(
    .detect_grain(
      df, roles, exclude = c(coord_cols, event_cols, names(.shared_maps))
    ),
    grain, mode, roles, df
  )
  warnings_acc <- c(warnings_acc, grain_res$lines)

  opts <- mode_defaults(mode)

  # Codes start with the name their column has in the clone.
  column_name_map <- .build_column_name_map(
    roles$col[roles$action != "drop" | roles$col %in% names(.shared_maps)],
    alias_names
  )

  # With nothing to condition on, a conditional clone uses the global copula.
  conditioning_cols <- .resolve_conditioning(conditional, roles)
  conditional_declared <- conditional
  conditional <- !isFALSE(conditional)
  if (conditional && !length(conditioning_cols)) {
    msg <- paste0(
      "A conditional clone was asked for but no treatment or design column ",
      "of its partition survives; numeric synthesis falls back to the global ",
      "copula."
    )
    # Classed, so a caller can catch the loss of conditional fidelity.
    warning(warningCondition(msg, class = "masque_conditional_degraded"))
    warnings_acc <- c(warnings_acc, msg)
  }

  result <- with_rng_state(
    if (identical(mode, "null")) .null_seed(seed) else seed,
    .mask_orchestrate(
      df, roles, mode, opts, .shared_maps, conditional, conditioning_cols,
      ladder,
      events = event_specs, grain = grain_res$groups, noise = noise,
      column_name_map = column_name_map
    )
  )
  synth <- result$synth
  level_maps <- result$level_maps
  warnings_acc <- c(warnings_acc, result$warnings)

  event_reports <- result$events
  for (er in event_reports) {
    warnings_acc <- c(warnings_acc, .event_report_line(er))
    if (length(er$pooled)) {
      msg <- sprintf(
        paste0(
          "events: status pattern%s %s of %s had fewer than %d rows; their ",
          "free gaps were drawn from every pattern in which each is free."
        ),
        if (length(er$pooled) > 1L) "s" else "",
        paste(er$pooled, collapse = ", "),
        paste(er$time, collapse = ", "), .MIN_STRATUM
      )
      warning(warningCondition(msg, class = "masque_events_pooled"))
      warnings_acc <- c(warnings_acc, msg)
    }
  }

  # Warn when the ladder dropped a rung or pooled rows: the clone is then less
  # conditional than requested.
  cond_report <- result$conditional
  conditioning_used <- if (is.null(cond_report)) {
    conditioning_cols
  } else {
    cond_report$used
  }
  conditioning_dropped <- if (is.null(cond_report)) {
    setdiff(conditioning_cols, conditioning_used)
  } else {
    cond_report$dropped
  }
  conditioning_shifted <- if (is.null(cond_report)) {
    character()
  } else {
    cond_report$shifted
  }
  fallback_frac <- if (is.null(cond_report)) {
    if (isTRUE(conditional)) 0 else NA_real_
  } else {
    cond_report$fallback_frac
  }
  if (!is.null(cond_report)) {
    deg_msg <- .conditional_degrade_message(cond_report)
    if (!is.null(deg_msg)) {
      warning(warningCondition(
        deg_msg,
        class = "masque_conditional_degraded"
      ))
      warnings_acc <- c(warnings_acc, deg_msg)
    }
  }

  # NA-mask preservation cell-by-cell (only over columns retained)
  retained <- intersect(names(df), names(synth))
  for (col in retained) {
    nm <- is.na(df[[col]])
    if (any(nm)) {
      synth[[col]][nm] <- NA
    }
  }

  # Jitter declared coordinates before the audit and name aliasing. The jitter
  # cannot be undone and is recorded in the recipe's warnings.
  coord_reports <- list()
  if (length(coord_specs)) {
    coord_out <- .apply_coord_jitter(synth, coord_specs, seed, original = df)
    synth <- coord_out$df
    coord_reports <- coord_out$reports
    warnings_acc <- c(warnings_acc, sprintf(
      "coordinates coarsened in place by an on-land jitter: %s.",
      paste(coord_cols, collapse = ", ")
    ))
    warnings_acc <- c(warnings_acc, vapply(
      coord_reports, .coord_report_line, character(1)
    ))
  }

  # Local mode records its reminder on the recipe, not as a warning, so callers
  # do not learn to suppress warnings and miss the HIGH-leakage one below.
  if (identical(mode, "local")) {
    warnings_acc <- c(warnings_acc, paste0(
      "local mode: synthetic data is for owner development only, ",
      "not external sharing."
    ))
  }

  # Null and collaborate modes: auto-run audit and propagate high-leakage
  # warnings.
  audit_tbl <- NULL
  if (.shareable_mode(mode)) {
    # Audit needs a temporary synthetic table + a temporary recipe with the
    # level_maps we collected so far.
    .tmp_rec <- masque_recipe(
      masque_version  = as.character(utils::packageVersion("masque")),
      created_at      = Sys.time(),
      mode            = mode,
      seed            = if (is.integer(seed)) seed,
      roles           = .strip_roles_provenance(as.data.frame(roles)),
      conditional     = conditional,
      conditioning_used = conditioning_used,
      conditioning_shifted = conditioning_shifted,
      column_name_map = NULL,
      level_maps      = level_maps,
      storage_classes = list(),
      factor_meta     = list(),
      coords          = coord_reports,
      events          = event_reports,
      grain           = grain_res$groups,
      allow_kept_outcome = allow_kept_outcome,
      warnings        = character(),
      integrity_fp    = ""
    )
    audit_tbl <- .compute_audit(
      df, synth, .tmp_rec, mode, linked = names(.shared_maps)
    )
    high_cols <- audit_tbl$col[audit_tbl$leakage_class == "high"]
    high_checks <- setdiff(.audit_high_findings(audit_tbl), high_cols)
    if (length(high_cols) || length(high_checks)) {
      parts <- c(
        if (length(high_cols)) {
          sprintf(
            "%s: %s", ngettext(length(high_cols), "column", "columns"),
            paste(high_cols, collapse = ", ")
          )
        },
        if (length(high_checks)) {
          sprintf(
            "table %s: %s", ngettext(length(high_checks), "check", "checks"),
            paste(high_checks, collapse = ", ")
          )
        }
      )
      msg <- paste0(
        "audit_mask() flagged HIGH leakage on ", paste(parts, collapse = "; ")
      )
      # Classed so callers can handle it programmatically; safety
      # findings are never suppressed by package code.
      warning(warningCondition(msg, class = "masque_high_leakage"))
      warnings_acc <- c(warnings_acc, msg)
    }
  }

  shown <- .real_value_cols(
    roles, df, mode,
    moved = c(coord_cols, names(.shared_maps)),
    status = unlist(lapply(event_specs, `[[`, "status")), name_map = name_map
  )
  if (any(lengths(shown))) {
    warning(warningCondition(
      .real_values_line(shown$numbers, shown$dates, mode),
      class = "masque_real_values"
    ))
    warnings_acc <- c(
      warnings_acc,
      .real_values_line(shown$numbers, shown$dates, mode, full = TRUE)
    )
  }

  # Alias column names after the audit, which reads the real names.
  if (!is.null(column_name_map)) {
    nm <- names(synth)
    hits <- nm %in% names(column_name_map)
    nm[hits] <- unname(unlist(column_name_map[nm[hits]]))
    names(synth) <- nm
  }

  # Build the recipe.
  storage_classes <- lapply(df, class)

  factor_meta <- list()
  for (col in names(df)) {
    if (is.factor(df[[col]])) {
      factor_meta[[col]] <- list(
        levels  = levels(df[[col]]),
        ordered = is.ordered(df[[col]])
      )
    }
  }

  rec <- masque_recipe(
    masque_version    = as.character(utils::packageVersion("masque")),
    created_at        = Sys.time(),
    mode              = mode,
    seed              = if (is.integer(seed)) seed,
    key               = if (is.character(seed)) seed else character(),
    roles             = .strip_roles_provenance(as.data.frame(roles)),
    conditional       = conditional,
    ladder            = ladder,
    conditioning_cols = conditioning_cols,
    conditioning_used = conditioning_used,
    conditioning_dropped = conditioning_dropped,
    conditioning_shifted = conditioning_shifted,
    fallback_frac     = fallback_frac,
    column_name_map   = column_name_map,
    level_maps        = level_maps,
    storage_classes   = storage_classes,
    factor_meta       = factor_meta,
    cleaning          = cleaning_rec,
    conform           = conform_rec,
    coords            = coord_reports,
    events            = event_reports,
    grain             = grain_res$groups,
    allow_unmasked_coords = isTRUE(allow_unmasked_coords),
    allow_kept_outcome = allow_kept_outcome,
    noise             = noise,
    warnings          = warnings_acc,
    content_fp        = .content_fingerprint(df),
    integrity_fp      = .na_fingerprint(df)
  )
  if (!is.null(plan)) {
    rec@owner_key <- .new_owner_key()
    rec@plan <- .plan_resolve(plan, df, roles, rec, list(
      coords = coords, events = events, conditional = conditional_declared,
      ladder = ladder, grain = grain, alias_names = alias_names
    ))
  }

  # The clone leaves as a new table: the working copy still holds the key,
  # indices and attributes of the source.
  masque_obj(
    synthetic = .bare_table(synth),
    recipe    = rec,
    mode      = mode,
    audit     = audit_tbl
  )
}

# Internal: `alias_names` as an original -> alias list (NULL when none are
# aliased); aliases are `col_001`, `col_002`, ... in the order of `cols`.
.build_column_name_map <- function(cols, alias_names) {
  target <- if (isTRUE(alias_names)) {
    cols
  } else if (is.character(alias_names)) {
    unknown <- setdiff(alias_names, cols)
    if (length(unknown)) {
      cli::cli_abort(c(
        paste0(
          "`alias_names` names {cli::qty(length(unknown))}column{?s} not in ",
          "the synthetic output:"
        ),
        x = "{.field {unknown}}",
        i = paste0(
          "Dropped columns cannot be aliased. Available: ",
          "{.val {cols}}."
        )
      ), class = c("masque_bad_alias_names_refusal", "orchestra_refusal"))
    }
    alias_names
  } else if (isFALSE(alias_names)) {
    return(NULL)
  } else {
    cli::cli_abort(
      "`alias_names` must be a single logical or a character vector.",
      class = c("masque_bad_alias_names_refusal", "orchestra_refusal")
    )
  }
  if (!length(target)) {
    return(NULL)
  }

  width <- max(3L, nchar(as.character(length(cols))))
  idx <- match(target, cols)
  aliases <- sprintf(paste0("col_%0", width, "d"), idx)
  as.list(stats::setNames(aliases, target))
}

# Internal: advisory for a conditional clone that did not reach the finest
# stratum or pooled some rows; NULL when neither happened.
.conditional_degrade_message <- function(report) {
  dropped <- report$dropped
  frac <- report$fallback_frac
  if (!length(dropped) && (!is.finite(frac) || frac <= 0)) {
    return(NULL)
  }
  parts <- character()
  if (length(dropped)) {
    parts <- c(parts, sprintf(
      paste0(
        "Conditional clone: cells of the finest conditioning stratum held ",
        "fewer than %d rows, so the ladder coarsened it by dropping %s. ",
        "Conditioning on: %s."
      ),
      report$min_stratum,
      paste(dropped, collapse = ", "),
      if (length(report$used)) {
        paste(report$used, collapse = " x ")
      } else {
        "nothing (pooled copula)"
      }
    ))
    shifted <- report$shifted
    if (length(shifted)) {
      parts <- c(parts, sprintf(
        "The main effect of %s is carried into the clone as an additive shift; its interaction with a kept treatment is not.",
        paste(shifted, collapse = ", ")
      ))
    }
  }
  if (is.finite(frac) && frac > 0) {
    parts <- c(parts, sprintf(
      paste0(
        "%.1f%% of rows still sit in strata below %d rows and are pooled ",
        "into the global fallback; their conditional fidelity degrades ",
        "toward the marginal clone."
      ),
      100 * frac, report$min_stratum
    ))
  }
  paste(parts, collapse = " ")
}

# Internal: per-action synthesis, with the RNG already seeded. The action
# column decides what happens to each column; mode only adds numeric jitter.
.mask_orchestrate <- function(df, roles, mode, opts, shared_maps = list(),
                              conditional = FALSE,
                              conditioning_cols = character(),
                              ladder = "hierarchy",
                              events = list(), grain = list(),
                              noise = "summary", column_name_map = NULL) {
  code_name <- function(col) column_name_map[[col]] %||% col
  synth <- df
  level_maps <- list()
  warnings <- character()

  action <- roles$action
  role <- roles$role
  kind <- roles$kind

  # Linked columns share one alias map across the set, so joins survive.
  shared_cols <- intersect(roles$col, names(shared_maps))
  for (col in shared_cols) {
    res <- .relabel_with_map(df[[col]], shared_maps[[col]])
    synth[[col]] <- res
    level_maps[[col]] <- shared_maps[[col]]
  }
  is_shared <- roles$col %in% shared_cols
  event_cols <- unlist(lapply(events, function(s) c(s$time, s$status)))
  is_event <- roles$col %in% event_cols
  unit_groups <- Filter(function(g) identical(g$synthesised, "unit"), grain)
  is_grain <- roles$col %in% unlist(lapply(unit_groups, `[[`, "cols"))

  # All scrambled numeric columns go through one Gaussian copula, fitted within
  # each treatment x design stratum when `conditional = TRUE`.
  num_idx <- which(action == "scramble" & kind %in% .numeric_kinds() &
    !is_shared & !is_event & !is_grain)
  conditional_report <- NULL
  if (length(num_idx) >= 1L) {
    x_num <- .cols(df, num_idx)
    if (isTRUE(conditional)) {
      conditional_report <- .conditioning_ladder(
        df,
        cond_cols    = conditioning_cols,
        protect_cols = roles$col[role == "treatment" & action != "drop"],
        min_stratum  = .MIN_STRATUM,
        ladder       = ladder,
        x_num        = x_num
      )
      shifts <- .design_shifts(
        x_num, df, conditional_report$used, conditional_report$shifted,
        treatment = roles$col[role == "treatment"]
      )
      shift <- shifts$shift
      conditional_report$shifted <- shifts$shifted
      x_num_new <- synthesise_numeric_conditional(
        .inflate_deviations(
          x_num - shift, conditional_report$groups, shifts$inflate
        ),
        conditional_report$groups,
        min_stratum = .MIN_STRATUM,
        protect = .shareable_mode(mode)
      )
      if (.shareable_mode(mode)) {
        msg <- .sparse_strata_message(
          x_num, conditional_report$groups, .MIN_STRATUM
        )
        if (!is.null(msg)) {
          warning(warningCondition(msg, class = "masque_conditional_sparse"))
          warnings <- c(warnings, msg)
        }
      }
      # Whole-valued columns are rounded in their own storage class; the range
      # is left alone, since clipping stacks cells on the real extremes.
      for (col in names(x_num_new)) {
        v <- x_num_new[[col]] + shift[, col]
        x_num_new[[col]] <- if (is.integer(x_num[[col]])) {
          as.integer(round(v))
        } else if (.is_whole_valued(x_num[[col]])) {
          round(v)
        } else {
          v
        }
      }
    } else {
      x_num_new <- synthesise_numeric_local(x_num)
    }
    # Collaborate mode: layer on within-resolution jitter + integer rounding
    if (isTRUE(opts$jitter_numeric)) {
      for (col in names(x_num_new)) {
        x_num_new[[col]] <- synthesise_numeric_collaborate(
          x_obs = df[[col]],
          x_new = x_num_new[[col]]
        )
      }
    }
    for (col in names(x_num_new)) {
      synth[[col]] <- x_num_new[[col]]
    }
  }

  # Noise columns: independent draws, one column at a time in column order.
  noise_idx <- which(action == "noise" & !is_shared & !is_event & !is_grain)
  for (j in noise_idx) {
    col <- roles$col[j]
    res <- .noise_column(df[[col]], noise,
      prefix = paste0(code_name(col), "_L"), name = col
    )
    synth[[col]] <- res$x
    if (!is.null(res$map)) level_maps[[col]] <- res$map
    warnings <- c(warnings, res$note)
  }

  # Linked events: status patterns permuted, gaps re-simulated per pattern.
  event_reports <- list()
  if (length(events)) {
    trt_cols <- intersect(
      roles$col[role == "treatment" & action != "drop"], conditioning_cols
    )
    strata <- if (isTRUE(conditional) && length(trt_cols)) {
      do.call(paste, c(lapply(.cols(df, trt_cols), .level_key), sep = "/"))
    }
    for (spec in events) {
      ev <- .synthesise_events(
        df, spec, strata,
        jitter = isTRUE(opts$jitter_numeric), min_stratum = .MIN_STRATUM,
        noise = if (any(action[match(spec$time, roles$col)] == "noise")) noise
      )
      for (col in names(ev$columns)) {
        synth[[col]] <- ev$columns[[col]]
      }
      event_reports <- c(event_reports, list(ev$report))
      warnings <- c(warnings, ev$notes)
    }
  }

  # Scrambled categorical, date and text columns are row-permuted; treatment
  # labels never move rows.
  perm_idx <- which(
    action == "scramble" &
      kind %in% c(.categorical_kinds(), .date_kinds()) &
      role != "treatment" & !is_shared & !is_event & !is_grain
  )
  for (j in perm_idx) {
    col <- roles$col[j]
    synth[[col]] <- synthesise_categorical_local(df[[col]])
  }

  # Treatment scramble: seeded label permutation in place.
  trt_perm_idx <- which(role == "treatment" & action == "scramble" &
    !is_shared)
  for (j in trt_perm_idx) {
    col <- roles$col[j]
    res <- permute_levels(df[[col]])
    synth[[col]] <- res$x
    level_maps[[col]] <- res$map
  }

  # Treatment, design, id and text columns are aliased in place; categorical
  # covariates are row-permuted first. Two or more treatments get `<col>_trt_`.
  trt_alias_idx <- which(role == "treatment" & action == "alias" &
    !is_shared)
  n_trt_alias <- length(trt_alias_idx)
  for (j in trt_alias_idx) {
    col <- roles$col[j]
    prefix <- if (n_trt_alias == 1L) "trt_" else paste0(code_name(col), "_trt_")
    res <- alias_levels(df[[col]], prefix = prefix)
    synth[[col]] <- res$x
    level_maps[[col]] <- res$map
  }

  inplace_alias_idx <- which(role %in% c("design", "id", "text") &
    action == "alias" & !is_shared)
  for (j in inplace_alias_idx) {
    col <- roles$col[j]
    tag <- c(design = "_D", id = "_I", text = "_T")[[role[j]]]
    x <- df[[col]]
    if (is.numeric(x)) {
      # Integer-like ids are aliased through their character form; the
      # map records original numerals so unmask() restores them.
      x <- .level_key(x)
    }
    res <- alias_levels(x, prefix = paste0(code_name(col), tag))
    synth[[col]] <- res$x
    level_maps[[col]] <- res$map
  }

  cov_alias_idx <- which(role == "covariate" & action == "alias" &
    !is_shared & !is_grain)
  for (j in cov_alias_idx) {
    col <- roles$col[j]
    perm <- synthesise_categorical_local(df[[col]])
    res <- alias_levels(perm, prefix = paste0(code_name(col), "_L"))
    synth[[col]] <- res$x
    level_maps[[col]] <- res$map
  }

  # Grained columns: one draw per unit, broadcast to the unit's rows.
  for (g in unit_groups) {
    res <- .synthesise_grain_group(
      df, g, roles, jitter = isTRUE(opts$jitter_numeric), noise = noise,
      code_name = code_name
    )
    for (col in names(res$columns)) {
      synth[[col]] <- res$columns[[col]]
    }
    level_maps[names(res$level_maps)] <- res$level_maps
    warnings <- c(warnings, res$notes)
  }

  # Linked columns were aliased by the shared block and are never dropped.
  drop_idx <- which(action == "drop" & !is_shared)
  if (length(drop_idx)) {
    dropped <- roles$col[drop_idx]
    synth <- .cols(synth, setdiff(names(synth), dropped))
    warnings <- c(
      warnings,
      sprintf(
        "Dropped %d %s with action \"drop\": %s",
        length(dropped), ngettext(length(dropped), "column", "columns"),
        paste(dropped, collapse = ", ")
      )
    )
  }

  list(
    synth       = synth,
    level_maps  = level_maps,
    warnings    = warnings,
    conditional = conditional_report,
    events      = event_reports
  )
}

# Internal: scale each column's deviations from its stratum mean; stratum
# means and NA cells are unchanged.
.inflate_deviations <- function(x_num, groups, factor) {
  g <- as.character(groups)
  g[is.na(g)] <- ".__na_group__"
  for (col in names(x_num)) {
    f <- factor[[col]]
    if (!is.finite(f) || f == 1) next
    v <- x_num[[col]]
    mu <- stats::ave(v, g, FUN = function(z) mean(z, na.rm = TRUE))
    x_num[[col]] <- mu + (v - mu) * f
  }
  x_num
}

# Minimum rows for a stratum-local copula; smaller cells are coarsened by
# .conditioning_ladder().
.MIN_STRATUM <- 5L

# The columns of a clone that may be shared whose numbers are real values, or
# close to them, and whose dates are real ones in a new order, under the owner's
# own names. Event times count. A status code follows the declared events under
# either action, so it does not.
.real_value_cols <- function(roles, df, mode, moved = character(),
                             status = character(), name_map = NULL) {
  if (!.shareable_mode(mode)) {
    return(list(numbers = character(), dates = character()))
  }
  open <- roles$action == "scramble" &
    roles$role %in% c("covariate", "outcome", "date") &
    !roles$col %in% c(moved, status)
  pick <- function(kinds) {
    cols <- roles$col[open & roles$kind %in% kinds]
    cols <- cols[!vapply(cols, function(cl) all(is.na(df[[cl]])), NA)]
    hit <- match(cols, name_map)
    ifelse(is.na(hit), cols, names(name_map)[hit])
  }
  list(numbers = pick(.numeric_kinds()), dates = pick(.date_kinds()))
}

# `numbers` and `dates` hold column names or, for a set, one vector of them per
# table. R prints 1000 bytes of a warning, so the advice comes first and long
# lists are cut; `full = TRUE` names every column, for the recipe.
.real_values_line <- function(numbers, dates, mode, full = FALSE) {
  numbers <- .name_columns(numbers, full)
  dates <- .name_columns(dates, full)
  paste0(
    if (identical(mode, "null")) {
      "For a clone you will share, give these columns the action \"noise\"."
    } else {
      paste0(
        "For a clone you will share, use the default mode, with no action ",
        "\"scramble\" set by hand, or the action \"noise\" for these columns."
      )
    },
    if (length(numbers)) {
      paste0(
        " Each number is a real value or close to one: ", numbers, ". Where ",
        "columns are closely related, values that belong together in a real row ",
        "can stay together, and audit_mask() does not check this."
      )
    },
    if (length(dates)) {
      paste0(" Each date is a real one, in a new order: ", dates, ".")
    },
    if (isTRUE(attr(numbers, "cut")) || isTRUE(attr(dates, "cut"))) {
      " The warnings on the recipe name every column."
    }
  )
}

.name_columns <- function(cols, full, max_bytes = 180L) {
  cols <- cols[lengths(cols) > 0L]
  if (!length(cols)) {
    return(NULL)
  }
  entries <- cols
  if (is.list(cols)) {
    entries <- sprintf(
      "%s (%s)", names(cols), vapply(cols, paste, "", collapse = ", ")
    )
  }
  text <- paste(entries, collapse = ", ")
  if (full || nchar(text, "bytes") <= max_bytes) {
    return(text)
  }
  if (is.list(cols)) {
    entries <- sprintf(
      "%s (%d %s)", names(cols), lengths(cols),
      ifelse(lengths(cols) == 1L, "column", "columns")
    )
  }
  # 40 characters are at most 160 bytes.
  long <- nchar(entries) > 40L
  entries[long] <- paste0(substr(entries[long], 1L, 37L), "...")
  n <- max(1L, sum(cumsum(nchar(entries, "bytes") + 2L) <= max_bytes))
  text <- paste(entries[seq_len(n)], collapse = ", ")
  if (n < length(entries)) {
    text <- paste0(text, " and ", length(entries) - n, " more")
  }
  structure(text, cut = TRUE)
}

# Below .MIN_STRATUM rows a re-simulated column is the original resampled, and a
# noise column's summary is close to the values themselves. A scrambled column
# with that few observed values is the same in a longer table.
# Null and collaborate refuse, local warns; returns the recipe line.
.check_row_floor <- function(df, roles, mode, events = list()) {
  n <- nrow(df)
  measured <- !roles$role %in% c("treatment", "design")
  scrambled <- roles$action == "scramble" & measured & roles$kind %in%
    c(.numeric_kinds(), .categorical_kinds(), .date_kinds())
  if (n >= .MIN_STRATUM) {
    n_obs <- vapply(
      roles$col[scrambled], function(cl) sum(!is.na(df[[cl]])), integer(1L)
    )
    resim <- names(n_obs)[n_obs > 0L & n_obs < .MIN_STRATUM]
    lead <- paste0(
      "{.field {resim}} {cli::qty(length(resim))}{?has/have} fewer than ",
      "{(.MIN_STRATUM)} observed values and would be re-simulated."
    )
    said <- sprintf(
      "%s: fewer than %d observed values",
      paste(resim, collapse = ", "), .MIN_STRATUM
    )
  } else {
    # Factor and character noise draws codes uniformly and discloses nothing;
    # a logical is drawn over the values it holds, so it counts.
    noise <- roles$action == "noise" & measured &
      roles$kind %in% c(.numeric_kinds(), .date_kinds(), "logical")
    resim <- unique(c(roles$col[scrambled | noise], unlist(lapply(
      events, function(s) c(s$time, s$status)
    ))))
    lead <- paste0(
      "{.arg df} has {n} row{?s}, fewer than {(.MIN_STRATUM)}, and ",
      "{.field {resim}} would be re-simulated."
    )
    said <- sprintf(
      "df has %d row%s, fewer than %d", n, if (n == 1L) "" else "s", .MIN_STRATUM
    )
  }
  if (!length(resim)) {
    return(character())
  }
  if (.shareable_mode(mode)) {
    cli::cli_abort(c(
      lead,
      x = paste0(
        "A re-simulated column this short is the original values resampled, ",
        "so a clone meant to be shared would disclose them."
      ),
      i = paste0(
        "Drop {cli::qty(length(resim))}{?that column/those columns}, or mask ",
        "a table that holds more values. `alias` hides labels, not numbers. ",
        "`keep` would show {?its/their} real values."
      )
    ), class = c("masque_too_few_rows_refusal", "orchestra_refusal"))
  }
  msg <- sprintf(
    paste0(
      "%s, so re-simulating %s resamples the ",
      "original values; the clone is for owner development only."
    ),
    said, paste(resim, collapse = ", ")
  )
  warning(warningCondition(msg, class = "masque_too_few_rows"))
  msg
}

# Internal: refuse an integer64 column that would be read. Its storage is
# not a double, so a summary or a scramble would read a bit pattern.
.refuse_integer64 <- function(df, roles) {
  read <- roles$col[!roles$action %in% c("keep", "drop")]
  bad <- read[vapply(read, function(cl) {
    inherits(df[[cl]], "integer64")
  }, logical(1L))]
  if (!length(bad)) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "{.field {bad}} {cli::qty(length(bad))}{?is/are} {.cls integer64}.",
    x = paste0(
      "masque reads numbers as doubles, and an {.cls integer64} column ",
      "stored as one would be read as a bit pattern."
    ),
    i = paste0(
      "Convert with {.code as.numeric()} (values within double range) or ",
      "{.code as.character()} first, or keep or drop the column."
    )
  ), class = c("masque_integer64_refusal", "orchestra_refusal"))
}

# Internal: relabel through a shared `original -> alias` map, keeping the
# type. Numeric values are matched by their exact key.
.relabel_with_map <- function(x, map) {
  if (is.factor(x)) {
    new_chr <- .map_lookup(map, as.character(x))
    return(factor(new_chr, levels = .clone_levels(map)))
  }
  .map_lookup(map, .level_key(x))
}

# Internal: validate `noise`, which picks the draw of the noise action.
.check_noise_arg <- function(noise) {
  if (is.character(noise) && length(noise) >= 1L && !anyNA(noise) &&
    noise[1L] %in% c("summary", "standard")) {
    return(noise[1L])
  }
  cli::cli_abort(
    "`noise` must be {.val summary} or {.val standard}.",
    class = c("masque_bad_noise_refusal", "orchestra_refusal")
  )
}
