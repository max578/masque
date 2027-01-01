# masque 0.18.1

This release fixes bugs that could leave more of the original data in a clone
than documented, or give a wrong result without a warning. If you shared a
clone made with 0.18.0 or earlier, make a new one.

## Breaking changes

* Collaborate mode hides the real names of places. Text labels in a column named
  as a site, trial or environment are coded in place. `site` and `trial` could
  keep their real names with no warning. Use the action `keep` to show them.
  Another place column, such as `farm` or `region`, that detection is unsure of
  is coded as an ordinary column, with its rows shuffled. A
  `masque_detected_role_not_applied` warning gives the call that keeps the
  layout: `set_role(roles, "farm", role = "design", action = "alias")`.
* In null and collaborate mode you now confirm a treatment, or a design column
  that would be kept, when only `detect_design()` suggests it. The same warning
  gives the `set_role()` call, for a set the calls of every table. A genotype
  column called `gen` needs that call. Columns with a design or treatment name,
  and local mode, are unchanged. The same holds for a roles table proposed in
  local mode and used in null or collaborate mode, unless you set the column
  with `set_role()`.
* A call without `seed` now draws a fresh 256-bit key, so two calls give two
  clones and `set.seed()` no longer repeats one. The recipe holds the key.
  Pass it as `seed` to repeat the clone. Anyone who has a clone can recover an
  integer seed by trying them all. Do not use one for a clone you will share.
* An integer seed gives another clone than in 0.18.0 for:
    - every set, because each table now draws from a random stream of its own;
    - local and collaborate clones with two or more scrambled numeric columns;
    - default clones with `events`, or with a numeric or date column of fewer
      than 12 distinct values;
    - a coded numeric id, key or treatment that holds 100000 or a similar round
      number, where about half the codes of a long column change. A site
      numbered like that in the `by` of `coords` moves elsewhere, so treat such
      a clone as a new release of its coordinates;
    - drawn effects of `controls()` where labels mix case, or where `on` is a
      factor whose levels are not in alphabetical order.

  Recipes saved by earlier versions still work.
* `mask_set()` links fewer columns by itself. It no longer links a numeric
  outcome or covariate that it simulates: in collaborate and local mode, two
  tables with a yield in common had their yields turned into text codes. In
  null and collaborate mode it no longer links a categorical covariate: a
  clinical grade kept its real pattern over the rows. Confirm `gen` as the
  treatment to join on it, and name any other key in `links`. A column named
  there is coded, so the clone shows which rows share a value: name keys only.
  In null and collaborate mode `audit_mask()` grades such a covariate medium,
  or high in a table where one row holds a value, as in a lookup table, whose
  row order can give every code back. `write_set()` refuses a high grade by
  default.
* `mask_set()` drops a shared column when you give it the action `drop`, or
  when its name suggests personal data. It used to code the column and keep
  it. If you name the column in `links`, it stays as a coded key, and a
  `masque_link_overrides_drop` warning says so. A key that is dropped only by
  the default for identifiers and text is still linked, unless every other
  table simulates it.
* `mask_set()` and `masque()` stop when `alias_names` holds a name that no table
  of a set has, and suggest the right spelling. A misspelt name was ignored, so
  the real column name stayed in the clone. A linked key named there keeps its
  name, and a `masque_alias_names_linked` warning now says so.
* `jitter_coordinates()` and `coords` refuse values that cannot be a latitude
  and a longitude in degrees. Eastings and northings in metres moved by less
  than two metres when the land test was off.
* `on_land` must be `TRUE`, `FALSE` or a function. Any other value, such as
  `"yes"`, switched the land test off.
* A `links` name that cannot be linked, and an unknown key in a `coords`
  entry, now stop the call.
* A scrambled column with one to four observed values is refused in null and
  collaborate mode. In a conditional clone, a column with that few values in a
  stratum is drawn from the whole column, with a `masque_conditional_sparse`
  warning.
* `audit_mask()` finds real rows in a collaborate clone whose numbers were
  jittered, as with one yield recorded in three units, or a yes/no column beside
  a precise measurement that it largely decides. Such a clone is now graded high
  and not written, also when real rows occur more than once or when yes is rare.
  A column with a single yes cannot be judged. Clones of two
  closely related measurements recorded to one decimal are often refused too,
  because they repeat more real rows than a fresh sample would. Give one of the
  columns the action `noise`, use the default mode, or pass `allow_high = TRUE`
  after your own review. Do not search for a seed that passes. Real rows that
  land on another site do not count, so with many sites a clone can still pass.
  A table of several related 0/1 columns, or of rating scores stored as numbers,
  is often refused as well, although a fresh sample would repeat most of its
  rows too. Use the default mode
  for it, or `allow_high = TRUE` after your own review.
* An ordered factor is unordered in a default clone, as it already was after
  `apply_recipe()`, so a model has the same terms on both tables. Its codes are
  given out at random, so their order meant nothing. Comparisons such as
  `x > "low"` no longer work on the clone. `unmask()` now gives the order back.
  Use the action `keep` if your code needs it.
* `conform_table(types = "auto")` turns a text column into dates only when it
  holds plain dates. It used to turn timestamps into dates and drop the time of
  day. A text timestamp is now a factor or stays text, so a default clone codes
  it or leaves it out. Convert it with `as.POSIXct()` to keep a time.

## Behaviour changes

* Event times declared to `events` in a default clone are drawn from a summary
  of each gap between events, as other noise columns are. They were resampled,
  so about three quarters of the clone's times were real follow-up times, and
  the longest one often among them. The times stay in order and the count of
  each status pattern stays exact. An infinite time or status is refused.
* A numeric or date noise column with fewer than 12 distinct values takes the
  standard draw, which ignores the values, with the
  `masque_noise_small_sample` warning. In 0.18.0 a long column of a few
  distinct values could come back almost unchanged.
* More names are read as coordinates or identifiers and dropped by default,
  among them `long`, `long.x`, `long (deg)`, `lng`, `latlon`, `site_lat`,
  `lat_dd`, `Lat1` and `PatientID`.
* One `masque_table_not_linked` warning lists the shared labels, and the
  whole-number lookup keys, whose join is lost in the clone, and says why and
  how to keep it. The other tables of the set stay linked. A numeric key that
  repeats in every table is not listed.
* With `alias_names`, the codes in a column start with the alias of its name,
  as in `col_002_L001`. They started with the real name.
* In a conditional clone made in collaborate mode, a block, site or other
  design level with fewer than three observed values of a column no longer
  passes its own mean to the clone, and neither does a treatment level with
  one. The rule counted rows before, so the only yield measured at a site could
  be read from the clone. A local clone can still hold such a value.
  `audit_mask()` counts observed values too.
* The `masque_grain_small_units` warning said that a value shared by all rows of
  a site, such as rainfall, was protected in a collaborate clone of fewer than
  five sites. The clone shows such values. The warning and the help now say so,
  also for fewer than five different decimal numbers over more sites, and
  `audit_mask()` grades the column medium. Such decimals show roughly. Whole
  numbers show almost exactly, over five or more sites without a warning. The
  action `noise` or `drop` hides them.
* `audit_mask()` grades free text with the action `scramble` as medium, as it
  does kept text, because every real string is in the clone. It was graded low.
* `write_set(overwrite = TRUE)` names the CSV files in the folder that the set
  did not write, in a `masque_files_left` warning. It never deletes them, so an
  original table or an older clone can sit beside the new files.
* `unmask()` warns about tables that the recipe of a set does not know. It left
  them out without a word.

## Bug fixes

* `jitter_coordinates()` and `coords` warn when one recorded position falls in
  more than one group of `by`, as with `by = "plot"`. The groups move on their
  own, so averaging them can give the real position back.
* `audit_mask()` grades a label held by one row as high when the factor also has
  a level that no row uses, as after a filter. It was graded low, and the
  writers let it through.
* `audit_mask()` grades a label as high when all its rows are one real row listed
  again, as when every person is in the table twice. It was graded low. The
  check needs another covariate or outcome that tells the row apart, so it
  misses repeated visits that show only a town and a sex. It also misses rows
  that differ in any column, such as a visit number. A trial with identical
  replicates can be refused when a measurement holds one value per variety. Give
  the label column the action `noise`, or use the default mode.
* `audit_mask()` counts the plots of each block when blocks are numbered within
  a site, as rep 1 to 4. A conditional clone that followed such small blocks
  closely was graded low.
* `audit_mask(m, original = )` audits the clone again against that table. For a
  default or collaborate clone it returned the stored audit.
* A column with the action `drop` no longer counts against a clone it is not in.
  A dropped column with a one-row label was graded high, which stopped every
  writer. With `allow_high = TRUE`, `handover()` then put its real name in
  `README.txt`.
* The clone no longer inherits the keys, indices and attributes of a
  `data.table`. An inherited index could give away the original row order.
* A detected environment is coded in collaborate mode whichever mode the roles
  were proposed in. Its real labels were kept when the roles came from null or
  local mode.
* A column dropped because its name suggests personal data now stays dropped
  when the roles table is used in another mode. To keep such a column, use
  `set_role()`. Editing `roles$role` is not enough.
* `save_plan()` keeps the personal-data flag, so a kept contact column is
  still graded high after `read_plan()`.
* `mask_set()` settles the roles tables for the mode in use before it links the
  tables. With roles proposed in another mode, the same site could get
  different codes in different tables, so a join paired the wrong sites.
* The key of a recipe, passed as `seed`, gives the same codes in every session.
  A session that sorts text in another order gave other codes to labels of
  mixed case, such as `Mace` and `bolac`, so a rebuilt recipe mapped results to
  the wrong labels. Links of a set, the order of the files in a folder,
  `synthesise_geospatial()` and drawn control effects no longer depend on that
  order either. An integer seed still does for the codes of a single table.
* Two tables join on a numeric key that is stored as integer in one and as
  decimal in the other. Keys such as 100000 or 200000 got two codes and lost
  their rows.
* Numeric ids of 16 digits or more keep one code each. Ids that differed only in
  the last digits were merged, also as keys of a set, sites in `by` and strata
  of a conditional clone, and `unmask()` returned wrong ids.
* Local and collaborate clones keep the correlations of 0/1 columns and other
  numeric columns with few distinct values. They came out 20 to 60 per cent too
  weak.
* The copula keeps the distribution of a column with few distinct values. A
  0/1 column with 5 per cent ones could lose them all.
* `Inf` in a whole-number column no longer turns into missing cells in a
  collaborate clone.
* Blank labels are coded like any other label and map back. They became
  missing before.
* A blank label held by one row no longer stops a conditional clone.
* A factor that has `NA` as a level, as `addNA()` makes, no longer stops
  `mask()`, `mask_set()`, `clean_table()` and `conform_table()`.
* `mask_set(alias_names = TRUE)` works when a table has a dropped column. The
  call stopped.
* A numeric key named in `links` may sit in a table of fewer than five rows.
  The call was refused.
* `apply_recipe()` accepts the original table when it has row names, and when
  the clone was made with `clean = "report"`. In the second case it trimmed
  labels that the clone had kept as they were.
* `controls(real, plan, recipe = rec)` works with the plan you gave to
  `mask()`, as documented. It was refused as changed.
* `set_role()` on a roles table without a mode uses the null-mode defaults.
* Text in braces in a column, table or label name was run as R code when a
  result, a control spec or a plan was printed, a plan read from a file
  included. It is now printed as it is.
* Messages give advice that works. The refusal to write a clone says what clears
  a high grade. A column of fewer than five values is no longer advised to be
  kept, which shows the values. `coords` is no longer advised for an `easting`
  or in a set, nor `max_tries` in `mask()`.
* The note that `handover()` writes says that the scrambled columns of a
  collaborate clone hold real values, or numbers close to them, on other rows.
  It called them draws from a summary.
* `data_card()` marks the counts of coordinates that `coords` moved as
  estimates. They were marked as exact.
* Printing a plan counts text and other columns too.

## Other changes

* openssl is now an import. It supplies the random keys, and the warning
  `masque_owner_key_unavailable` is gone.
* `citation("masque")` gives the CRAN DOI and the package website.
* The help pages, README and vignettes are corrected where they did not match
  what the functions do, and the vignettes show how to confirm a detected
  treatment.

# masque 0.18.0

## Breaking changes

* The default clone now carries no information beyond the design. A new
  mode, `"null"`, is the default of `propose_roles()`, `mask()`,
  `mask_set()` and `masque()`. By default, every outcome and covariate is
  simulated independently. Each numeric column keeps only an eleven-point
  summary: its 1st percentile, deciles and 99th percentile. Only the
  experimental design and the pattern of missing values are kept exactly,
  category labels are replaced by codes, and numeric design columns are
  kept. Identifier,
  free-text and unsupported columns are dropped.
* Code that relied on the old default gets a different clone after
  upgrading. To keep the 0.17.1 behaviour, pass `mode = "local"` to
  `propose_roles()` (or to `masque()` or `mask_set()` when they propose the
  roles). Clones made with `mode = "local"` or `mode = "collaborate"` are
  the same as in 0.17.1 under the same seed.
* A roles table with no mode attached now falls back to `"null"`, still
  with the `masque_mode_unset` warning.

## New features

* New action `noise`, for outcome, covariate and date columns. The column
  is replaced by independent draws that use nothing from its values except
  a coarse summary. The missing-value mask and the storage class are kept.
  A column that is constant within a design unit gets one draw per unit.
* New argument `noise` in `mask()` and `mask_set()` picks the draw.
  `"summary"` (the default) draws each numeric or date column from its 1st
  percentile, deciles and 99th percentile, interpolated linearly, and keeps
  whole numbers whole (the rounding can take a value just outside those
  percentiles). A column with fewer than 12 finite values, which its
  eleven points would give back exactly, takes the standard draw instead,
  with a `masque_noise_small_sample` warning; for a column constant within
  a design unit the count is of observed units. `"standard"` reads only
  the column's type and draws
  on a fixed scale. Categorical columns are drawn uniformly over their
  levels, which are replaced by codes, either way.
* Null-mode clones are audited at mask time and graded like collaborate
  clones. They pass the write gate and `handover()` without `allow_local`.
* `mask_set()` in null mode does not link a column drawn as noise across
  tables unless it is named in `links`, since a shared code map would carry
  its real values. Keys such as identifiers still link.
* A table of fewer than five rows with a numeric, date or logical noise
  column is refused in null mode, as a scrambled one is in collaborate
  mode: its summary would be close to the values themselves.
* A noise column with one observed value is that value in the clone, and
  `mask()` warns with `masque_noise_single_value`. A logical stays logical.
* An `integer64` column that would be read is refused with
  `masque_integer64_refusal`; convert it with `as.numeric()` or
  `as.character()` first.
* Null mode draws from a random stream of its own, so a null clone and a
  local or collaborate clone made with the same seed are not paired.
* `conditional = TRUE` needs `mode = "local"` or `mode = "collaborate"`. In
  null mode it is refused with `masque_null_conditional_refusal`.
* Declared event times (`events =`) and known-truth controls accept noise
  columns. A declared event series is re-simulated as in the other modes,
  not drawn from a summary: it keeps each status pattern's count and caps
  time at the longest observed follow-up.

## Bug fixes

* The mask-time audit no longer stops with an error when a numeric column
  holds `Inf` or `-Inf`. Its row-tracking check now uses finite values only.

## Documentation

* The package title is now "Synthetic Copies of Confidential Data Tables",
  and the description, README and vignettes lead with what a default copy
  keeps and how to ask for more.

# masque 0.17.1

This release makes the package work with S7 1.0.0. The code that builds and
audits a clone is the same as in 0.17.0, and a clone built with the same seed
is the same.

* masque now needs S7 1.0.0 or later. S7 1.0.0 stores an object's class in a
  new way, and a recipe saved under it cannot be read by an older S7. With the
  new minimum, two people who both run this version can always read each
  other's recipe files. A recipe saved by an earlier masque still reads.
* Three tests read the place where S7 used to keep an object's class. They now
  use the functions S7 exports, so they no longer depend on how S7 stores it.
  These tests failed on CRAN once S7 1.0.0 was released.
* Two tests compared a recipe read from disk with the one in memory as whole
  S7 objects. Under R-devel the comparison stepped into the namespace of S7 and
  failed during `R CMD check`. They now compare each recipe's class and
  properties.
* A new test reads a recipe file written by masque 0.16.0 and checks that it
  still translates a table and translates it back.
* The package now names its funder and copyright holder, the Grains Research
  and Development Corporation (GRDC). masque is developed within Analytics for
  the Australian Grains Industry (AAGI).

# masque 0.17.0

## Behaviour changes

* The site displacement of `jitter_coordinates()` and `mask(coords = )` is now
  keyed on the site's value and the seed, so one seed gives a site one
  displacement even after rows are shuffled, added or removed. In 0.16.0 the
  advice to reuse the seed held only for a byte-identical table. **A clone built
  by an earlier version moves under the new draw, so rebuilding it counts as a
  second release of its sites: retire the old clone.**
* The rebuild table in `?jitter_coordinates` is corrected: 14.6, 9.4, 6.3, 4.4
  and 3.1 km at 1, 2, 4, 8 and 16 kept rebuilds, and seven rebuilds, not eight,
  fall below the 5 km floor.
* Rows are one site when their coordinates agree to nine decimal places, so a
  table written to a file with 15 significant digits and read back keeps its draw
  at nearly every site.
* The audit grades a re-simulated number that tracks the original row by row:
  HIGH at r of 0.9 or more on the rows of small levels, with the means of large
  terms taken out. MEDIUM at 0.7 or more there, or at 0.95 or more overall, which
  big environment means alone can reach.
* Under the hierarchy ladder a design level must hold three rows to carry a
  shift. A level of two rows gave a shift close to those rows' own values: a clone
  correlated 0.99 with the original at its rows, and the audit said low. Conditional
  clones with such a column change. Levels of three or four rows still carry a
  shift, since real alpha blocks are that small, and the audit grades them.
* A private `seed` in `controls()` no longer appears in the manifest. With a
  plan and its recipe, the owner's permutations now come from SHA-256 of a
  256-bit key from the system's random source, because a derived integer seed
  could be searched against a per-replicate statistic. A private integer `seed`
  keeps its 31 bits. Release nothing computed from a single replicate, and check
  the permutation p-value as the result of the test on the real table.
* `apply_recipe()` and `controls()` with a recipe now refuse a table whose values
  differ from those the recipe was built on, not only its NA mask. A table read
  back from a file at 15 digits still matches, as do its column types.
* In a plan, the default control unit passes over a column with too few units for
  a 5 percent level. It warns when several columns qualify
  (`masque_control_unit_ambiguous`): name the unit `on` was assigned at.
* New warnings mark units and strata with too few arrangements for a 5 percent
  level (`masque_control_unit_small`) and a whole-valued target whose rounding
  changes the declared shape (`masque_control_shape_rounded`).
  `masque_control_strata_weak` now fires when `on` is constant in over 10 percent
  of the strata (was 50).
* `handover(allow_high = TRUE)` names the overridden findings in `README.txt`.
  The refusal text now says what each writer records: only `masque()` writes to
  the recipe.
* The averaged-row figure in `?jitter_coordinates` is corrected to 0.64 km for
  360 rows.
* masque needs digest 0.6.21 or later.
* The range statement in `vignette("confidentiality")` is corrected. A whole
  number in a collaborate clone can fall one full step outside the observed
  range, not half a step as 0.16.0 stated, so a column whose minimum is 0 can
  show -1. A conditional clone can go further.

## New features

* `masque_plan()` holds the roles and every named spec in one object.
  `mask(df, plan)` reads them from it, an argument passed as well overrides the
  plan, and each control spec is resolved on the source and written back to the
  recipe. `save_plan()` and `read_plan()` keep a plan as YAML.
* `clone_plan()` gives the plan in clone vocabulary. `controls(clone, plan)` runs
  the declared controls for the analyst. `controls(real, plan, recipe = rec)`
  runs them for the owner: cleaning and conformance are replayed, a table with a
  different schema or NA mask is refused, a spec changed since `mask()` is refused
  and the seed is derived privately from the recipe.
* `handover(m, dir)` writes the clone, the clone plan, the data card and a note
  to one folder after the release gate. It never writes the recipe.
* `mask(conditional = )` takes `"design"`, which conditions on the retained
  design columns alone: the clone keeps design means and block variance and
  carries no treatment effect. It also takes column names, an explicit
  partition that runs through the same ladder.
* Known-truth controls. `control_spec()` declares what a control permutes and
  plants; `controls()` derives a null, `n` negative and `n` positive control
  datasets from any table with a role table, by restricted permutation at
  the declared unit within declared design strata and a per-level shift in
  target-SD units; `control_table()` regenerates any of them from its seed.
  The same spec runs on the clone and, with a private seed, on the
  original. Vignette "Known-truth controls".

# masque 0.16.0

## Behaviour changes

* `mask()` synthesises a column that is constant within a design unit (a
  trial-level rainfall, a site soil type) once per unit, so the clone keeps
  one value per trial. `grain = FALSE` restores the row-by-row clone. In
  collaborate mode, fewer than five units fall back to row-by-row with a
  `masque_grain_small_units` warning.
* Collaborate mode no longer clips jittered numbers to the observed range,
  which copied the real extremes into the clone.
* A numeric treatment (a dose, an N rate) can be aliased or permuted, and
  collaborate mode aliases it by default; `unmask()` restores the values.
* In collaborate mode a kept outcome audits HIGH and blocks the package
  writers unless `allow_kept_outcome = TRUE`, which the recipe records.
  A collaborate clone of fewer than five rows is refused.
* A coordinate declared in `coords` must have the action `keep` in `roles`.
  Any other action, including the `drop` that `propose_roles()` proposes,
  is refused (`masque_coords_action_refusal`) instead of being overridden.
* `propose_roles()` proposes a treatment only when it is crossed with the
  design, `yield`-like names as outcomes, and `Site Name`-like names as
  design.
* New arguments of `mask()` and `mask_set()` come before `quiet`; pass
  `quiet` and `allow_unmasked_coords` by name.
* `mask_set()` link aliases follow `seed` from their own stream, so a seeded
  set from 0.15.0 gets different link aliases when made again.
* masque needs data.table 1.15.0 or later.

## New features

* `data_card()` describes a clone or a set: size, design, and per-column
  counts marked exact or re-simulated. It never lists a level label.
  `roles()` returns a clone's role table under the clone's column names.
* `mask()` gains `events`: linked time-to-event outcomes keep their order,
  the exact count of each status pattern, and no time past the longest
  observed follow-up.
* `mask_set()` and `masque()` gain `sheets` and `info` (documentation
  sheets set aside, not masked). `masque()` takes `detect` and passes other
  arguments on to `mask()` or `mask_set()`, refusing any they do not take.
* `audit_mask()` grades each column on its excess over chance and adds
  whole-row and rare-combination checks in `attr(audit, "joint")`. A
  per-unit column is HIGH when its unit values are the real ones, even moved
  between units. With 5 to 8 units and few distinct values a copy cannot be
  told from chance, and grades low.
* `save_recipe()`, `read_recipe()`, `reveal_maps(table = )` and
  `audit_mask()` accept a `mask_set()` result. The recipe records
  `conform_table()` decisions, and `apply_recipe()` replays them.
* Every warning carries a `masque_` class.

## Bug fixes

* `print()`, `format()`, `str()` and knitr output of recipes and clones no
  longer show the seed or the label maps.
* `masque()` used local mode with a collaborate plan and returned real
  labels; it now follows the plan's mode.
* `conform_table(merge_labels = "auto")` no longer merges codes that differ
  in a run of digits (`G002`, `G011`), and prints labels as text instead of
  evaluating braces in them.
* `detect_design()` no longer names an environment column (a year) as the
  block of a multi-environment trial.
* Guided `masque()` no longer stops on a folder or workbook whose column
  names need repair, and `apply_recipe()` keeps a linked key marked `drop`.
* Whole-numbered columns stay whole in conditional and collaborate clones,
  and two-valued columns are no longer jittered.
* `apply_recipe()` maps an aliased numeric column instead of passing real
  values through.
* Duplicate input column names are refused. The near-duplicate report
  prints at most 20 pairs. `save_recipe()` accepts only `.rds`; a seed must
  be one whole number.
* Recipes saved by 0.15.0 still print, apply, unmask and audit.
* Console output of the guided review is written as messages, and the
  vignettes restore the `options()` they set.

# masque 0.15.0

## Breaking changes

* Every table masque returns is now a `data.table`: `synthetic()`,
  `propose_roles()`, `set_role()`, `role_options()`, `audit_mask()`,
  `apply_recipe()`, `unmask()`, `read_set()`, the `data` and report tables
  of `clean_table()` and `conform_table()`, and the `recommended_roles` and
  `per_env` tables of `detect_design()`. tibble is no longer a dependency.
  Code that selects columns with `x[c("a", "b")]` should use
  `x[, c("a", "b")]`, or convert with `as.data.frame()` first.

* `synthetic()`, `audit_mask()`, `set_role()`, `apply_recipe()`,
  `clean_table()` and `conform_table()` return their own copy, so editing
  the result by reference with `:=` never changes the input data or the
  masque object.

## Documentation

* The package has a logo.

* The README states no hard-coded version, carries status badges, and has
  a *Related packages* section on synthpop and sdcMicro.

* *Getting started* edits the role table with data.table syntax.

## Continuous integration

* New `test-coverage` workflow (covr, uploaded to Codecov) and `lint`
  workflow (lintr with the package's `.lintr`; it reports and does not
  fail).

# masque 0.14.1

## Documentation

* *Confidentiality* states what a recipe holds on its own (the real labels,
  the original column names and the seed) and adds a row for conditional
  clones: they reproduce the outcome mean of each treatment, block and
  environment level, so a level with only a few plots shows close to its
  real mean.

* The README, *API stability* and the other vignettes are reworded more
  plainly, and the pkgdown site lists the articles in reading order.

# masque 0.14.0

## Security

* Clones made with masque 0.13.0 or earlier can reveal their label maps. A
  scrambled treatment listed its levels in the scrambled order, so
  `levels()` of the clone showed the whole map. In 0.12.0 and 0.13.0, a
  join key aliased by `mask_set()` listed its aliases in the original
  level order, which undid their random assignment. If you shared such a
  clone, make it again with 0.14.0 and share the new one in its place. The
  same seed gives the same values. Only the level order changes.

## Bug fixes

* **`apply_recipe()` returns an aliased factor with the clone's levels.**
  It kept the original level order, so a model fitted on the translated
  original had a different reference level from the same model fitted on
  the clone, and coefficients compared by position did not line up. On
  `agridat::besag.met` in collaborate mode the genotype coefficients of the
  two fits correlated at 0.05 by position and 0.92 by name. Predictions
  were not affected.

## Minor improvements and fixes

* Messages say `column` or `columns`, `site` or `sites`, where they said
  `column(s)`.

* The vignettes and help pages are reworded more plainly. *Recipe anatomy
  and the round-trip* said its coordinate example was jittered as one site;
  each plot there is its own site.

# masque 0.13.0

## Breaking changes

* **The conditioning ladder follows the design hierarchy.** The ladder
  that coarsens the stratum of a conditional clone used to drop design
  columns by level count, so on a multi-environment trial it dropped the
  environment before the replicate inside it and the clone lost the
  environment effect: on `agridat::besag.met` the county F statistic went
  from 987 on the original to about 1 on the clone, and the genotype
  ranking went with it. `mask()`, `mask_set()` and `masque()` take a
  `ladder` argument. The new default, `"hierarchy"`, drops plot coordinates
  first, then blocking columns, then environment columns, ordering within a
  tier by the level-adjusted share of variance a column explains, and
  carries the main effect of every dropped column, and of each pair of
  dropped blocking or environment columns, into the clone as an additive
  shift estimated beside the stratum that was kept. Rows the stratum floor
  pools into the fallback keep the stratum columns' main effects the same
  way, so a three-replicate variety trial keeps its genotype means. A level
  with a single row is pooled with the other singletons before the fit, so
  no row's own outcome is ever carried; a term that is noise is shrunk to
  nothing and the residual spread is rescaled for the degrees of freedom
  the fit removed. Over twenty seeds the county F on `besag.met` is 952
  against 987 and the nested county:rep F 28 against 33; on
  `agridat::yates.oats` the block F is 11.3 against 13.2 where it was 0.8.
  The ladder of 0.11.1 to 0.12.0 is available as `ladder = "levels"`, and
  a recipe records which one made it.

  The recipe gains `ladder`, `conditioning_dropped` (in drop order) and
  `conditioning_shifted`; the `masque_conditional_degraded` warning and the
  recipe print name the shifts. The new vignette *What a conditional clone
  keeps of the design* runs eight `agridat` designs through one stated pass
  rule under both ladders.

## Bug fixes

* **`print()` on the records from `clean_table()` and `conform_table()`
  dispatches from an installed package.** The S7 method assignments for
  `print()`, `format()` and `plot()` left a copy of each generic in the
  namespace, so the two S3 print methods registered on that copy and an
  installed masque printed the raw list, `attr(,"class")` and all. The
  assignments now run inside `local()`. A test installs the package into a
  temporary library in a subprocess and prints both records.

* **`plot_design_summary(engine = "ggplot2")` returns the plot.** It
  returned the summary invisibly after printing, so `ggplot2::ggsave()`
  failed and the *Getting started* vignette's description was wrong. The
  ggplot2 engine now returns the `ggplot` object for every design class;
  the split-plot and CRD panels, which had only a base-graphics branch,
  gained one. The base engine still draws and returns the summary
  invisibly.

* `detect_design()` reads a blocked multi-environment trial as the
  incomplete-block design it is. The lattice rule required every block to
  hold the same number of treatments and every treatment the same number of
  blocks, so one filler plot in `agridat::besag.met` failed both tests and
  each county was reported as CRD with `rep` and `block` never mentioned.
  Regularity is now the share of blocks at the modal size and of treatments
  at the modal replication, floored at 0.9 each; `besag.met` reads as an
  alpha-lattice on `rep:block` in every county.

* `conform_table()` names the reason a character column is left as text: a
  few values that do not parse as numbers, labels that are all distinct, or
  a vocabulary wider than `max_levels`. The last was reported for all three.

* `mask()` and `mask_set()` check the shape of `roles` before they read its
  mode provenance, so something that is not a roles table is refused for
  that reason, with the typed `masque_bad_roles_refusal` class, and no
  warning about a missing `mode` attribute precedes the refusal.

## Features

* `mask()` refuses a missing `roles` with `masque_missing_roles_refusal`
  instead of R's bare missing-argument error, accepts the record from
  `conform_table()` and masks its `data`, and takes `quiet = TRUE` to
  silence only the `masque_mode_downgrade` warning for a plan that is
  deliberately shared across both modes.

* `synthesise_geospatial()` refuses a wrong-shaped `anchor_centroids` (a
  data frame, an unnamed list, an element that is not a `c(lat, lon)`
  pair, or a list naming none of the anchor levels) with
  `masque_bad_anchor_centroids_refusal`, instead of warning once per level
  and returning every coordinate `NA`.

## Testing

* A design-preservation matrix over eight `agridat` exemplars (CRD, RCBD,
  Latin square, split-plot, alpha lattice, augmented, blocked MET, repeated
  measures): allocation byte-identical, NA mask identical, blocking and
  environment F at half the original or better where the original detects
  the term, treatment level means correlated at 0.7 or better and within a
  factor of two in spread. Three seeds on CRAN, twenty off it.

# masque 0.12.0

* `conform_table()` takes a cleaned table the last step to an analysable one, and
  reports every assumption it makes as a plain sentence. It handles the two jobs
  `clean_table()` deliberately refuses: deciding that `"NSW"` and `"Nsw"` are one
  category, and deciding that a character column holding six labels is a factor.
  Both are **off by default** (`merge_labels = "report"`, `types = "report"`), so
  the first call names what it would do and changes nothing.

  Storage is decided before categories, which is the ordering that matters: a
  column of numbers held as text is not a set of categories, and merging `"4.2"`
  into `"4.4"` because they differ by one character is how an automatic cleaner
  destroys data. Only columns that remain categorical are considered for merging,
  and a one-character edit between labels shorter than four characters is ignored.

  A pair differing only by capitalisation is one category whatever happens, so it
  is merged onto the more frequent spelling (on a tie, the one that appeared
  first). A pair differing by one edit might be two real categories, so it is
  merged only when one spelling is clearly more common, and refused otherwise.

* All three vignettes were brought to the orchestra vignette quality bar:
  each now opens with the question in the voice of the person asking it
  (a custodian or an analyst), follows a fixed Why/What/Do/Read/Limits
  shape, carries a `ggplot2` figure that shows what its tables cannot
  (the conditional-clone treatment-effect recovery, the multi-environment
  coverage plot, and the original-versus-clone marginal overlay), and
  demonstrates a fail-closed refusal for real in each case (an
  incompatible role/action pairing, a blocked HIGH-leakage write, and an
  unmapped factor level).

* Every orchestra-facing decline in `mask()`, `mask_set()`, `unmask()` and
  `audit_mask()` that was a bare, unclassed `cli::cli_abort()` now carries a
  class ending in `_refusal` plus the shared `orchestra_refusal` marker, so
  a caller (or a conductoR node) can catch the decline programmatically
  instead of string-matching the message. `masque_unmasked_coords` and
  `masque_conditional_degraded` were already classed and are unchanged.

* `mask_set()` draws the alias map for linked (join-key) columns from the
  seeded permutation like every other alias map; it was lexicographic and
  seed-invariant, so a public vocabulary could invert it (M-01).

## Bug fixes

* **The collaborate-mode alias map is no longer the sort order.** Aliases
  (`trt_001`, `<col>_L001`, ...) were assigned to levels in lexicographic
  order and were invariant to `seed`, so a holder of the synthetic who
  could guess the vocabulary -- a public variety roster, an N-rate ladder,
  a site list -- inverted the map by sorting a candidate list, with no
  recipe. The assignment is now drawn from a uniform random permutation
  taken from the seeded stream `mask()` already uses. The map is recorded
  on the recipe exactly as before, so `apply_recipe()` / `unmask()` still
  invert it, and a fixed `seed` still reproduces it. Two notes for
  callers: the seed is now confidential material (published beside the
  synthetic it re-opens the inversion), and level *frequencies* are
  unchanged by design and remain matchable. The `confidentiality`
  vignette states both.

  This changes the integer codes of an aliased factor, which are now a
  relabelling, not a copy of the original codes. Code that compared
  `as.integer()` of an aliased column against the source should compare the
  partition instead (recode both by order of first appearance); the
  incidence structure itself is unchanged.

* **`conditional = TRUE` no longer collapses silently to the pooled
  copula.** The conditioning stratum was treatment crossed with *every*
  retained design column, so on a replicated factorial (six N rates by
  three varieties by four replicates) every cell held one row, all of them
  fell below the minimum stratum size, and the whole numeric block was
  pooled -- the marginal clone under a conditional label, with the recipe
  still asserting `conditional = TRUE`. `mask()` now walks a coarsening
  ladder: design columns are dropped, the finest first, until the cells
  reach the minimum; treatment columns are never dropped. On a replicated
  2 x 3 factorial with a planted effect this restores the treatment
  sum-of-squares fraction from 0.004 to inside the stratified-bootstrap
  envelope of the source's 0.859.

* Degradation of a conditional clone now raises a **classed**
  `masque_conditional_degraded` warning -- when the ladder gives up a
  column, when rows remain in the pooled fallback, and when there is
  nothing to condition on at all -- so a caller can catch it instead of
  matching on message text.

## Features

* The recipe records `conditioning_used` (the rung of the ladder actually
  reached) and `fallback_frac` (the share of rows pooled at that rung)
  alongside the existing `conditioning_cols` (what was requested).
  `print()` on a recipe names the coarsening and the pooled share.

## Testing

* Graded `min_stratum` at 2, 5 and 20 on a layout whose cells straddle all
  three, and `synthesise_numeric_local(regularise = FALSE)` on a
  rank-deficient block -- both previously unexercised at any value.

## Documentation

* The `getting_started` vignette's environment-overview figure now has a
  `fig.cap`/`fig.alt` and two sentences reading the panel (what even bar
  heights and a single connected component mean, and what a broken MET
  would look like there).
* Fixed a dangling comparative in the `getting_started` mode-comparison
  table ("numeric values that may match observed" -> "... the observed
  values").
* `recipe_anatomy` documents the recipe's `coords` and
  `allow_unmasked_coords` properties (added in 0.10.0/0.11.0) and shows
  `recipe(m)@coords` on a worked coordinate example.
* `README.md` no longer hard-codes a stale version number; points to
  `NEWS.md` instead and flags the 0.10.0/0.11.0 coordinate-handling
  changes for readers coming from an older tag.
* `apply_recipe()`'s roxygen no longer describes the pre-0.6.0 `ignore`
  role; step 2 now states the current, mode-independent
  `action == "drop"` rule.
* Added `@examples` to `read_recipe()` and `unmask()`, the package's
  last two exports without a runnable example.
* Converted seventeen stray Unicode em dashes and one Unicode `±` in
  internal and roxygen comments to the package's ASCII `--`/`+/-`
  convention (no rendered-text or behaviour change).

# masque 0.11.0

## Breaking changes

* **A coordinate in a masked table is masked unless you say otherwise.**
  `mask()` now **stops** when a column whose name says coordinate (`gps`,
  `lat`, `lon`, `easting`, `northing`, `utm`, `wgs84`, ...) would be written
  through with `action = "keep"`. A position locates the site and often the
  operator with it, so the burden is on the caller to say what should happen
  to it, and when nothing is said the default is to refuse.

  Three ways to state otherwise, all unchanged in spelling:

  - declare the pair to `coords`, which coarsens it by the on-land geomask;
  - give the column a masking action (`drop`, the default `propose_roles()`
    already proposes for a coordinate-named column, or `scramble`);
  - pass the new `allow_unmasked_coords = TRUE`, having decided the
    coordinate is not sensitive. It is recorded on the recipe.

  The refusal is the classed condition `masque_unmasked_coords`.

* A column detected as a coordinate only by the **shape of its values** -- a
  numeric pair inside plausible latitude and longitude ranges carrying at
  least four decimal places, which is metre-scale precision no temperature or
  yield column has -- raises the classed warning `masque_coords_suspected`
  and does not stop. Confidence is lower there, and a false positive should
  not block a legitimate mask. Ordinary numeric covariates do not trip it:
  whole numbers, low-precision values and unpaired columns are all excluded.

## Bug fixes

* `audit_mask()` reported a coordinate declared to `coords` as HIGH leakage
  with the note "kept as-is - visible to collaborators". The column had in
  fact been coarsened in place by the geomask, displaced by the requested
  radius and shared across its site. It now audits as **medium** in
  collaborate mode, with the note "coordinate coarsened in place by the
  geomask". The stale HIGH also tripped the package-managed write gate, so
  every caller who used `coords` had to override it to write.

* The audit `mask()` runs for itself in collaborate mode was built on a
  temporary recipe that omitted the coordinate record, so it reached the same
  wrong conclusion as above even after the record existed.

# masque 0.10.0

## Breaking changes

* **A coordinate belongs to a site, not to a row.** `jitter_coordinates()` and
  `mask(coords = )` now draw **one displacement per site** and broadcast it to
  every row of that site, instead of displacing every row independently. A
  table holding many rows per physical place -- plots within a trial, samples
  within a paddock, observations within a farm -- now comes back with one
  masked coordinate per place, as its source table has one true coordinate per
  place.

  **Tables masked by 0.9.2 or earlier carry the old per-row structure.** Their
  coordinate columns assert that observations kilometres apart share a site,
  and should be treated as invalid for anything spatial until the table is
  rebuilt under 0.10.0.

  The change closes a confidentiality defect as well as a fidelity one. Donut
  displacement is isotropic, so the mean of many independent draws around one
  true site converges on that site: averaging the 360 rows of a single trial
  recovered the true position to a median 0.58 km, against the 5 km floor the
  donut was asked for. One draw per site removes that estimator and leaves the
  full displacement in place.

* `jitter_coordinates()` gains `by`, which chooses how a site is identified.
  `by = NULL` (the default) groups rows sharing an identical input coordinate.
  A character vector names site columns, for the case where a site's recorded
  coordinates differ slightly between rows; such a group is consolidated to its
  row-weighted centroid and the consolidation is reported by a classed
  `masque_geo_consolidated` warning, with `masque_geo_wide_group` raised when a
  named group spans more than the displacement radius. `by = FALSE` restores
  the pre-0.10.0 per-row draw and warns (`masque_geo_ungrouped`) if the input
  carries repeated coordinate pairs. It exists only so a table masked by an
  earlier version can be reproduced.

* A site that cannot be placed on land within `max_tries` re-draws is now set
  to `NA` on both axes. Leaving it unchanged shipped
  the **true** coordinate inside a table the caller believed was masked, behind
  a warning. The `masque_geo_unplaced` warning is unchanged in class and still
  names the count.

  Genuinely point-level input -- every coordinate pair already distinct -- is
  unaffected by all of the above, and reproduces its 0.9.2 output exactly under
  the same seed.

* One displacement per site holds *within* a table, not across rebuilds. Each
  rebuild with a fresh seed is an independent draw, so a site kept in several
  masked versions can be averaged back out: at the 5-20 km default, eight kept
  rebuilds recover it to 4.5 km, below the floor. Reuse the seed and the
  displacement is identical, so there is nothing to average. Documented under
  "Rebuilding, and the displacement budget" in `?jitter_coordinates`.

## New features

* `mask(coords = )` accepts `by` in a coordinate spec, for example
  `coords = list(list(lat = "GPS_S", lon = "GPS_E", by = "TRIAL"))`. The
  grouping is taken from the **original** table, so a site column that is
  aliased, permuted or dropped in the synthetic still groups correctly.

* The recipe records what happened to each declared coordinate pair: the jitter
  parameters, the grouping it was masked under, the number of sites that
  grouping produced, any consolidated sites, and any site set to `NA`. It is
  shown by `print(recipe(m))` and readable at `recipe(m)@coords`. Recipes
  written before 0.10.0 read back with no such record.

## Bug fixes

* `mask()` gave every declared coordinate pair the same seed, so two
  latitude/longitude pairs in one table received identical displacement
  vectors. Each pair now draws from its own sub-stream, deterministically
  derived from the `mask()` seed.

# masque 0.9.2

## New features

* `mask()` gains a `coords` argument to coarsen geographic coordinates as part
  of masking. Declare one or more latitude/longitude pairs (for example
  `coords = list(c(lat = "GPS_S", lon = "GPS_E"))`) and each pair is passed
  through synthesis untouched and then displaced in place by the on-land
  `jitter_coordinates()` geomask (a 5-20 km donut by default), instead of being
  copula-scrambled into implausible locations. A pair may be a bare
  `c(lat =, lon =)` vector or a `list(lat =, lon =, min_km =, max_km =, ...)`
  that also carries jitter parameters; both spellings work (numbers supplied
  through the vector form are coerced back from strings). A declared pair always
  survives, coarsened; the recipe records that it was coarsened, and
  `apply_recipe()` retargets a pipeline to the real coordinates.


# masque 0.9.1

## Breaking changes

* `propose_roles()` now protects a conservatively detected
  multi-environment allocation by default. Before 0.9.1, an environment
  column not recognised by the name heuristic could remain
  `covariate/scramble`, which moved observations between environments.
  High-confidence categorical environment columns now become
  `design/keep` in local mode and `design/alias` in collaborate mode.
  Numeric environment columns remain `design/keep` and raise a classed
  disclosure warning in collaborate mode. Disable the new scope path
  explicitly when reproducing the former detector output:

  ```r
  detect_design(df, env = FALSE)
  propose_roles(df, detect = FALSE)
  ```

## New features

* `detect_design()` gains an append-only `env` argument and an orthogonal
  environment-scope contract. Use `env = NULL` for conservative automatic
  resolution, `env = c("site", "year")` for an explicit composite, or
  `env = FALSE` for the whole-table compatibility path. The returned
  `design_summary` records scope confidence, environment basis, experiment
  groups, exact treatment-connectivity components, and advisory
  per-environment design summaries without storing the source data.
* `print()` on a `design_summary` now leads with scope and reports bounded,
  aggregated MET diagnostics. `plot()` supports compact base and ggplot2
  environment overviews plus one selected field layout through
  `environment =`. Connectivity and inner-design labels are diagnostic and
  do not claim to reconstruct the original randomisation.
* New `jitter_coordinates()` coarsens latitude/longitude in place by an
  on-land geographic-masking jitter (donut or Gaussian), so a synthetic table
  can carry realistic coordinates without revealing a true field or farm
  location. The donut default moves every point 5-20 km in a random direction,
  re-drawing until it lands on land (via `maps`); the NA pattern and the
  latitude/longitude pairing are preserved. It complements
  `synthesise_geospatial()`, which instead re-anchors coordinates at
  user-supplied fake centroids.

## Bug fixes

* Omitting `mode` from `mask()` or `mask_set()` now inherits the mode stored
  by `propose_roles()`; it no longer falls back silently to local defaults.
  An explicit collaborate-to-local change raises a classed
  `masque_mode_downgrade` warning. `mask_set()` rejects role plans carrying
  mixed mode provenance.

* `mask()` and `mask_set()` now warn (classed `masque_mode_unset`) when no
  `mode` is supplied and the `roles` table carries no mode provenance, instead
  of silently masking in `local` mode. A `data.table()` wrap or a `saveRDS()`
  round-trip strips the tibble attribute that records the mode, so the warning
  turns a silent local-mode downgrade into a recoverable one.
* Site-only environment candidates now require replicated treatment evidence
  across sites for automatic promotion. A block nested within one farm is
  left for review and not classified as an environment.
* Environment connectivity diagnostics now guard both dense incidence and
  environment-adjacency allocations. Oversized problems return an explicit
  `not_computed` diagnostic instead of attempting an unsafe allocation.
* Experiment-group diagnostics tolerate a small, recorded treatment overlap
  while rejecting genuinely interleaved groups. The evidence now reports the
  confined and shared-treatment fractions.
* Explicitly pinned role actions are no longer overwritten when a detected
  environment recommendation promotes a column to the `design` role.

* A medium-confidence or ambiguous environment candidate is now preserved as
  `design/keep` in both modes; it no longer falls through to a `covariate`
  default. Previously an unreplicated environment named with a site token
  outside the design-name heuristic (for example `county`, `location` or
  `farm`) could be silently row-permuted by a default `mask()`, moving
  observations between environments. Such a column is kept byte-identical and
  is never auto-aliased; pass `env =` to enable environment-aware masking.

* Invalid (non-syntactic) column names are now legalised in **every**
  `clean` mode, not only `"auto"`, and the repair is raised as a classed
  `masque_name_repaired` warning and recorded in the recipe. Previously,
  under `clean = "off"` an invalid name like `GY_%VARMAX` was silently
  rewritten by `make.names()` inside numeric synthesis with no map
  recorded, so the synthesised column no longer matched its source: the
  original column survived **unmasked** alongside the synthetic copy --
  a leak -- and the round-trip broke. `mask()` now legalises names up
  front in all modes, remaps the `roles` table, records the map, and
  `synthesise_numeric_local()` no longer rewrites names.
* `unmask()` now restores the original (pre-legalisation) column names,
  so a legalised name round-trips symmetrically with `apply_recipe()`.

# masque 0.8.2

## New features

* New `role_options()` renders the two-axis vocabulary as data: every
  role and action pair, the storage kinds the pair works for, and the
  reason it is constrained when it is. The grid is generated from the
  same compatibility rules `roles_validate()` enforces at `mask()`
  time, so it cannot drift from the validator.
  `role_options(kind = "factor")` filters to the combinations
  available for one column's storage kind.

## Minor improvements and fixes

* The *Getting started* vignette gains an "Editing the plan as code"
  section: vectorised `set_role()`, direct data-frame edits with `NA`
  action re-resolution, the `role_options()` grid, and hand-flagging
  `pii_suspected` on a sensitively valued column the name heuristic
  cannot see.

# masque 0.8.1

## Bug fixes

* The guided review's edit option (`e`) no longer destroys the session
  when the spreadsheet editor cannot start. `utils::edit()` on a data
  frame requires the X11 dataentry widget - missing on macOS without
  XQuartz and on headless systems - and its error previously propagated
  out of `masque()`, losing the proposal and the user's place. The
  editor call is now guarded: on failure a dependency-free console
  editor takes over (pick a column, then a role and an action from
  numbered menus). Every console edit is applied through `set_role()`,
  so vocabulary validation and default-action re-resolution match the
  scriptable path exactly, and the roles table's provenance attributes
  survive.
* The review prompt now accepts the bracketed forms it advertises
  (`[e]` is read as `e`).

# masque 0.8.0

## Safety fix: HIGH leakage findings are never silenced (breaking behaviour)

This release corrects a safety-contract defect in the guided workflow.
In 0.5.0 through 0.7.1, `masque()` and `mask_set()` wrapped their
internal `mask()` calls in `suppressWarnings()`, so the HIGH-leakage
warning raised by the collaborate-mode audit never reached the caller -
and the guided summary could then print sharing language for output the
audit had flagged. Generation must never imply release; the behaviour
now matches the documentation.

* `masque()` and `mask_set()` no longer suppress warnings from `mask()`.
  The HIGH-leakage finding is raised as a classed warning
  (`masque_high_leakage`) so callers can handle it programmatically.
* The package-managed writers - `masque()`'s `out` and `write_set()` -
  now **refuse to write** while a HIGH finding stands: nothing is
  written, and the flagged columns are listed with the remedy. A new
  `allow_high` argument (default `FALSE`) overrides the refusal after
  the custodian's own review; the override raises a
  `masque_high_override` warning and is recorded in the recipe's
  warnings, so the exception stays auditable. Local mode is never gated.
* The guided completion summary is status-first: it reports the audit
  tally (HIGH / medium / low), prints a `BLOCKED` block with the next
  corrective action when HIGH findings stand, and no longer prints
  "share only the synthetic output". `print()` on a masque object shows
  the same tally.
* The unconditional local-mode advisory is no longer a `warning()`. It
  forced callers (and this package's own examples) to blanket-suppress,
  which is exactly how the HIGH warning was lost - an alarm-fatigue
  defect. The reminder is recorded on the recipe and shown by `print()`
  and the guided summary instead. Genuine findings keep the warning
  channel to themselves.
* `mask()` now errors on unused `...` arguments instead of silently
  ignoring them, so a misspelled argument (e.g. `sedd = 1`) can no
  longer look like success.
* Documentation: README and the *Confidentiality model* vignette now
  describe the write gate, state plainly that `save_recipe()` does not
  encrypt, that generating a synthetic table is not a release decision,
  and that `masque` contributes evidence to Safe Data / Safe Outputs
  while the remaining Five Safes are organisational.

# masque 0.7.1

## Minor improvements and fixes

* The `masque_recipe` no longer carries the `detect_design()` artefact
  that `propose_roles()` stashes on the roles table (`attr(roles,
  "design")`, plus the `proposed_actions` / `mode` provenance). The
  recipe is contractually runtime-minimal, and the design object is not
  part of its contract; it inflated the saved recipe and, because its
  serialised size varies across R versions, could push `save_recipe()`
  output past the documented small-file budget on R-devel. Saved recipes
  are now smaller and deterministic across toolchains. No public API or
  round-trip behaviour changes -- `recipe(m)@roles` keeps every role and
  action assignment.

# masque 0.7.0

A conditional clone mode that preserves the treatment-to-outcome
relationship, so a causal model fitted on the synthetic recovers the
real treatment effect -- not just the marginal distribution.

## New features

* `mask()`, `mask_set()`, and `masque()` gain a `conditional` argument
  (default `FALSE`). With `conditional = TRUE`, the numeric block is
  re-simulated *within each treatment-by-design stratum*, not from
  one global Gaussian copula, so a row's synthetic outcome inherits the
  location of the treatment that row carries. The treatment-to-outcome
  map -- the quantity a causal model reads -- survives the clone, within
  sampling tolerance. The default `conditional = FALSE` preserves the
  exact 0.6.0 behaviour (global copula, marginal and structural fidelity
  only), so existing scripts are byte-identical.

  The motivation: structural and marginal fidelity alone are *not*
  sufficient for causal inference. A clone that matches every marginal
  and the global covariance can still sever the relationship between an
  arm and its response, because the outcomes are drawn from the pooled
  distribution and the treatment labels are relabelled independently. A
  model fitted on such a clone returns a null effect.

## Minor improvements and fixes

* The `masque_recipe` records two new fields, `conditional` (logical)
  and `conditioning_cols` (the treatment and retained design columns the
  clone stratified on), and `print(recipe(m))` now reports the clone
  fidelity (marginal / structural versus conditional). Recipes written
  by masque 0.6.0 and earlier read back with the back-compatible
  defaults (`conditional = FALSE`, no conditioning columns).
* Strata too small to fit a stratum-local copula are pooled into a
  graceful global fallback, so a conditional clone never fails on a
  sparse design cell; with no treatment or design column to condition
  on, the path degrades cleanly to the global copula with a note.

# masque 0.6.0

A two-axis roles step, a hygiene layer, column-name aliasing, a
multi-table set layer, and a single guided verb turn masque into an
end-to-end tool for confidential tabular data.

## Breaking changes

* The roles table is now **two-axis**: a `role` column (what a column
  is) and a new `action` column (what `mask()` does to it). The role
  vocabulary changed -- the old `keep` and `ignore` roles become the
  `keep` and `drop` *actions*, and new roles `date`, `id`, `text`, and
  `other` join `design` / `treatment` / `outcome` / `covariate`.
* `mask()` no longer requires a column roled `outcome`.
* Roles tables produced by masque 0.5.0 and earlier are upgraded
  automatically by `roles_validate()` (and therefore by `mask()`) with a
  one-time deprecation warning that preserves the old mode semantics, so
  existing scripts keep working. Re-run `propose_roles()` to silence the
  warning and adopt the new schema.

## The guided verb

* New `masque()` is the front door: one call reads the input (a data
  frame, a file, a folder, an Excel workbook, or a named list), proposes
  column roles, pauses for review in an interactive session, masks,
  audits, and - given an `out` path - writes the result. It dispatches a
  single table through `mask()` and a multi-table input through
  `mask_set()`, and returns the same object the lower-level verbs do, so
  it stays fully scriptable: pass an edited `roles` table to skip the
  prompt. (The internal S7 result class previously bound to `masque` is
  now `masque_obj`; the class name is unchanged.)

## Two-axis roles (breaking, with an upgrade path)

* The roles table now carries two columns instead of one: `role` (what
  a column *is*) and `action` (what `mask()` *does* to it). `role` is
  one of `design`, `treatment`, `outcome`, `covariate`, `date`, `id`,
  `text`, `other`; `action` is one of `keep`, `scramble`, `alias`,
  `drop`. `propose_roles()` resolves a mode-appropriate default action
  for every column, so the table you review is the masking plan that
  runs.
* New roles answer the three gaps the previous vocabulary left open: a
  first-class `date` role (date/time columns are row-permuted with
  class and NA pattern preserved), and the explicit "retain untouched"
  and "skip entirely" choices are now the `keep` and `drop` *actions*,
  available on any column, where they were once only the `keep` and
  `ignore` roles.
* `propose_roles()` gains a `mode` argument. The proposed actions
  differ between `local` and `collaborate` (for example a treatment is
  kept locally but aliased for collaboration); the table records the
  mode it was prepared for.
* New `set_role()` helper edits a roles table ergonomically.
  Re-assigning a column's role re-resolves its default action; passing
  an explicit `action`
  pins the column so a later mode change leaves it alone. Direct
  `roles$role[...] <-` edits still work.
* `mask()` no longer requires an `outcome` column. With none marked,
  the Gaussian copula simply re-simulates every scrambled numeric
  column jointly.
* `role = "design", action = "alias"` is a new opt-out from
  byte-identical design preservation: the design *structure* is kept
  but the site / block labels are hidden behind opaque aliases and
  restored by `unmask()`. The default for design columns remains
  `keep` (byte-identical).
* `roles_validate()` validates the (role, action, kind) combination and
  fails closed on impossible pairings (a scrambled design column, an
  aliased numeric, a scrambled id). It returns the validated table with
  any `NA` actions resolved.
* Roles tables produced by masque <= 0.5.0 (no `action` column; the
  `keep` / `ignore` roles; the `mask_levels` column) are upgraded
  automatically with a one-time deprecation warning, preserving the v1
  mode semantics exactly.

## Multi-table sets

* New `mask_set()` masks a whole multi-table dataset at once - a folder
  of CSV / TSV / `.fst` files, a multi-sheet Excel workbook, or a named
  list of data frames - returning one synthetic table per input table
  and a single private recipe bundle.
* **Cross-table-consistent aliasing.** A column that appears in several
  tables (a site code, a genotype name, a plot id) is detected as a
  *link* and aliased identically everywhere it occurs, so a join written
  against the synthetic set still resolves on the masked data. Links are
  proposed automatically and printed; override with the `links`
  argument, or set `links = FALSE` to mask each table independently.
* New `read_set()` ingests the folder / workbook / list into a named
  list of data frames (clean rectangles only - a missing header row or
  non-rectangular sheet fails with an explanatory error). New
  `write_set()` writes a masked set back out, mirroring the input format
  (workbook in, workbook out; folder in, folder of CSVs out). The
  private recipe bundle is never written by `write_set()`.
* `synthetic()`, `recipe()`, `apply_recipe()`, and `unmask()` all
  dispatch on the set: `synthetic()` returns the named list of tables,
  `recipe()` the bundle, and the round-trip verbs operate table by table.
* `data.table` joins Imports (fast `fread` / `fwrite`); `readxl` and
  `writexl` are Suggested for the Excel paths.

## Depth controls

* New `alias_names` argument on `mask()` hides the column names
  themselves - the last identifying surface a kept or design column
  exposes. `TRUE` replaces every retained name with an opaque alias
  (`col_001`, `col_002`, ...); a character vector aliases just the named
  columns. The original-to-alias map lives in the (private) recipe and
  is inverted by `apply_recipe()` and `unmask()`, so a pipeline written
  against the aliased synthetic round-trips. This realises the
  long-reserved `column_name_map` recipe slot. `reveal_maps()` now also
  prints the column-name map.

## Hygiene

* New `clean_table()` verb (and a `clean` argument on `mask()`, default
  `"auto"`) tidies a dirty table before masking: column names are
  legalised (valid, unique R names), and leading / trailing whitespace
  is trimmed from names and from character / factor labels. Both fixes
  are reported through `cli`, recorded in the recipe, and re-applied by
  `apply_recipe()` so retargeting still lines up.
* Near-duplicate labels - pairs that differ only in case (`"north"` vs
  `"North"`) or by a single edit (`"Compass"` vs `"Compas"`) - are
  *reported, never merged*: deciding whether two similar labels are the
  same value is a judgement masque leaves to the user. Set
  `clean = "report"` to preview fixes without applying them, or
  `clean = "off"` to skip hygiene entirely.

## Internal

* Dropped the `MASS` dependency: the copula now draws latent normals
  through a Cholesky factor of the regularised covariance, removing a
  hard import.

# masque 0.5.0

New feature release: joint-treatment masking plus role-table usability
and first-class date handling. `mask()` and `roles_validate()` now
accept designs with two or more treatment factors (factorial,
split-plot trials).

## Usability

* New `keep` role: users can now explicitly mark a column for
  byte-identical pass-through in both local and collaborate mode. This is
  distinct from `design`, which remains for experimental-design structure,
  and from `ignore`, which is still dropped in collaborate mode.
* `propose_roles()` now proposes Date / POSIX / difftime columns as
  `covariate`, where they were `ignore`. Date/time covariates are row-permuted,
  retain their original class, and preserve the cell-level NA mask.
* Unsupported column classes now default to `keep` with a clear note,
  avoiding a confusing attempt to synthesise objects masque does not know
  how to mask.

## Masking and recipes

* Collaborate-mode logical covariates now receive opaque level aliases,
  matching the documented categorical-covariate contract. `apply_recipe()`
  and `unmask()` round-trip those aliases back to logical values.
* `detect_design()` and its candidate proposer now honour user-supplied
  `keep` roles so explicitly-kept columns are not promoted into design
  hints.

## New features

* `mask()` now masks every column flagged `treatment`, not just one.
  Each treatment factor is aliased independently. A single treatment
  keeps the historical `trt_NNN` collaborate-mode alias prefix; with
  two or more, the column name is folded into the prefix
  (`<col>_trt_NNN`, e.g. `variety_trt_001`) so the opaque labels stay
  distinct and self-documenting, mirroring the categorical-covariate
  `<col>_LNN` convention. Aliasing each factor separately, not
  the treatment *combination*, preserves the per-factor structure that
  factorial models fit, and keeps each column's alias namespace -- and
  therefore `audit_mask()`'s leakage accounting -- unchanged.
* `roles_validate()` no longer errors when more than one column is
  flagged `treatment`. The round-trip path (`apply_recipe()`,
  `unmask()`) already inverted multiple per-column level maps, so
  recovery of every treatment factor works unchanged.

# masque 0.4.1

Maintenance release: contract-sharpening corrections plus the
documentation and metadata that were prepared for v0.4.0 but not
released. No new public exports. The two behaviour changes below are
deliberate fail-closed corrections to existing exports; user code
that depended on the silent failure mode will need to be updated.

## Behaviour: fail-closed corrections

* `apply_recipe()` and `unmask()` now **error** when a non-NA value is
  not present in the recipe's level map. Previously the row was
  silently coerced to `NA`, which could quietly poison downstream
  model matrices. Schema drift or a new treatment level in the input
  now fails closed with the offending values listed.
* `apply_recipe()` now verifies that the NA mask of `original` matches
  the recipe's recorded `integrity_fp`. A mismatch errors with
  guidance. New `check_integrity = TRUE` parameter (default) gives
  an escape hatch (`check_integrity = FALSE`) for workflows where the
  missingness has legitimately changed since the recipe was built.

## Bug fixes

* `unmask(x, rec)` now passes through atomic numeric, integer,
  logical, and `Date` / `POSIXct` vectors unchanged, matching the
  documented numeric pass-through contract. Previously these inputs
  errored when the recipe held no level maps.
* `audit_mask()`'s `exact_match_pct` now divides by the number of
  jointly-observed comparable cells, not by `nrow(df)`. Columns
  dominated by NAs no longer underreport leakage. The audit tibble
  gains a new `comparable_n` column for interpretability.
* `synthesise_geospatial()` now uses `original`'s NA mask as the
  authority for cell-level preservation (previously used `synth`'s
  mask, which could let synthesised coordinates leak into rows that
  the original had missing). Adds a `nrow(synth) == nrow(original)`
  check.

## Documentation

* `roles_validate()` error message for the multiple-treatment case is
  refreshed: drops the stale "v0.2 / deferred to v0.3" wording and
  guides the user to either edit the roles tibble or call
  `propose_roles(df, detect = FALSE)` for byte-stable v0.2.x
  behaviour.
* Stale "arrive in build-order steps 6-7" comment in `mask()`'s
  roxygen removed.
* `recipe_io.R` doc and the `recipe_anatomy` vignette reword the
  `include_simulator = TRUE` no-op without pinning it to v0.2 / v0.3.
* `roadmap` vignette restructured around feature areas. The hard
  version pins ("v0.3", "v0.4") are gone -- v0.3 / v0.4 shipped
  different features from the prior roadmap, so the pins were stale.
* `getting_started` vignette: "vignette('roadmap') -- what's planned
  for v0.3+" replaced by "features deliberately deferred from the
  current release".

## Test suite

* Local MET integration tests (`test-mask-end-to-end.R`,
  `test-mask-roundtrip-integration.R`) call
  `propose_roles(df, detect = FALSE)` so the suite is clean against
  the maintainer's local fixtures while the multi-treatment design
  decision remains roadmap.
* Three jitter tests that intentionally trigger the collaborate-mode
  HIGH-leakage warning now wrap with `expect_warning("HIGH leakage")`
  so future warning regressions remain visible.
* New tests cover: atomic numeric / integer / logical pass-through
  in `unmask()`; fail-closed unknown-level handling in
  `apply_recipe()` and `unmask()`; `integrity_fp` enforcement
  (positive, negative, and the `check_integrity = FALSE` escape
  hatch); `synthesise_geospatial()` NA-mask source authority and
  row-count check.

# masque 0.4.0

Adds first-class geospatial synthesis. One new export, no breaking
changes to the v0.3.0 surface.

## New export

* `synthesise_geospatial(synth, original, anchor_col, lat_col,
  lon_col, anchor_centroids, site_spread_deg, jitter_deg, seed)`  -- 
  re-anchors the latitude / longitude columns in a masqued data frame
  at user-supplied centroids, while preserving (a) the count of
  distinct sites per anchor level, (b) the per-site replication
  distribution, and (c) within-site tight clustering with
  between-site spread. The original positions are never published;
  the function reads them only to count distinct sites. NA pattern
  in coordinates is preserved cell-by-cell. RNG hygiene via
  `withr::local_preserve_seed()`.

  Motivated by the masque release walkthrough, where state-centroid
  + uniform-jitter (per-walkthrough recipe) failed to preserve the
  within-state clustering of real trial sites.

## CRAN and r-universe readiness

* Added `cran-comments.md` for first-submission notes.
* Added `.github/workflows/R-CMD-check.yaml` (r-lib standard matrix:
  Linux release / devel / oldrel-1, macOS release, Windows release).
* `R CMD check --as-cran` reports 0 errors, 0 warnings, 2 NOTEs
  (new-submission boilerplate and local HTML Tidy environmental).

## Documentation

* `R/synthesise_geospatial.R` carries the full roxygen doc + a
  `\donttest{}` example.

# masque 0.3.0

Adds automatic experimental-design detection and a sanity-check
visualisation. New public surface: 3 exports, 1 vignette.

## New exports

* `detect_design(df, roles = NULL, interactive = FALSE, threshold = 0.5,
  tie_delta = 0.02)` -- returns an S7 `design_summary` with the most
  likely design class (`CRD`, `RCBD`, `IBD/alpha-lattice`,
  `row-column`, `split-plot`, `factorial`, or `none`), per-rule scores,
  evidence, and a `recommended_roles` tibble. Rule engine, not ML.
* `design_summary` -- S7 class wrapping the detection result.
  `print()` is cli-styled and surfaces top-3 alternates so the user
  can see how confident the call was. Slots include `class_label`,
  `treatment_col`, `block_cols`, `whole_plot_col`, `sub_plot_col`,
  `spatial_cols`, `scores`, `evidence`, `recommended_roles`,
  `candidates`, `warnings`.
* `plot_design_summary(x, df, engine = c("base", "ggplot2"))` -- also
  registered as an S7 `plot()` method. Base-graphics sanity-check
  visualisation dispatched per class: replication tile, spatial
  layout, factor-nesting tree, treatment-frequency + NA-pattern.

## Behaviour change

* `propose_roles(df)` flips to `detect = TRUE` by default. The
  detected design's `recommended_roles` are overlaid on the name-based
  proposal, promoting structurally-identified treatments and blocks
  even when their column names don't match the design / treatment
  regexes (e.g., `gen` in an alpha-lattice). The `design_summary` is
  stashed as `attr(roles, "design")`. Pass `detect = FALSE` to
  recover the v0.2.x byte-stable behaviour.

## Design philosophy

* Detection is **read-only**. `mask()` synthesis behaviour is
  unchanged. Only `propose_roles()` consumes detection output, and
  only as role hints.
* Rule engine over ML: each of the six rules is a pure function
  returning a score in `[0, 1]` with evidence; the orchestrator picks
  the top above threshold, breaking ties in favour of the simpler
  design (CRD &lt; RCBD &lt; factorial &lt; IBD &lt; row-column &lt; split-plot).
* Visualisation is sanity-check grade. For publication-quality field
  layouts use `desplot::desplot()` or `ggplot2`-based packages.

## Suggests

* `agridat` -- canonical fixtures for tests and the new vignette.
* `ggplot2` -- optional plot engine via `engine = "ggplot2"`; base
  graphics is the default and the fallback.

## Limitations

* The detector cannot distinguish a true split-plot from a
  factorial-in-blocks: both have the same data layout. The
  whole-plot / sub-plot assignment uses cardinality (fewer levels =
  whole-plot), which is heuristic.
* Detection on fewer than ~20 rows is unreliable. Pass
  `detect = FALSE` for toy fixtures.

# masque 0.2.0

First public release of `masque` -- a structurally faithful development
surrogate for tabular datasets. Successor to the unreleased `synthPR`
v0.1.0 (folder-scanning multi-file API), rewritten around a single-file
data-frame-first interface and a round-trippable `recipe` object.

`masque` is not an anonymisation or differential-privacy tool. It produces
development surrogates suitable for building and debugging pipelines, and
a private `recipe` that re-targets a pipeline built against the synthetic
clone back onto the original data. See `vignette("confidentiality")` for
the threat model.

## Design

* **Strict 5-role taxonomy** for columns: `design`, `treatment`,
  `outcome`, `covariate`, `ignore`. Multi-outcome supported. Date /
  POSIX columns and PII-pattern column names default to `ignore`.
* **Two modes** with different safety postures:
  * `local` -- realistic dev surrogate for the data owner. Column names
    and level vocabularies preserved. Treatment-level permutation is
    opt-in. Issues a load-time warning when the synthetic is extracted.
  * `collaborate` -- give the synthetic to a collaborator while keeping
    the recipe private. Treatment + categorical-covariate levels are
    opaque-aliased (`trt_001`, `<col>_L01`). Numeric draws are
    jittered within column resolution; integer columns are
    stochastically rounded. `ignore` columns are dropped.
    `audit_mask()` runs automatically and warns on HIGH leakage.

## Public API (11 exports)

* `propose_roles(df)` -- heuristics-driven role tibble; the user edits
  and passes to `mask()`.
* `roles_validate(roles, df)` -- fail-closed structural + semantic check.
* `mask(df, roles, mode, seed, ...)` -- returns an S7 `masque` object.
* `synthetic(m)` / `recipe(m)` -- accessors that hide S7.
* `apply_recipe(original, recipe)` -- forward translate original-namespace
  data into the synthetic namespace.
* `unmask(x, recipe, column = NULL)` -- inverse on a data frame or atomic
  vector; round-trips a pipeline back to the original.
* `save_recipe(rec, path, include_simulator = FALSE)` /
  `read_recipe(path)` -- runtime-minimal `.rds` persistence (under 10 KB
  on a 17,000-row, 38-column MET fixture).
* `audit_mask(m, original = NULL, print = TRUE)` -- first-class leakage
  audit returning the per-column severity tibble.
* `reveal_maps(recipe)` -- explicit, banner-fenced unmasked-map reveal
  (never automatic; `print(recipe)` is redacted by default).

## Synthesis engine

* Numeric: per-column empirical-quantile marginals + a single global
  Pearson copula correlation matrix sampled via Gaussian copula.
* Categorical: within-column row permutation that preserves the level
  set and marginal frequencies.
* NA mask: preserved cell-by-cell from the original.
* Design columns: byte-identical pass-through in both modes.

## Confidentiality

* RNG hygiene throughout (`withr::with_seed` / `local_preserve_seed`);
  `mask()` does not mutate the caller's `.Random.seed`.
* `recipe` is runtime-minimal by default -- no copula matrix or raw
  marginals stored. SHA-256 NA-mask fingerprint provided as an
  integrity check, not a privacy primitive.
* `print(recipe)` redacted by default; `reveal_maps()` is the only
  unmasked path.
* `audit_mask()` flags retained PII-pattern columns, unaliased
  treatments under collaborate, rare-level leakage, and numeric exact-
  match rates above the per-role thresholds.

## Documentation

* Four vignettes: `getting_started`, `confidentiality`,
  `recipe_anatomy`, `roadmap`.
* `inst/extdata/john_alpha.csv` -- 72-row, 7-column public fixture
  derived from `agridat::john.alpha` (John 1987, alpha design).

## History

Predecessor `synthPR` v0.1.0 (folder-scanning, multi-file) is archived
at `_legacy/synthPR_v0.1.0/` in the development workspace and is not
distributed.
