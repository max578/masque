## Submission

This is masque 0.18.1, a fix release that closes disclosure faults. masque
makes synthetic copies of confidential tables. A review of 0.18.0 found cases in
which a copy could show more of the original data than the documentation says,
with no warning: real follow-up times in a default copy, real place names in a
copy meant to be shared, and the index of a `data.table`, which gives the
original row order. It also found wrong results, such as merged identifiers of
16 digits. These are corrected here. A copy made for a trusted partner still
reuses measured values by design. A new warning, `masque_real_values`, now names
those columns and the remedy. We submit within two months of 0.18.0
because users of 0.18.0 may be sharing such copies.

`NEWS.md` lists the changes, breaking changes first. Some calls now stop, and
some copies change under the same seed, because the faults could not be closed
otherwise. openssl moves from Suggests to Imports. The maintainer and the
licence are unchanged.

## Test environments

* Local: macOS (Apple Silicon), R 4.6.1, S7 1.0.0.

To keep the check short, the regression tests (`test-fix*`) run only where
`NOT_CRAN` is set. They pass locally.

## R CMD check results

0 errors | 0 warnings | 1 note

* The incoming check may list the ROR ID `02xwr1996` as possibly invalid, with
  ror.org answering 429 (Too Many Requests). The ID is that of the Grains
  Research and Development Corporation and is active in the ROR registry.
* "deciles" and "th" are flagged as possibly misspelled in the Description.
  Both are correct: "th" is the suffix of "99th percentile".
* Days since last update: see above.

## Reverse dependencies

None.

## Data shipped with the package

The examples and vignettes use two small public fixtures derived from the
agridat package (MIT), with values unchanged:

* `inst/extdata/john_alpha.csv`, from `agridat::john.alpha` (John and
  Williams 1995, *Cyclic and Computer Generated Designs*, p. 146).
* `inst/extdata/met_set/`, from `agridat::australia.soybean`.

No confidential or licence-restricted data ships with the package.
