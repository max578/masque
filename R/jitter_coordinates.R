#' Coarsen geographic coordinates by an on-land privacy jitter
#'
#' Displaces latitude / longitude pairs by a small random distance, in place,
#' so a synthetic table can carry realistic coordinates without revealing the
#' true location of a field, farm or site. Two geographic-masking schemes are
#' offered. The default `"donut"` displaces every point by a distance drawn
#' uniformly (by area) from an annulus between `min_km` and `max_km`, in a
#' random direction: this guarantees a minimum displacement (a privacy floor --
#' no point is left almost where it started) while bounding the maximum drift.
#' The `"gaussian"` scheme adds independent normal noise of standard deviation
#' `sd_km` to each axis; it is simpler but has an unbounded tail, so a handful
#' of points can move much further than intended.
#'
#' The displacement is computed in kilometres and converted to degrees with a
#' `cos(latitude)` correction on longitude, so the ground distance stays close
#' to the requested magnitude at any latitude. Each candidate is checked against a
#' land mask and re-drawn until it falls on land, so a coastal point is never
#' pushed offshore. The original NA pattern is preserved cell-by-cell and the
#' two axes stay paired (if either coordinate is missing, both are set to NA).
#'
#' @section One displacement per site:
#'
#' One displacement is drawn per **site**, not per row, and broadcast to every
#' row of that site. A table that holds many rows per physical place -- plots
#' within a trial, samples within a paddock, observations within a farm --
#' therefore comes back with one masked coordinate per place, exactly as the
#' source table has one true coordinate per place. `by` chooses how a site is
#' identified:
#'
#' - `by = NULL` (default) treats rows that share an input coordinate pair, to
#'   nine decimal places, as one site. This needs no user action. Points
#'   recorded separately within one field each count as a site, so each moves on
#'   its own and their mean stays close to the middle of the field. Name the
#'   field in `by` to move them together.
#' - `by = c("trial")` (one or more column names) treats rows sharing those
#'   values as one site, for the case where a site's recorded coordinates differ
#'   slightly between rows. Where such a group holds more than one distinct
#'   input coordinate, the group's row-weighted centroid is used and the
#'   consolidation is reported. Where one recorded position falls in more than
#'   one group, for example with `by = "plot"` or one position repeated over
#'   years, the groups move on their own and their mean lies near the position.
#'   A `masque_geo_ungrouped` warning then says so.
#' - `by = FALSE` displaces every row independently, as versions before 0.10.0
#'   did, and warns if the input carries repeated coordinate pairs. The draw
#'   follows the row's position, so shuffled rows move differently.
#'
#' The draw is a function of the seed, the two column names and the site's
#' value: its coordinates, or its `by` values. Row order and the other sites
#' in the table play no part.
#'
#' Displacing each row of a repeated coordinate separately leaks the site.
#' Donut displacement is isotropic, so the mean of many independent draws
#' around one true site converges on that site: averaging the 360 rows of
#' a single trial recovers the true position to a median 0.64 km, against the
#' 5 km floor the donut was asked for. One draw per site removes the estimator
#' and leaves the full displacement in place.
#'
#' @section Repeated rebuilds:
#'
#' One displacement per site holds *within* a masked table. It does not hold
#' across several. Each rebuild with a fresh seed draws independently, so a
#' site masked repeatedly and kept in several versions can be averaged back
#' out, exactly as its rows could be before. Measured at the 5-20 km default:
#'
#' \tabular{lr}{
#'   Rebuilds kept \tab Median recovery error \cr
#'   1  \tab 14.6 km \cr
#'   2  \tab  9.4 km \cr
#'   4  \tab  6.3 km \cr
#'   8  \tab  4.4 km \cr
#'   16 \tab  3.1 km
#' }
#'
#' Seven kept rebuilds fall below the 5 km floor the donut was asked for.
#'
#' A known region also cuts the annulus. Someone who knows a site lies in a
#' square a few times `max_km` wide or smaller can discard the part of the
#' annulus around the released point that falls outside it, with no second
#' release needed.
#'
#' The remedy is to **reuse the seed**. The same `seed` gives a site the same
#' displacement in every rebuild, even when rows are shuffled, added or removed,
#' so any number of rebuilds yields one point and nothing to average. Three
#' things start a new draw for a site: a different seed, a changed site value
#' (a corrected coordinate, a renamed `by` label) and renamed coordinate
#' columns. A clone built before version 0.17.0 used a different draw, so a
#' rebuild under 0.17.0 is a new release of those sites even with the same seed.
#' Treat each of these as a fresh seed: retire the versions it replaces. The seed
#' reveals every displacement, so it stays as confidential as the recipe. A seed
#' has 31 bits: where a clone shows site labels and holds two pairs at one place,
#' it can be found by search, so alias the label or declare one pair.
#'
#' Choose the unit carefully. It is the finest grouping that denotes **one
#' physical place at one time**. For a multi-year trial series that is location
#' by year, not location alone: trials at one named location in different
#' seasons usually sit in different paddocks, and one displacement for all of
#' them would misplace every season but one. Where the table gives one position
#' for all the seasons of a location, use the location, since the seasons would
#' otherwise average back to it.
#'
#' @section Choosing the magnitude:
#'
#' The right displacement depends on the density of the entities you are
#' protecting: the masked point should be spatially k-anonymous (roughly, at
#' least k comparable entities lie closer to the masked point than the true
#' one). Individual-level urban health data is
#' typically masked with a standard deviation of about 1 km, because cities are
#' dense. Agricultural fields and farms are orders of magnitude sparser, so a
#' comparable level of protection needs a much larger displacement -- a donut of
#' roughly 5 to 20 km (the default) moves a point across several properties
#' while keeping it in the same agroclimatic region. For a formal guarantee,
#' calibrate `min_km` / `max_km` to the local field density to reach a target
#' k-anonymity.
#'
#' @param df A data frame containing the coordinate columns.
#' @param lat_col,lon_col Column names of the latitude and longitude (numeric,
#'   in decimal degrees). A latitude beyond 90 or a longitude beyond 180, as in
#'   eastings and northings in metres, is refused with
#'   `masque_bad_coords_refusal`: convert them to degrees first.
#' @param by How rows are grouped into sites. `NULL` (default) groups rows that
#'   share an identical input coordinate pair. A character vector names one or
#'   more columns of `df` whose values identify a site. `FALSE` displaces every
#'   row independently (the pre-0.10.0 behaviour). See the section above.
#' @param method `"donut"` (default) or `"gaussian"`.
#' @param min_km,max_km Inner and outer radii of the donut, in kilometres
#'   (used when `method = "donut"`). Every site moves at least `min_km` and at
#'   most `max_km`, computed on a sphere. On the ellipsoid of the Earth the
#'   distance is within 1 per cent of that, up to 80 degrees of latitude and for
#'   radii up to 20 km. Near the equator a site can move 0.7 per cent less than
#'   `min_km`.
#' @param sd_km Per-axis standard deviation in kilometres (used when
#'   `method = "gaussian"`).
#' @param on_land Controls the land constraint. `TRUE` (default) rejects any
#'   displacement that lands in the sea, using [maps::map.where()] (requires the
#'   `maps` package). A function `function(lon, lat)` returning a logical vector
#'   supplies your own test (for example an `sf`-based high-resolution
#'   coastline). `FALSE` applies no constraint. Any other value is refused. The test conditions the annulus:
#'   near a coast the accepted directions are the ones on land, so the mean
#'   displacement points inland and the median distance can move by kilometres,
#'   while no point falls inside `min_km`. A site that cannot reach land is
#'   missing.
#' @param max_tries Maximum re-draws per site before giving up. Default `100`,
#'   which is also what `coords` in [mask()] uses.
#'   A site that cannot be placed on land is set to `NA` on both axes, with a
#'   warning: masque never emits the true coordinate as though it were masked.
#' @param seed Optional integer seed for reproducibility. With `NULL` (default)
#'   every call moves the points differently. The caller's RNG state
#'   is preserved. Several published jitters of the same point average toward
#'   it: keep the seed (a [mask()] recipe records it) and do not publish more
#'   than one jittered release of the same sites.
#' @param .group Internal. A pre-computed grouping vector of length
#'   `nrow(df)`, used by [mask()] to group by the *original* table's site
#'   structure. Takes precedence over `by`. Not for direct use.
#'
#' @return `df`, in the class it was given, with `lat_col` and `lon_col` overwritten by the jittered
#'   coordinates (rounded to five decimal places, about one metre).
#'
#' @references
#' Hampton, K. H., Fitch, M. K., Allshouse, W. B., Doherty, I. A., Gesink,
#' D. C., Leone, P. A., Serre, M. L., & Miller, W. C. (2010). Mapping health
#' data: improved privacy protection with donut method geomasking. *American
#' Journal of Epidemiology, 172*(9), 1062-1069. \doi{10.1093/aje/kwq248}
#'
#' Zandbergen, P. A. (2014). Ensuring confidentiality of geocoded health data:
#' assessing geographic masking strategies for individual-level data. *Advances
#' in Medicine, 2014*, 567049. \doi{10.1155/2014/567049}
#'
#' @examples
#' # Four plots at each of three sites: one masked coordinate per site.
#' df <- data.frame(
#'   site = rep(c("A", "B", "C"), each = 4),
#'   lat  = rep(c(-34.9, -35.2, -33.6), each = 4),
#'   lon  = rep(c(138.6, 142.0, 148.2), each = 4)
#' )
#' if (requireNamespace("maps", quietly = TRUE)) {
#'   out <- jitter_coordinates(df, "lat", "lon", min_km = 5, max_km = 20,
#'                             seed = 1)
#'   nrow(unique(out[c("lat", "lon")])) # 3, one pair per site
#' }
#'
#' @seealso [synthesise_geospatial()] to instead re-anchor coordinates at
#'   user-supplied fake centroids.
#'
#' @export
jitter_coordinates <- function(df, lat_col, lon_col,
                               by = NULL,
                               method = c("donut", "gaussian"),
                               min_km = 5, max_km = 20, sd_km = 10,
                               on_land = TRUE, max_tries = 100L,
                               seed = NULL,
                               .group = NULL) {
  res <- .jitter_coords_impl(
    df, lat_col, lon_col,
    by = by, method = method, min_km = min_km, max_km = max_km,
    sd_km = sd_km, on_land = on_land, max_tries = max_tries,
    seed = seed, .group = .group
  )
  res$df
}

# Worker behind jitter_coordinates(). Also returns a report (sites,
# consolidated, unplaced) that mask() records on the recipe.
.jitter_coords_impl <- function(df, lat_col, lon_col,
                                by = NULL,
                                method = c("donut", "gaussian"),
                                min_km = 5, max_km = 20, sd_km = 10,
                                on_land = TRUE, max_tries = 100L,
                                seed = NULL,
                                .group = NULL) {
  method <- match.arg(method)
  if (!is.data.frame(df)) {
    cli::cli_abort("`df` must be a data frame; got {.cls {class(df)[1]}}.")
  }
  for (cn in c(lat_col, lon_col)) {
    if (!cn %in% names(df)) {
      cli::cli_abort("Column {.field {cn}} not found in `df`.")
    }
    if (!is.numeric(df[[cn]])) {
      cli::cli_abort("Column {.field {cn}} must be numeric decimal degrees.")
    }
  }
  if (method == "donut" && (min_km < 0 || max_km <= min_km)) {
    cli::cli_abort(
      "Need `0 <= min_km < max_km`; got min_km = {min_km}, max_km = {max_km}."
    )
  }
  if (method == "gaussian" && sd_km <= 0) {
    cli::cli_abort("`sd_km` must be positive.")
  }
  if (any(abs(df[[lat_col]]) > 90, na.rm = TRUE) ||
    any(abs(df[[lon_col]]) > 180, na.rm = TRUE)) {
    cli::cli_abort(c(
      paste0(
        "{.field {lat_col}} and {.field {lon_col}} are not a latitude and a ",
        "longitude in decimal degrees."
      ),
      x = paste0(
        "A latitude lies between -90 and 90 and a longitude between -180 ",
        "and 180."
      ),
      i = "Convert map coordinates in metres to degrees first, or drop them."
    ), class = c("masque_bad_coords_refusal", "orchestra_refusal"))
  }
  grouping <- .resolve_coord_grouping(by, .group, df)

  land_fn <- .resolve_land_fn(on_land)

  withr::local_preserve_seed()
  root <- .resolve_seed(seed)

  lat <- df[[lat_col]]
  lon <- df[[lon_col]]
  new_lat <- lat
  new_lon <- lon
  # Pairing: a coordinate is only valid when both axes are present.
  pair_na <- is.na(lat) | is.na(lon)
  new_lat[pair_na] <- NA_real_
  new_lon[pair_na] <- NA_real_

  valid <- which(!pair_na)
  if (!length(valid)) {
    df[[lat_col]] <- new_lat
    df[[lon_col]] <- new_lon
    return(list(df = df, report = .coord_report(grouping$mode, 0L, 0L)))
  }

  lat_v <- lat[valid]
  lon_v <- lon[valid]
  # Rows are one site when their coordinates agree to nine decimal places, about
  # 0.1 mm, so writing the table to a file and back does not start a new draw.
  # Adding zero merges -0 with 0.
  pair_key <- paste(
    sprintf("%.9f", lat_v + 0), sprintf("%.9f", lon_v + 0),
    sep = "\r"
  )

  site_key <- switch(grouping$mode,
    coordinate = pair_key,
    row        = as.character(seq_along(valid)),
    column     = .site_key(lapply(grouping$key, function(x) x[valid]))
  )
  ug <- unique(site_key)
  gi <- match(site_key, ug)
  n_sites <- length(ug)

  if (identical(grouping$mode, "row") && anyDuplicated(pair_key)) {
    n_shared <- sum(duplicated(pair_key))
    cli::cli_warn(c(
      paste0(
        "`by = FALSE`: {n_shared} row{?s} share a coordinate pair with ",
        "another row and will be displaced independently."
      ),
      x = paste0(
        "Identical positions are split apart, which fabricates within-site ",
        "variation and lets the site's true centroid be recovered by averaging."
      ),
      i = paste0(
        "Use {.code by = NULL} (the default) to keep each site's rows ",
        "together, or name the site columns with {.arg by}."
      )
    ), class = "masque_geo_ungrouped")
  }

  if (identical(grouping$mode, "column")) {
    groups_at <- unique(data.frame(p = pair_key, g = site_key))$p
    n_split <- length(unique(groups_at[duplicated(groups_at)]))
    if (n_split) {
      cli::cli_warn(c(
        paste0(
          "{n_split} recorded position{?s} fall{?s/} in more than one group ",
          "of {.arg by}."
        ),
        x = paste0(
          "Each group is displaced on its own, so the real position can be ",
          "recovered by averaging the groups."
        ),
        i = "Name a coarser unit in {.arg by}, or use {.code by = NULL}."
      ), class = "masque_geo_ungrouped")
    }
  }

  # One source coordinate per site. In column mode a site whose rows disagree
  # is moved to its row-weighted centroid, and this is reported.
  first_idx <- match(seq_len(n_sites), gi)
  src_lat <- lat_v[first_idx]
  src_lon <- lon_v[first_idx]
  consolidated <- character()
  if (identical(grouping$mode, "column")) {
    combos <- unique(data.frame(g = gi, p = pair_key, stringsAsFactors = FALSE))
    hit <- which(tabulate(combos$g, nbins = n_sites) > 1L)
    if (length(hit)) {
      cnt <- tabulate(gi, nbins = n_sites)
      src_lat <- as.numeric(rowsum(lat_v, gi, reorder = TRUE)) / cnt
      src_lon <- as.numeric(rowsum(lon_v, gi, reorder = TRUE)) / cnt
      consolidated <- ug[hit]
      spread <- .site_spread_km(lat_v, lon_v, gi, hit)
      shown <- utils::head(consolidated, 5L)
      cli::cli_warn(c(
        paste0(
          "{length(hit)} site{?s} named by {.arg by} hold more than one ",
          "input coordinate and were consolidated to the site centroid."
        ),
        i = "Site{?s}: {.val {shown}}.",
        i = "Widest internal spread {round(max(spread), 1)} km."
      ), class = "masque_geo_consolidated")
      wide_limit <- if (method == "donut") max_km else 3 * sd_km
      wide <- hit[spread > wide_limit]
      if (length(wide)) {
        wide_shown <- utils::head(ug[wide], 5L)
        cli::cli_warn(c(
          paste0(
            "{length(wide)} site{?s} span more than the displacement radius ",
            "({round(wide_limit, 1)} km) internally."
          ),
          x = paste0(
            "Consolidating them discards real spatial structure; {.arg by} ",
            "may name too coarse a unit."
          ),
          i = "Site{?s}: {.val {wide_shown}}."
        ), class = "masque_geo_wide_group")
      }
    }
  }

  out_lat <- rep(NA_real_, n_sites)
  out_lon <- rep(NA_real_, n_sites)
  pending <- seq_len(n_sites)
  tries <- 0L
  while (length(pending) > 0L && tries < max_tries) {
    tries <- tries + 1L
    la <- src_lat[pending]
    lo <- src_lon[pending]
    u <- .site_uniforms(root, c(lat_col, lon_col), ug[pending], tries)
    if (method == "donut") {
      # sqrt of a uniform on [min^2, max^2] is uniform by AREA over the annulus.
      radius <- sqrt(min_km^2 + u[, 1L] * (max_km^2 - min_km^2))
      bearing <- u[, 2L] * 2 * pi
      d_north <- radius * cos(bearing)
      d_east <- radius * sin(bearing)
    } else {
      d_north <- stats::qnorm(u[, 1L], 0, sd_km)
      d_east <- stats::qnorm(u[, 2L], 0, sd_km)
    }
    cand_lat <- la + d_north / 111.32
    cand_lon <- lo + d_east / (111.32 * cos(la * pi / 180))
    ok <- land_fn(cand_lon, cand_lat)
    ok[is.na(ok)] <- FALSE
    out_lat[pending[ok]] <- round(cand_lat[ok], 5L)
    out_lon[pending[ok]] <- round(cand_lon[ok], 5L)
    pending <- pending[!ok]
  }
  if (length(pending) > 0L) {
    # Fail closed. Leaving the site unchanged would ship the TRUE coordinate
    # inside a table the caller believes is masked.
    cli::cli_warn(c(
      paste0(
        "{length(pending)} site{?s} could not be placed on land in ",
        "{max_tries} tries."
      ),
      x = "Set to NA on both axes; the true coordinate is not kept.",
      i = paste0(
        "Widen the radii or pass a finer {.arg on_land} test. ",
        "{.fn jitter_coordinates} also takes a larger {.arg max_tries}, ",
        "which {.arg coords} does not."
      )
    ), class = "masque_geo_unplaced")
  }

  new_lat[valid] <- out_lat[gi]
  new_lon[valid] <- out_lon[gi]
  df[[lat_col]] <- new_lat
  df[[lon_col]] <- new_lon
  list(
    df = df,
    report = .coord_report(
      grouping$mode, n_sites, length(valid),
      consolidated = consolidated, unplaced = length(pending)
    )
  )
}

# Two uniforms in (0, 1) per site for one try: a pure function of the seed,
# the coordinate pair, the try and the site's value. Nothing depends on row
# order, on the other sites or on the RNG kind, so a pinned seed gives a site
# the same displacement in any table that holds it.
.site_uniforms <- function(root, pair, keys, try) {
  hash <- digest::getVDigest("sha256")
  h <- hash(
    enc2utf8(paste(root, pair[1L], pair[2L], try, keys, sep = "\r")),
    serialize = FALSE
  )
  word <- function(from) {
    high <- strtoi(substr(h, from, from + 5L), 16L)
    low <- strtoi(substr(h, from + 6L, from + 12L), 16L)
    (high * 16^7 + low + 0.5) / 16^13
  }
  cbind(word(1L), word(14L))
}

# A structured account of one coordinate-pair jitter, recorded on the recipe.
.coord_report <- function(mode, n_sites, n_rows,
                          consolidated = character(), unplaced = 0L) {
  list(
    grouping     = mode,
    n_sites      = as.integer(n_sites),
    n_rows       = as.integer(n_rows),
    consolidated = as.character(consolidated),
    unplaced     = as.integer(unplaced)
  )
}

# Resolve `by` / `.group` into a grouping mode and, in column mode, the
# grouping vectors. `.group` (built by mask() on the original) wins over `by`.
.resolve_coord_grouping <- function(by, .group, df) {
  if (!is.null(.group)) {
    if (length(.group) != nrow(df)) {
      cli::cli_abort(paste0(
        "`.group` must have one entry per row of `df` ({nrow(df)}); ",
        "got {length(.group)}."
      ))
    }
    return(list(mode = "column", key = list(.group)))
  }
  if (is.null(by)) {
    return(list(mode = "coordinate", key = NULL))
  }
  if (isFALSE(by)) {
    return(list(mode = "row", key = NULL))
  }
  if (isTRUE(by)) {
    cli::cli_abort(c(
      "`by = TRUE` is not a grouping.",
      i = paste0(
        "Use {.code by = NULL} to group rows by identical input coordinate, ",
        "or name the site columns, for example {.code by = \"trial\"}."
      )
    ))
  }
  if (!is.character(by) || !length(by)) {
    cli::cli_abort(paste0(
      "`by` must be `NULL`, `FALSE`, or a character vector of column names; ",
      "got {.cls {class(by)[1]}}."
    ))
  }
  missing_cols <- setdiff(by, names(df))
  if (length(missing_cols)) {
    cli::cli_abort(
      "`by` column{?s} not found in `df`: {.field {missing_cols}}."
    )
  }
  list(mode = "column", key = unname(as.list(.cols(df, by))))
}

# Collapse one or more grouping vectors into a single site key. NA is a level
# like any other: rows with a missing site label form their own site.
.site_key <- function(cols) {
  parts <- lapply(cols, function(x) {
    x <- .level_key(x)
    x[is.na(x)] <- "NA"
    x
  })
  do.call(paste, c(parts, list(sep = "\r")))
}

# Bounding-box diagonal, in km, of each named site's input coordinates.
.site_spread_km <- function(lat_v, lon_v, gi, which_sites) {
  sp <- split(seq_along(gi), gi)
  vapply(which_sites, function(k) {
    idx <- sp[[as.character(k)]]
    la <- lat_v[idx]
    lo <- lon_v[idx]
    d_lat <- diff(range(la)) * 111.32
    d_lon <- diff(range(lo)) * 111.32 * cos(mean(la) * pi / 180)
    sqrt(d_lat^2 + d_lon^2)
  }, numeric(1))
}

# Resolve the `on_land` argument into a vectorised predicate (lon, lat) -> lgl.
.resolve_land_fn <- function(on_land) {
  if (is.function(on_land)) {
    return(on_land)
  }
  if (isTRUE(on_land)) {
    if (!requireNamespace("maps", quietly = TRUE)) {
      cli::cli_abort(c(
        "`on_land = TRUE` needs {.pkg maps}.",
        i = paste0(
          "Install {.pkg maps}, pass your own {.code function(lon, lat)} ",
          "test, or set {.code on_land = FALSE}."
        )
      ))
    }
    return(function(lo, la) !is.na(maps::map.where("world", lo, la)))
  }
  if (!isFALSE(on_land)) {
    cli::cli_abort(
      "`on_land` must be `TRUE`, `FALSE` or a {.code function(lon, lat)}.",
      class = c("masque_bad_coords_refusal", "orchestra_refusal")
    )
  }
  function(lo, la) rep(TRUE, length(lo))
}

# Normalise mask()'s `coords` into a list of full jitter specs. Defaults: a
# 5-20 km donut on land, grouped by identical input coordinate.
.normalise_coords <- function(coords, df) {
  if (is.null(coords)) {
    return(list())
  }
  if (is.character(coords) && length(names(coords))) {
    coords <- list(coords)
  }
  if (!is.list(coords)) {
    cli::cli_abort(c(
      paste0(
        "`coords` must be a named `c(lat =, lon =)`, a ",
        "`list(lat =, lon =, ...)`, or a list of them."
      )
    ))
  }
  # A single pair may be passed bare, with its parameters beside it.
  if (any(c("lat", "lon") %in% names(coords))) {
    coords <- list(coords)
  }
  lapply(coords, function(spec) {
    if (is.character(spec)) spec <- as.list(spec)
    if (is.null(spec[["lat"]]) || is.null(spec[["lon"]])) {
      cli::cli_abort("Each `coords` entry needs `lat` and `lon` column names.")
    }
    .check_coord_keys(spec)
    for (cn in c(spec[["lat"]], spec[["lon"]])) {
      if (!cn %in% names(df)) {
        cli::cli_abort("Coordinate column {.field {cn}} not found in `df`.")
      }
      if (!is.numeric(df[[cn]])) {
        cli::cli_abort(
          "Coordinate column {.field {cn}} must be numeric decimal degrees."
        )
      }
    }
    # A `c(lat = "a", lon = "b", min_km = 5)` vector coerces the numbers to
    # strings; coerce them back so both the vector and the list forms work.
    num <- function(x, default) if (is.null(x)) default else as.numeric(x)
    on_land <- spec[["on_land"]]
    if (is.null(on_land)) {
      on_land <- TRUE
    } else if (is.character(on_land)) {
      on_land <- as.logical(on_land)
    }
    list(
      lat     = as.character(spec[["lat"]]),
      lon     = as.character(spec[["lon"]]),
      by      = .normalise_coord_by(spec[["by"]], df),
      method  = spec[["method"]] %||% "donut",
      min_km  = num(spec[["min_km"]], 5),
      max_km  = num(spec[["max_km"]], 20),
      sd_km   = num(spec[["sd_km"]], 10),
      on_land = on_land
    )
  })
}

# Normalise one spec's `by`. NULL: identical coordinate; FALSE (also the text
# "FALSE" left by c()): per row; character: site columns in the original.
# A misspelt key would leave a default in place, so the masking could be weaker
# than the caller asked for.
.check_coord_keys <- function(spec) {
  known <- c("lat", "lon", "by", "method", "min_km", "max_km", "sd_km", "on_land")
  given <- names(spec) %||% rep("", length(spec))
  unknown <- setdiff(given, known)
  if (length(unknown)) {
    unknown[!nzchar(unknown)] <- "<unnamed>"
    cli::cli_abort(c(
      "{cli::qty(length(unknown))}Unknown key{?s} in a `coords` entry: {.val {unknown}}.",
      i = "Known keys: {.val {known}}."
    ), class = c("masque_bad_coords_refusal", "orchestra_refusal"))
  }
}

.normalise_coord_by <- function(by, df) {
  if (is.null(by)) {
    return(NULL)
  }
  if (is.character(by) && length(by) == 1L && by %in% c("TRUE", "FALSE")) {
    by <- as.logical(by)
  }
  if (isFALSE(by)) {
    return(FALSE)
  }
  if (isTRUE(by)) {
    cli::cli_abort(c(
      "`by = TRUE` is not a grouping.",
      i = paste0(
        "Omit {.arg by} to group rows by identical input coordinate, or name ",
        "the site columns, for example {.code by = \"trial\"}."
      )
    ))
  }
  if (!is.character(by)) {
    cli::cli_abort(paste0(
      "A `coords` entry's `by` must be `NULL`, `FALSE`, or column names; ",
      "got {.cls {class(by)[1]}}."
    ))
  }
  missing_cols <- setdiff(by, names(df))
  if (length(missing_cols)) {
    cli::cli_abort(c(
      "`coords` grouping column{?s} not found: {.field {missing_cols}}.",
      i = paste0(
        "Sites are grouped on the original table, so {.arg by} names its ",
        "columns."
      )
    ))
  }
  by
}

# All coordinate column names across a set of normalised specs.
.coord_cols <- function(specs) {
  unique(unlist(lapply(specs, function(s) c(s$lat, s$lon)), use.names = FALSE))
}

# A declared coordinate must already have action keep in the reviewed roles;
# any other action, proposed or chosen, is refused rather than overridden.
.coords_require_keep <- function(roles, coord_cols) {
  idx <- which(roles$col %in% coord_cols & roles$action != "keep")
  if (!length(idx)) {
    return(invisible(roles))
  }
  bad <- roles$col[idx]
  bad_act <- unique(roles$action[idx])
  noun <- if (length(bad) == 1L) "column" else "columns"
  verb <- if (length(bad) == 1L) "has" else "have"
  bad_code <- paste0("c(", paste0("\"", bad, "\"", collapse = ", "), ")")
  cli::cli_abort(c(
    paste0(
      "Declared coordinate {noun} {.field {bad}} {verb} the action ",
      "{.val {bad_act}} in {.arg roles}."
    ),
    x = paste0(
      "A coordinate declared to {.arg coords} is coarsened and kept, which ",
      "would override the reviewed action."
    ),
    i = paste0(
      "Set the action to {.val keep} ({.code set_role(roles, {bad_code}, ",
      "action = \"keep\")}), or remove the pair from {.arg coords}."
    )
  ), class = c("masque_coords_action_refusal", "orchestra_refusal"))
}

# Jitter each spec in place and return the frame with one report per spec.
# Sites are grouped on `original`; the pair's names separate its draws.
.apply_coord_jitter <- function(synth, specs, seed, original = NULL) {
  n <- length(specs)
  if (!n) {
    return(list(df = synth, reports = list()))
  }
  root <- .resolve_seed(seed)
  if (.is_key(root)) {
    root <- .sub_key(root, "coords")
  }
  reports <- vector("list", n)
  for (i in seq_len(n)) {
    s <- specs[[i]]
    grp <- NULL
    if (is.character(s$by)) {
      if (is.null(original)) {
        cli::cli_abort(
          "Internal: coordinate grouping needs the original table."
        )
      }
      grp <- .site_key(unname(as.list(.cols(original, s$by))))
    }
    res <- .jitter_coords_impl(
      synth, lat_col = s$lat, lon_col = s$lon,
      by = if (isFALSE(s$by)) FALSE else NULL,
      method = s$method, min_km = s$min_km, max_km = s$max_km,
      sd_km = s$sd_km, on_land = s$on_land, seed = root,
      .group = grp
    )
    synth <- res$df
    reports[[i]] <- c(
      list(lat = s$lat, lon = s$lon, method = s$method,
           min_km = s$min_km, max_km = s$max_km, sd_km = s$sd_km,
           by = if (is.null(s$by)) NA_character_ else as.character(s$by)),
      res$report
    )
  }
  list(df = synth, reports = reports)
}

# One human-readable line per coordinate pair, recorded on the recipe so the
# site grouping a clone was built under is visible without re-running mask().
.coord_report_line <- function(rep) {
  grouped <- switch(rep$grouping,
    coordinate = "grouped by identical input coordinate",
    column     = paste0("grouped by ", paste(rep$by, collapse = " + ")),
    row        = "ungrouped (one displacement per row)"
  )
  extra <- character()
  if (length(rep$consolidated)) {
    extra <- c(extra, cli::pluralize(
      "{length(rep$consolidated)} site{?s} consolidated to a centroid"
    ))
  }
  if (rep$unplaced > 0L) {
    extra <- c(extra, cli::pluralize(
      "{rep$unplaced} site{?s} unplaceable on land, set to NA"
    ))
  }
  sprintf(
    "coords %s/%s: %s, %s%s.",
    rep$lat, rep$lon, grouped, .sites_over_rows(rep),
    if (length(extra)) paste0("; ", paste(extra, collapse = "; ")) else ""
  )
}

# The same account, phrased for the recipe print method.
.coord_print_line <- function(rep) {
  grouped <- switch(rep$grouping,
    coordinate = "one site per distinct input coordinate",
    column     = paste0("sites from ", paste(rep$by, collapse = " + ")),
    row        = "UNGROUPED: one displacement per row"
  )
  extra <- character()
  if (length(rep$consolidated)) {
    extra <- c(extra, sprintf(
      "%d consolidated", length(rep$consolidated)
    ))
  }
  if (rep$unplaced > 0L) {
    extra <- c(extra, sprintf("%d unplaceable, set to NA", rep$unplaced))
  }
  sprintf(
    "%s / %s: %s jitter %s, %s, %s%s",
    rep$lat, rep$lon, rep$method,
    if (identical(rep$method, "donut")) {
      sprintf("%g-%g km", rep$min_km, rep$max_km)
    } else {
      sprintf("sd %g km", rep$sd_km)
    },
    grouped, .sites_over_rows(rep),
    if (length(extra)) paste0(" (", paste(extra, collapse = "; "), ")") else ""
  )
}

.sites_over_rows <- function(rep) {
  cli::pluralize("{rep$n_sites} site{?s} over {rep$n_rows} row{?s}")
}
