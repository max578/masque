#' Write a masked set to disk, mirroring the input format
#'
#' Writes the synthetic tables of a [mask_set()] result to disk. The
#' output format mirrors the request: a `.xlsx` path produces one
#' workbook with one sheet per table; a folder path produces one `.csv`
#' per table. The private recipe bundle is **never** written by this
#' function - persist it separately with [save_recipe()] and protect it
#' at the same security class as the original data.
#'
#' In collaborate mode the mask-time audit gates the write: unresolved
#' HIGH leakage findings refuse the write (nothing is written) until the
#' flagged columns are dropped or given an action that clears the finding, which
#' the message names - or the refusal is
#' explicitly overridden with `allow_high = TRUE`, which raises a
#' `masque_high_override` warning so the exception stays visible.
#'
#' @param m A `masque_set` object from [mask_set()].
#' @param path Output location. A path ending in `.xlsx` writes a
#'   workbook (needs the Suggested `writexl` package); any other path is
#'   treated as a folder, created if necessary, and receives one
#'   `<table>.csv` per table.
#' @param overwrite Logical. When `FALSE` (default), writing over an
#'   existing workbook, or into a folder that holds CSV files, errors. `TRUE`
#'   replaces the workbook, or the files of the same name. Other CSV files in
#'   the folder are never deleted. A `masque_files_left` warning names them, so
#'   that an original table or an older clone is not shared by mistake.
#' @param allow_high Logical (default `FALSE`). Override the HIGH-leakage
#'   write refusal after your own review; the override is raised as a
#'   `masque_high_override` warning. It is not recorded on the recipe, so
#'   keep your own note of it.
#'
#' @return `path`, invisibly.
#'
#' @examples
#' sites <- c("A", "B", "C", "D", "E", "F")
#' tables <- list(
#'   plots = data.frame(site = rep(sites, 2), yield = c(3.1, 4.2, 3.8, 4.0,
#'     3.5, 4.4, 3.3, 4.1, 3.9, 3.6, 4.3, 3.7)),
#'   sites = data.frame(site = sites, rain = c(420, 560, 480, 510, 450, 530))
#' )
#' m <- mask_set(tables, seed = 1, quiet = TRUE)
#' dir <- file.path(tempdir(), "masked_set")
#' write_set(m, dir)
#' list.files(dir)
#'
#' @seealso [mask_set()], [read_set()], [save_recipe()].
#' @export
write_set <- function(m, path, overwrite = FALSE, allow_high = FALSE) {
  if (!S7::S7_inherits(m, masque_set)) {
    cli::cli_abort(
      "`m` must be a {.cls masque_set} object; got {.cls {class(m)[1]}}."
    )
  }
  if (!is.character(path) || length(path) != 1L || !nzchar(path)) {
    cli::cli_abort("`path` must be a single non-empty string.")
  }
  .gate_release(
    m, allow_high,
    "the override is only in that warning, so keep your own record"
  )
  .write_set_dispatch(m@synthetic, path, overwrite)
  invisible(path)
}

# Format dispatch shared with the guided writer (which runs its own
# gate before calling this).
.write_set_dispatch <- function(tables, path, overwrite) {
  if (grepl("\\.xlsx$", path, ignore.case = TRUE)) {
    .write_set_excel(tables, path, overwrite)
  } else {
    .write_set_folder(tables, path, overwrite)
  }
}

.write_set_excel <- function(tables, path, overwrite) {
  if (!requireNamespace("writexl", quietly = TRUE)) {
    cli::cli_abort(c(
      "Writing {.file {path}} needs {.pkg writexl}.",
      i = "Install it, or write to a folder of CSVs instead."
    ))
  }
  if (file.exists(path) && !overwrite) {
    cli::cli_abort(c(
      "{.file {path}} already exists.",
      i = "Pass {.code overwrite = TRUE} to replace it."
    ))
  }
  writexl::write_xlsx(tables, path = path)
}

.write_set_folder <- function(tables, dir, overwrite) {
  existing <- character()
  if (dir.exists(dir)) {
    existing <- list.files(dir, pattern = "\\.csv$", ignore.case = TRUE)
    if (length(existing) && !overwrite) {
      cli::cli_abort(c(
        "{.file {dir}} already contains {length(existing)} CSV file{?s}.",
        i = paste0(
          "Pass {.code overwrite = TRUE} to replace files of the same name. ",
          "Other files in the folder stay."
        )
      ))
    }
  } else {
    dir.create(dir, recursive = TRUE)
  }
  for (nm in names(tables)) {
    file <- file.path(dir, paste0(nm, ".csv"))
    data.table::fwrite(tables[[nm]], file)
  }
  written <- paste0(names(tables), ".csv")
  # Where the file system ignores case, x.csv replaces x.CSV under its old name.
  renamed <- tolower(setdiff(written, list.files(dir)))
  left <- setdiff(existing[!tolower(existing) %in% renamed], written)
  if (length(left)) {
    cli::cli_warn(c(
      paste0(
        "{.file {dir}} also holds {length(left)} CSV file{?s} that this set ",
        "did not write: {.val {left}}."
      ),
      i = "Check {cli::qty(length(left))}{?it/them} before you share the folder."
    ), class = "masque_files_left")
  }
}
