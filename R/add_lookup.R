#' Add a lookup description to a dataset and replace a code column
#'
#' Reads a lookup file, joins it to `dat` by `column_name`, and replaces the
#' values in `column_name` with the lookup description.
#'
#' @param dat A data frame/tibble containing the code column to be looked up.
#' @param column_name A single string. Name of the code column in `dat`.
#' @param lookup_filename A single string. Filename of the lookup file.
#' @param lookup_filepath A single string. Directory path containing the lookup file.
#' @param lookup_desc_col A single string. Column in the lookup file containing descriptions.
#'
#' @return `dat` with `column_name` replaced by description text.
#' @export
#'
#' @examples
#' # Not run: requires user-supplied lookup file
#' # add_lookup(dat, "prodcode", "prodcode_lookup.tsv", lookup_filepath = "path/to/lookups/")
add_lookup <- function(dat,
                       column_name,
                       lookup_filename,
                       lookup_filepath,
                       lookup_desc_col = "Description") {
  # Basic input checks
  if (!is.data.frame(dat)) {
    stop("`dat` must be a data.frame or tibble.", call. = FALSE)
  }
  if (!is.character(column_name) || length(column_name) != 1) {
    stop("`column_name` must be a single string.", call. = FALSE)
  }
  if (!column_name %in% names(dat)) {
    stop("`column_name` not found in `dat`: ", column_name, call. = FALSE)
  }
  if (!is.character(lookup_filename) || length(lookup_filename) != 1) {
    stop("`lookup_filename` must be a single string.", call. = FALSE)
  }
  if (!is.character(lookup_filepath) || length(lookup_filepath) != 1) {
    stop("`lookup_filepath` must be a single string.", call. = FALSE)
  }

  lookup_path <- file.path(lookup_filepath, lookup_filename)
  if (!file.exists(lookup_path)) {
    stop("Lookup file not found: ", lookup_path, call. = FALSE)
  }

  # Read lookup (TSV assumed)
  lkup <- readr::read_tsv(lookup_path, show_col_types = FALSE)

  if (ncol(lkup) < 2) {
    stop("Lookup file must have at least two columns: code + description.", call. = FALSE)
  }

  # Ensure first column matches the code column name in `dat`
  names(lkup)[1] <- column_name

  if (!lookup_desc_col %in% names(lkup)) {
    stop("`lookup_desc_col` not found in lookup file: ", lookup_desc_col, call. = FALSE)
  }

  # Join
  out <- dplyr::left_join(dat, lkup, by = column_name)

  # Replace the code column with description text
  # (uses a temporary column name to avoid clashes)
  tmp_desc <- ".lookup_desc_tmp"
  out <- dplyr::mutate(out, !!tmp_desc := .data[[lookup_desc_col]])

  # Drop original code + original desc column (if present), then rename tmp into column_name
  out <- out |>
    dplyr::select(-dplyr::all_of(column_name)) |>
    dplyr::relocate(dplyr::all_of(tmp_desc), .after = dplyr::everything()) # moved later; we'll reposition next

  # Place the new column where the original was:
  # find original position in input, then relocate accordingly
  original_pos <- match(column_name, names(dat))
  if (original_pos == 1) {
    out <- dplyr::relocate(out, dplyr::all_of(tmp_desc), .before = 1)
  } else {
    out <- dplyr::relocate(out, dplyr::all_of(tmp_desc), .after = original_pos - 1)
  }

  # Optionally drop the lookup description column if it was joined in
  # (keep if you want other lookup columns; here we mimic your behavior)
  out <- out |>
    dplyr::select(-dplyr::any_of(lookup_desc_col)) |>
    dplyr::rename(!!column_name := dplyr::all_of(tmp_desc))

  out
}
