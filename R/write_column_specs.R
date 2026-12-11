#' Write a column-name spec file for a dataset
#'
#' A development helper that records a dataset's column layout as plain R code,
#' so the layout can be read (by you, collaborators, or an AI coding assistant)
#' without opening the underlying data, which is often too large, sensitive,
#' or access-restricted to share.
#'
#' Given a data frame or a CSV file, `write_column_specs()` writes
#' `<dir>/<data_name>_column_specs.R` containing two roxygen-documented
#' functions:
#'
#' * `get_<data_name>_columns()` returns the planned column names, in file
#'   order. Each name carries an inline comment giving the column's type (as
#'   [pillar::type_sum()] abbreviates it, e.g. `chr`, `dbl`, `date`) and, when
#'   `janitor_clean = TRUE` changed it, the original raw header.
#' * `read_<data_name>(file, ...)` reads a CSV with the same layout and renames
#'   its columns to the spec. It aborts if the file's column count differs from
#'   the spec.
#'
#' Only column **names and types** are written, never data values, so the spec
#' file is safe to commit even when the source data contains PHI.
#'
#' @section Positional renaming:
#' `read_<data_name>()` assigns names **by position** (`col_names = spec,
#' skip = 1`). That is what lets cleaned names be applied to raw headers, but
#' a file whose columns are reordered while the count stays the same will be
#' silently mislabelled. Regenerate the spec whenever the source layout changes,
#' or use [use_defined_columns()] for name-pattern-based matching.
#'
#' @param source A data frame, or the path to a `.csv` file.
#' @param data_name Base name used for the generated functions and file. If
#'   `NULL` (the default), it comes from the file name (for a CSV) or the
#'   variable name (for a data frame). Always normalized to snake_case with
#'   [janitor::make_clean_names()].
#' @param janitor_clean If `TRUE` (the default), column names are cleaned with
#'   [janitor::make_clean_names()]. Applies to both CSV and data-frame input.
#' @param dir Directory to write the spec file into. Created if needed.
#'   Defaults to `"R"` so the functions load with `devtools::load_all()`.
#' @param overwrite If `FALSE` (the default), refuses to replace an existing
#'   spec file.
#'
#' @returns The path of the written file, invisibly.
#' @md
#' @export
#'
#' @examples
#' tmp <- tempfile()
#' patients <- data.frame(`Patient Age` = 30:32, Sex = c("F", "M", "F"),
#'                        check.names = FALSE)
#' path <- write_column_specs(patients, dir = tmp)
#' cat(readLines(path), sep = "\n")
write_column_specs <- function(source,
                               data_name = NULL,
                               janitor_clean = TRUE,
                               dir = "R",
                               overwrite = FALSE) {
  # Capture the caller's expression before `source` is evaluated.
  source_expr <- substitute(source)

  # ---- Load source -----------------------------------------------------------
  if (is.data.frame(source)) {
    data <- source
    default_name <- if (is.symbol(source_expr)) as.character(source_expr)
    origin <- if (is.null(default_name)) "a data frame" else paste0("`", default_name, "`")
  } else if (is.character(source) && length(source) == 1) {
    if (!fs::file_exists(source)) {
      cli::cli_abort("File {.path {source}} does not exist.")
    }
    if (tolower(fs::path_ext(source)) != "csv") {
      cli::cli_abort("{.arg source} must be a {.file .csv} file, not {.path {source}}.")
    }
    cli::cli_alert_info("Reading {.path {source}}.")
    data <- readr::read_csv(source, show_col_types = FALSE, progress = FALSE)
    default_name <- fs::path_ext_remove(fs::path_file(source))
    origin <- paste0("`", fs::path_file(source), "`")
  } else {
    cli::cli_abort(
      "{.arg source} must be a data frame or the path to a CSV file, not {.obj_type_friendly {source}}."
    )
  }

  if (ncol(data) == 0) {
    cli::cli_abort("{.arg source} has no columns.")
  }

  # ---- Resolve names ---------------------------------------------------------
  if (is.null(data_name)) data_name <- default_name
  if (is.null(data_name)) {
    cli::cli_abort(c(
      "Can't infer a name from an inline expression.",
      i = "Supply {.arg data_name}."
    ))
  }
  clean_name <- janitor::make_clean_names(data_name)
  if (!identical(clean_name, data_name)) {
    cli::cli_alert_info("Using {.val {clean_name}} as the name (cleaned from {.val {data_name}}).")
  }

  raw_cols <- names(data)
  spec_cols <- if (janitor_clean) janitor::make_clean_names(raw_cols) else raw_cols
  col_types <- vapply(data, pillar::type_sum, character(1), USE.NAMES = FALSE)

  get_fn <- paste0("get_", clean_name, "_columns")
  read_fn <- paste0("read_", clean_name)
  path <- fs::path(dir, paste0(clean_name, "_column_specs.R"))

  if (fs::file_exists(path) && !overwrite) {
    cli::cli_abort(c(
      "{.path {path}} already exists.",
      i = "Set {.code overwrite = TRUE} to replace it."
    ))
  }

  # ---- Build and write -------------------------------------------------------
  code <- column_spec_code(
    spec_cols, raw_cols, col_types,
    data_name = clean_name, get_fn = get_fn, read_fn = read_fn, origin = origin
  )

  fs::dir_create(dir)
  writeLines(code, path)

  cli::cli_alert_success(
    "Wrote {.fn {get_fn}} and {.fn {read_fn}} ({length(spec_cols)} column{?s}) to {.path {path}}."
  )
  invisible(path)
}

# Render the spec file's source code as a character vector of lines.
column_spec_code <- function(spec_cols, raw_cols, col_types,
                             data_name, get_fn, read_fn, origin) {
  n <- length(spec_cols)
  q <- function(x) encodeString(x, quote = "\"")

  entries <- paste0(q(spec_cols), c(rep(",", n - 1), ""))
  notes <- ifelse(
    spec_cols == raw_cols,
    col_types,
    paste0(col_types, "  raw: ", q(raw_cols))
  )
  vector_lines <- paste0("    ", format(entries), "  # ", notes)

  c(
    paste0("# Generated by samuelr::write_column_specs() on ", Sys.Date(), " from ", origin, "."),
    "# Regenerate instead of editing by hand.",
    "",
    paste0("#' Column names for the ", data_name, " data"),
    "#'",
    paste0("#' Planned column-name spec for `", data_name, "`, in file order."),
    "#' Inline comments give each column's type and, where cleaned, its raw header.",
    "#'",
    "#' @returns Character vector of column names.",
    "#' @export",
    paste0(get_fn, " <- function() {"),
    "  c(",
    vector_lines,
    "  )",
    "}",
    "",
    paste0("#' Read ", data_name, " data using the defined column names"),
    "#'",
    paste0("#' Columns are renamed by position to [", get_fn, "()]."),
    "#'",
    "#' @param file Path to the CSV file.",
    "#' @param ... Additional arguments passed on to [readr::read_csv()].",
    paste0("#' @returns A tibble with columns named by [", get_fn, "()]."),
    "#' @export",
    paste0(read_fn, " <- function(file, ...) {"),
    paste0("  cols <- ", get_fn, "()"),
    "  header <- names(readr::read_csv(file, n_max = 0, show_col_types = FALSE))",
    "  if (length(header) != length(cols)) {",
    "    cli::cli_abort(",
    "      \"{.path {file}} has {length(header)} columns but the spec defines {length(cols)}.\"",
    "    )",
    "  }",
    "  readr::read_csv(file, col_names = cols, skip = 1, ...)",
    "}"
  )
}
