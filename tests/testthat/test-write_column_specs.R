# Helpers ---------------------------------------------------------------------

# Source a generated spec file into a fresh environment and return it.
load_spec <- function(path) {
  env <- new.env(parent = globalenv())
  sys.source(path, envir = env)
  env
}

write_quiet <- function(...) suppressMessages(write_column_specs(...))

# Data-frame input ------------------------------------------------------------

test_that("data frame input writes a parseable file and returns its path", {
  dir <- withr::local_tempdir()
  patients <- data.frame(`Patient Age` = 1:3, Sex = c("F", "M", "F"),
                         check.names = FALSE)

  path <- write_quiet(patients, dir = dir)

  expect_equal(path, fs::path(dir, "patients_column_specs.R"))
  expect_true(file.exists(path))
  expect_no_error(parse(path))
})

test_that("data_name is inferred from the variable name", {
  # Regression: the original used deparse(substitute(.data)), always giving ".data"
  dir <- withr::local_tempdir()
  my_runs <- data.frame(a = 1)

  write_quiet(my_runs, dir = dir)

  env <- load_spec(file.path(dir, "my_runs_column_specs.R"))
  expect_true(exists("get_my_runs_columns", envir = env))
  expect_true(exists("read_my_runs", envir = env))
})

test_that("inline data frame expressions require data_name", {
  dir <- withr::local_tempdir()
  expect_error(
    write_quiet(data.frame(a = 1), dir = dir),
    "data_name"
  )
  expect_no_error(write_quiet(data.frame(a = 1), data_name = "x", dir = dir))
})

test_that("janitor_clean applies to data frames", {
  dir <- withr::local_tempdir()
  df <- data.frame(`Patient Age` = 1, `Unit ID` = "M1", check.names = FALSE)

  path <- write_quiet(df, dir = dir)

  expect_equal(load_spec(path)$get_df_columns(), c("patient_age", "unit_id"))
})

test_that("janitor_clean = FALSE keeps raw names, including non-syntactic ones", {
  dir <- withr::local_tempdir()
  df <- data.frame(`Patient Age` = 1, `say "hi"\\` = 2, check.names = FALSE)

  path <- write_quiet(df, janitor_clean = FALSE, dir = dir)

  expect_equal(load_spec(path)$get_df_columns(), names(df))
})

# CSV input -------------------------------------------------------------------

test_that("CSV input names functions after the file, cleaned to snake_case", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "Call Volume 2026.csv")
  readr::write_csv(data.frame(`Call ID` = 1:2, check.names = FALSE), csv)

  path <- write_quiet(csv, dir = dir)

  expect_equal(basename(path), "call_volume_2026_column_specs.R")
  env <- load_spec(path)
  expect_equal(env$get_call_volume_2026_columns(), "call_id")
})

test_that("explicit data_name overrides the inferred name and is cleaned", {
  dir <- withr::local_tempdir()
  df <- data.frame(a = 1)

  path <- write_quiet(df, data_name = "Run Reports", dir = dir)

  expect_equal(basename(path), "run_reports_column_specs.R")
  suppressMessages(expect_message(
    write_column_specs(df, data_name = "Run Reports", dir = dir, overwrite = TRUE),
    "run_reports"
  ))
})

test_that("file extension check is case-insensitive", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "upper.CSV")
  readr::write_csv(data.frame(a = 1), csv)

  expect_no_error(write_quiet(csv, dir = dir))
})

# Generated content -----------------------------------------------------------

test_that("spec comments record type and raw header, never data values", {
  dir <- withr::local_tempdir()
  df <- data.frame(
    `Incident Date` = as.Date("2026-01-01"),
    pt_name = "SECRET_VALUE",
    age = 42L,
    check.names = FALSE
  )

  path <- write_quiet(df, dir = dir)
  txt <- readLines(path)

  expect_true(any(grepl('"incident_date",.*# date  raw: "Incident Date"', txt)))
  expect_true(any(grepl('"pt_name",.*# chr$', txt)))
  expect_true(any(grepl('"age" .*# int$', txt)))
  expect_false(any(grepl("SECRET_VALUE", txt)))
  expect_false(any(grepl("42", txt)))
})

test_that("generated file documents both functions and the ... argument", {
  dir <- withr::local_tempdir()
  path <- write_quiet(data.frame(a = 1), data_name = "d", dir = dir)
  txt <- readLines(path)

  expect_true(any(grepl("^#' @export", txt)))
  expect_true(any(grepl("^read_d <- function\\(file, \\.\\.\\.\\)", txt)))
  expect_true(any(grepl("^#' @param \\.\\.\\.", txt)))
})

# Generated reader ------------------------------------------------------------

test_that("generated reader round-trips a raw CSV to spec names", {
  dir <- withr::local_tempdir()
  raw <- data.frame(`Call ID` = 1:3, `Unit #` = c("M1", "M2", "E3"),
                    check.names = FALSE)
  csv <- file.path(dir, "calls.csv")
  readr::write_csv(raw, csv)

  env <- load_spec(write_quiet(csv, dir = dir))
  out <- env$read_calls(csv, show_col_types = FALSE)

  expect_equal(names(out), c("call_id", "unit_number"))
  expect_equal(out$call_id, c(1, 2, 3))
  expect_equal(out$unit_number, c("M1", "M2", "E3"))
})

test_that("generated reader forwards ... to read_csv", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "calls.csv")
  readr::write_csv(data.frame(a = 1:5), csv)

  env <- load_spec(write_quiet(csv, dir = dir))

  expect_equal(nrow(env$read_calls(csv, n_max = 2, show_col_types = FALSE)), 2)
})

test_that("generated reader aborts when the column count changes", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "calls.csv")
  readr::write_csv(data.frame(a = 1, b = 2), csv)
  env <- load_spec(write_quiet(csv, dir = dir))

  readr::write_csv(data.frame(a = 1, b = 2, c = 3), csv)

  expect_error(env$read_calls(csv), "3 columns but the spec defines 2")
})

# Input validation & overwrite ------------------------------------------------

test_that("invalid sources abort with informative errors", {
  dir <- withr::local_tempdir()
  txt <- file.path(dir, "notes.txt")
  writeLines("a,b", txt)

  expect_error(write_quiet(file.path(dir, "nope.csv"), dir = dir), "does not exist")
  expect_error(write_quiet(txt, dir = dir), "csv")
  expect_error(write_quiet(42, dir = dir), "data frame or the path")
  expect_error(write_quiet(data.frame(), data_name = "e", dir = dir), "no columns")
})

test_that("existing files are not overwritten unless overwrite = TRUE", {
  dir <- withr::local_tempdir()
  df <- data.frame(a = 1)
  write_quiet(df, dir = dir)

  df <- data.frame(a = 1, b = 2)
  expect_error(write_quiet(df, dir = dir), "already exists")

  path <- write_quiet(df, dir = dir, overwrite = TRUE)
  expect_equal(load_spec(path)$get_df_columns(), c("a", "b"))
})

test_that("dir is created if missing", {
  dir <- file.path(withr::local_tempdir(), "nested", "R")
  path <- write_quiet(data.frame(a = 1), data_name = "x", dir = dir)
  expect_true(file.exists(path))
})
