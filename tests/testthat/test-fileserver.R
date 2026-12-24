# Each version has a distinct value, independent of the directory order.
drive_example <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  withr::local_options(
    list(dlw.fileserver_root = root, dlw.verbose = FALSE),
    .local_envir = env
  )
  local_mocked_bindings(
    build_request = function(...) stop("Unexpected API request"),
    get_wrk_board = function(...) stop("Unexpected pin access"),
    .env = env
  )
  write_survey <- function(year, version, module, value) {
    survey <- paste("Xyz", year, "Example", sep = "_")
    id <- paste(survey, version, "GMD", sep = "_")
    folder <- file.path(root, "xyz", survey, id, "Data", "Harmonized")
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    file <- file.path(folder, paste0(id, "_", module, ".dta"))
    haven::write_dta(data.frame(x = value), file)
    file
  }
  write_survey(2020, "V01_M_V09_A", "GPWG", 19)
  write_survey(2020, "V02_M_v01_A", "GPWG", 21)
  write_survey(2020, "V02_M_v02_A", "ALL", 99)
  write_survey(2021, "V01_M_V01_A", "GPWG", 11)
  write_survey(2020, "V02_M_v02_A", "GPWG", 22)
}

test_that("drive reads use GMD selection without the API or pins", {
  file <- drive_example()
  before <- list.files(getOption("dlw.fileserver_root"), recursive = TRUE)
  latest <- dlw_get_gmd("XYZ", 2020, "gpwg", fileserver = TRUE)
  expect_s3_class(latest, "data.table")
  expect_identical(latest$x, haven::read_dta(file)$x)
  expect_equal(latest$x[[1]], 22)
  withr::local_options(dlw.fileserver = TRUE)
  exact <- dlw_get_gmd(
    "xyz", 2020, "GPWG", survey = "example", vermast = "v01",
    veralt = "V09", local = FALSE, local_overwrite = TRUE
  )
  expect_equal(exact$x[[1]], 19)
  newest <- dlw_get_gmd("xyz", module = "GPWG", latest_year = TRUE)
  expect_equal(newest$x[[1]], 11)
  by_name <- dlw_get_gmd("xyz", filename = toupper(basename(file)))
  expect_identical(by_name$x, latest$x)
  calls <- dlw_get_gmd("XYZ", 2020, "GPWG", latest_version = FALSE)
  expect_s3_class(calls, "dlw_call_list")
  expect_length(calls, 3L)
  expect_equal(length(dlw_get_gmd("XYZ", 2020, "GPWG", vermast = "V02")), 2L)
  withr::local_options(dlw.fileserver = FALSE)
  expect_equal(sort(vapply(calls, function(call) eval(call)$x, numeric(1))),
               c(19, 21, 22))
  expect_identical(list.files(getOption("dlw.fileserver_root"), recursive = TRUE),
                   before)
})

test_that("an exact drive request returns the table or the original bytes", {
  file <- drive_example()
  name <- tolower(basename(file))
  root <- getOption("dlw.fileserver_root")
  withr::local_envvar(DLW_FILESERVER_ROOT = root)
  withr::local_options(dlw.fileserver_root = NULL, dlw.fileserver = TRUE)
  from_drive <- dlw_get_data("XYZ", name, year = 2020)
  expect_identical(from_drive$x, haven::read_dta(file)$x)
  bytes <- dlw_download_file("XYZ", name, year = 2020)
  expect_identical(as.vector(bytes), readBin(file, "raw", file.size(file)))
  expect_identical(attr(bytes, "filename"), basename(file))
  expect_identical(attr(bytes, "status"), 200L)
  expect_error(dlw_get_data("XYZ", name, year = 2020, vermast = "V01"),
               "drive")
  expect_error(dlw_download_file("XYZ", name, year = 2020, path = root),
               "path")
})

test_that("missing settings, folders and files never switch to the API", {
  file <- drive_example()
  withr::local_envvar(DLW_FILESERVER_ROOT = "")
  withr::local_options(dlw.fileserver = TRUE, dlw.fileserver_root = NULL)
  expect_error(dlw_get_gmd("XYZ", 2020), "dlw.fileserver_root")
  withr::local_options(dlw.fileserver_root = tempfile())
  expect_error(dlw_get_gmd("XYZ", 2020), "reach")
  withr::local_options(dlw.fileserver_root = dirname(file))
  expect_error(dlw_get_gmd("XYZ", 2020), "drive")
  expect_error(dlw_get_data("XYZ", basename(file), year = 2020), "drive")
  expect_error(dlw_download_file("XYZ", basename(file), year = 2020), "drive")
})

test_that("the API is the default and an explicit choice wins", {
  local_mocked_bindings(
    dlw_server_inventory = function(...) stop("Online catalog selected")
  )
  withr::local_options(dlw.fileserver = NULL)
  expect_error(dlw_get_gmd("XYZ", 2020), "Online catalog selected")
  withr::local_options(dlw.fileserver = TRUE)
  expect_error(dlw_get_gmd("XYZ", 2020, fileserver = FALSE),
               "Online catalog selected")
  expect_error(dlw_get_gmd_support(), "require the API")
})
