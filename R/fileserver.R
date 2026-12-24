# Build just the part of the GMD catalog needed for this request. Keep the
# original spelling of paths, including on case-sensitive file systems.
drive_inventory <- function(country, server, year = NULL, ...) {
  root <- getOption("dlw.fileserver_root", Sys.getenv("DLW_FILESERVER_ROOT"))
  if (!nzchar(root)) {
    cli::cli_abort(c(
      "Set {.option dlw.fileserver_root} or {.envvar DLW_FILESERVER_ROOT}",
      "i" = "Use the GMD folder containing the country folders."
    ))
  }
  if (!dir.exists(root) || file.access(root, 4) != 0) {
    cli::cli_abort("Cannot reach the GMD drive. Check the connection and folder.")
  }
  if (toupper(select_server(server)) != "GMD") {
    cli::cli_abort("The drive option reads GMD surveys only.")
  }

  countries <- list.files(root, full.names = TRUE)
  countries <- countries[toupper(basename(countries)) %in% toupper(country)]
  surveys <- list.files(countries, full.names = TRUE)
  if (!is.null(year)) {
    survey_year <- sub("^[^_]+_([0-9]{4}).*$", "\\1", basename(surveys))
    surveys <- surveys[survey_year %in% year]
  }
  versions <- list.files(surveys, "_GMD$", full.names = TRUE, ignore.case = TRUE)
  data <- list.files(versions, "^Data$", full.names = TRUE, ignore.case = TRUE)
  folders <- list.files(data, "^Harmonized$", full.names = TRUE, ignore.case = TRUE)
  files <- list.files(folders, "[.]dta$", full.names = TRUE, ignore.case = TRUE)

  # Only harmonized modules belonging to their version folder are candidates.
  filenames <- toupper(basename(files))
  ids <- toupper(basename(dirname(dirname(dirname(files)))))
  keep <- grepl(harmonized_pattern, filenames)
  files <- files[keep & sub("_[^_]+$", "", filenames) == ids]
  if (!length(files)) {
    cli::cli_abort("No GMD survey files found on the drive for {.val {country}}.")
  }

  ctl <- data.table(FileName = toupper(basename(files)), FilePath = files)
  add_gmd_vars(ctl)
  ctl[, FileName := basename(FilePath)]
  ctl$Country <- ctl$Country_code
  ctl$Year <- as.integer(ctl$Survey_year)
  ctl$Survey <- ctl$Survey_acronym
  ctl$ServerAlias <- "GMD"
  ctl$Ext <- "dta"
  filter_inventory(ctl, country, list(year = year, ...))
}

drive_file <- function(country_code, filename, server, dots) {
  if (is.null(dots$year)) {
    cli::cli_abort("{.arg year} is required to read a file from the drive.")
  }
  ctl <- drive_inventory(
    country = country_code, server = server, year = dots$year,
    fileName = filename, survey = dots[["survey"]], module = dots$module,
    collection = dots$collection, vermast = dots$vermast, veralt = dots$veralt
  )
  if (!is.null(dots$para1)) {
    version <- paste(ctl$Vermast, "M", ctl$Veralt, "A", sep = "_")
    ctl <- ctl[grepl(toupper(dots$para1), version, fixed = TRUE)]
  }
  if (nrow(ctl) != 1L) {
    cli::cli_abort(c(
      "Expected one matching file on the GMD drive for {.file {filename}}.",
      "i" = "Found {nrow(ctl)}."
    ))
  }
  ctl$FilePath[[1]]
}
