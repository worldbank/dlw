
#' Get GMD data.
#'
#' Find a survey in the online catalog or on the GMD drive. Both use the
#' same selection rules. If several files match, the returned calls keep
#' the selected source even if the session option changes.
#'
#' @inheritParams dlw_get_data
#'
#' @inheritParams dlw_country_catalog
#' @param year numeric: four digit year
#' @param module character: module of GMD collection (e.g., ALL, GPWG, L)
#' @param survey character: survey acronym
#' @param filename character: File name
#' @param vermast  character: Version of the master data in the form "vXX" where
#'   X is a number of two digits like "01" or "02".
#' @param veralt character: Version of the alternative  data in the form "vXX"
#'   where X is a number of two digits like "01" or "02".
#' @param latest_version logical: If TRUE and  `vermast` and `veralt` are NULL,
#'   it will use the most recent version of the data for a particular year.
#' @param  latest_year logical: If `TRUE` and  `year` is NULL, it retrieves the
#'   most recent year. Otherwise, it will return the calls for all the years
#'   available. This is the default.
#' @inheritDotParams dlw_get_data local local_dir local_overwrite
#' @family GMD utilities
#'
#' @returns If the call is unique, it will return the data. If not, it will
#'   return the posibilities for the user to choose.
#' @export
#'
#' @examples
#' \dontrun{
#'   dlw_get_gmd("PRY", 2010, "GPWG") # latest version of 2010
#'   dlw_get_gmd("PRY", module = "GPWG", latest_year = TRUE)
#'   dlw_get_gmd("PRY", 2010, "GPWG", fileserver = TRUE)
#' }
dlw_get_gmd <- function(country_code,
                        year           = NULL,
                        module         = NULL,
                        survey         = NULL,
                        filename       = NULL,
                        vermast        = NULL,
                        veralt         = NULL,
                        latest_version = TRUE,
                        latest_year    = FALSE,
                        verbose        =  getOption("dlw.verbose"),
                        ...,
                        fileserver = getOption("dlw.fileserver", FALSE)) {

  # Automatically convert all character arguments to upper case
  arg_names <- sys.function() |>
    formals() |>
    names() |>
    setdiff("...")
  arg_vals <- mget(arg_names, envir = environment(), ifnotfound = list(NULL))
  for (arg in arg_names) {
    val <- arg_vals[[arg]]
    if (!is.null(val) && is.character(val)) assign(arg, toupper(val), envir = environment())
  }

  ctl_args <- list(
    country = country_code,
    server = "GMD",
    year = year,
    module = module,
    survey = survey,
    fileName = filename,
    vermast = vermast,
    veralt = veralt
  )
  inventory <- if (fileserver) drive_inventory else dlw_server_inventory
  ctl <- do.call(inventory, ctl_args)
  # the catalog lists all file types (e.g., programs, zip), but only dta is data
  ctl <- ctl[tolower(Ext) == "dta"]

  if (nrow(ctl) == 0) {
    if (fileserver) {
      cli::cli_abort("No matching survey, module or version on the GMD drive.")
    }
    arg_str <- paste(
      sapply(names(ctl_args), \(nm) paste0(nm, "=", deparse(ctl_args[[nm]]))),
      collapse = ", "
    )
    cli::cli_abort(
      c(
        "Requested data is not available in the catalog.",
        paste0("Arguments: ", arg_str)
      )
    )
  }

  if (latest_year == TRUE && is.null(year)) {
    ctl <- ctl[Year == max(Year, na.rm = TRUE)]
  }

  if (is.null(vermast) & is.null(veralt) & latest_version == TRUE) {
    ctl <- ctl[ ,
                #  for each year, the row(s) with the maximum Vermast.
                .SD[Vermast == max(Vermast)],
                by = Year
                ][,
                  #It should return only one row per year (even if there are ties)
                  .SD[Veralt == max(Veralt, na.rm = TRUE)],
                  by = Year]
  }

  # A unique drive match already has its path. Read it without a second scan.
  if (fileserver && nrow(ctl) == 1L) {
    return(setDT(read_table(ctl$FilePath[[1]], "dta", ctl$FileName[[1]])))
  }

  calls <- gmd_calls(ctl = ctl,
                     country_code = country_code,
                     fileserver = fileserver,
                     ...)

  if (length(calls) > 1) {
    if (verbose) {
      cli::cli_alert("your arguments do not uniquely identify a dataset.
                     You need execute one of the following:")
      print(calls)

    }
    return(invisible(calls))
  }
  eval_gmd_call(calls, verbose)
}



#' get data calls when more than one option.
#'
#' @param ctl data.table from [dlw_server_inventory]
#' @param country_code ISO3
#' @family GMD utilities
#'
#' @returns list of possible calls
#' @keywords internal
gmd_calls <- function(ctl,
                      country_code,
                      ...) {
  # For each row in ctl, build a call to dlw_get_data with the right parameters
  calls <- vector("list", nrow(ctl))
  dots <- list(...)
  for (i in seq_len(nrow(ctl))) {

    l <- c(list(country_code = country_code,
                year = ctl$Year[i],
                server = ctl$ServerAlias[i],
                survey = ctl$Survey[i],
                module = ctl$Module[i],
                filename = ctl$FileName[i],
                collection = ctl$Collection[i]),
           dots)

    calls[[i]] <- c(quote(dlw_get_data), l) |>
      as.call()

  }
  as.dlw_call_list(calls)
}

#' get Support files for GMD
#'
#' Support files require the online catalog. Turn off `dlw.fileserver` first.
#'
#' @inheritParams dlw_get_gmd
#' @param module character: As of now, either CPIICP (the default) or CPI.
#' @param filename character: Name of any other file of the Support collection
#'   in the catalog (e.g., "Monthly_CPI.dta"). If given, `module` is ignored and
#'   `vermast` selects the version of the file ("v15" for the folder
#'   "Support_2005_CPI_V15_M"); the latest by default. See
#'   `dlw_server_inventory("Support")` for the files.
#'
#' @family GMD utilities
#' @returns data.table
#' @export
#'
#' @examples
#' \dontrun{
#' dlw_get_gmd_support()
#' dlw_get_gmd_support(vermast = "v10")
#' dlw_get_gmd_support(filename = "Monthly_CPI.dta", vermast = "v15")
#' }
dlw_get_gmd_support <- function(module = c("CPIICP", "CPI"),
                                vermast = NULL,
                                verbose =  getOption("dlw.verbose"),
                                filename = NULL) {

  if (getOption("dlw.fileserver", FALSE)) {
    cli::cli_abort("GMD Support files require the API. Turn off {.option dlw.fileserver} first.")
  }
  module       <- match.arg(module)
  country_code <- "Support"
  ctl <- dlw_server_catalog(server = "GMD")

  if (!is.null(filename)) {
    file <- ctl[toupper(Country) == toupper(country_code) &
                  toupper(FileName) == toupper(filename)]
    if (nrow(file) == 0) {
      cli::cli_abort(c("{.val {filename}} is not a Support file in the catalog.",
                       "i" = "See {.code dlw_server_inventory(\"Support\")}."))
    }
    year <- unique(file$Year)
    if (length(year) > 1) {
      cli::cli_abort("{.val {filename}} is available in several years:
                     {year}.")
    }
    return(do.call(dlw_get_data,
                   c(list(country_code = country_code,
                          filename     = file$FileName[1],
                          year         = year,
                          verbose      = verbose),
                     if (!is.null(vermast)) list(vermast = vermast))))
  }

  # catalog stores country in upper case (e.g., "SUPPORT")
  ctl <- ctl[toupper(Country) == toupper(country_code) &
               toupper(Country_code) == toupper(country_code) &
               Module == module & tolower(Ext) == "dta"]

  # get latest by default.

  if (is.null(vermast)) {
    ctl <- ctl[Vermast == max(Vermast, na.rm = TRUE)]
  } else {
    ctl <- ctl[Vermast == toupper(vermast)]
  }

  if (nrow(ctl) == 0) {
    cli::cli_abort("Requested support file is not available in the catalog.")
  }

  calls <- gmd_calls(ctl, country_code = country_code)

  eval_gmd_call(calls, verbose)

}


#' evaluate GMD call
#'
#' @param calls calls from [gmd_calls]
#' @inheritParams dlw_get_gmd
#' @family GMD utilities
#'
#' @returns evaluation
#' @keywords internal
eval_gmd_call <- function(calls, verbose = getOption("dlw.verbose"))  {
  if (verbose) print(calls)
  rlang::eval_tidy(calls[[1]])
}
