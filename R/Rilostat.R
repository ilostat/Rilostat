#' @title R Tools for ilostat Open Data
#'
#' @description This package provides a user-friendly interface to access, download, and manage ILOSTAT open data.
#'
#' @details On a regular basis new tutorials and examples are built and available through this function.
#'
#' \tabular{ll}{
#' Package: \tab Rilostat\cr
#' Type: \tab Package\cr
#' Version: \tab See sessionInfo() or DESCRIPTION file\cr
#' Date: \tab 2020-2025\cr
#' License: \tab BSD_2_clause + file LICENSE\cr
#' LazyLoad: \tab yes\cr
#' }
#'
#' @name Rilostat
#' @author David Bescond \email{bescond@ilo.org}
#' @references
#' See citation("Rilostat")
#'
#' ilostat bulk download facility user guidelines
#' \url{https://ilostat.ilo.org/data/bulk/}
#'
#' @keywords internal
#' @importFrom tidyselect all_of where contains
#' @importFrom dplyr %>% select filter mutate distinct across bind_rows ungroup group_by
#' @importFrom stringr str_replace str_c str_sub str_detect str_split fixed
#' @importFrom readr read_csv col_character col_double cols read_rds read_lines
#' @importFrom haven read_dta read_sav read_sas write_dta write_sav write_sas
#' @importFrom tibble is_tibble as_tibble
#' @importFrom utils download.file packageVersion
#' @importFrom data.table fread fwrite
#' @importFrom stats setNames
#' @importFrom rlang .data .env
#' @importFrom httr2 request req_headers req_perform resp_body_raw resp_status req_timeout
#' @examples
#' \dontrun{
#' # check which documentation have been recently added:
#' # help(Rilostat)
#'
#' # https://ilostat.github.io/Rilostat/
#' }
"_PACKAGE"


#' Internal utility to determine the ILOSTAT data access location.
#'
#' Uses the remote API by default. When ILOSTAT_BACKEND is "local",
#' resolves ILOSTAT_DATA_ROOT to a filesystem directory.
#'
#' @return A character string ending with "/".
#' @keywords internal
#' @noRd
ilostat_url <- function() {

  backend <- tolower(
    Sys.getenv("ILOSTAT_BACKEND", unset = "remote")
  )

  if (!backend %in% c("remote", "local")) {
    stop(
      "Invalid ILOSTAT_BACKEND. Use 'remote' or 'local'.",
      call. = FALSE
    )
  }

  if (backend == "remote") {
    return("https://rplumber.ilo.org/native/v1/")
  }

  root <- Sys.getenv("ILOSTAT_DATA_ROOT", unset = "")

  if (!nzchar(root)) {
    stop(
      "ILOSTAT_DATA_ROOT must be configured ",
      "when ILOSTAT_BACKEND=local.",
      call. = FALSE
    )
  }

  root <- path.expand(root)

  if (!dir.exists(root)) {
    stop(
      "ILOSTAT_DATA_ROOT does not exist or is inaccessible.",
      call. = FALSE
    )
  }

  paste0(sub("[/\\\\]+$", "", root), "/")
}

#' Internal, data-only filter helper.
#'
#' Returns a logical row mask. No user-supplied value is parsed or evaluated
#' as R source. Values within a component are OR'ed; components are AND'ed.
#' Partial matching is preserved. fixed = FALSE remains available to trusted
#' interactive R callers for regular-expression searches.
#'
#' @param filters Named list of filter values, or "none".
#' @param dat Data frame to filter.
#' @param fixed Scalar logical controlling literal versus regex matching.
#' @return Logical vector of length nrow(dat), with no NA values.
#' @keywords internal
#' @noRd
filters_ilostat <- function(filters, dat, fixed = TRUE) {

  if (!is.data.frame(dat)) {
    stop("dat must be a data frame.", call. = FALSE)
  }

  keep <- rep(TRUE, nrow(dat))
  if (is.null(filters) || identical(filters, "none")) {
    return(keep)
  }

  if (!is.list(filters)) {
    stop("filters must be a named list or 'none'.", call. = FALSE)
  }
  if (!length(filters)) {
    return(keep)
  }
  if (!is.logical(fixed) || length(fixed) != 1L || is.na(fixed)) {
    stop("fixed must be TRUE or FALSE.", call. = FALSE)
  }
  if (is.null(names(filters)) || anyNA(names(filters)) ||
      any(!nzchar(names(filters)))) {
    stop("Every filter must have a column name.", call. = FALSE)
  }

  names(filters) <- tolower(names(filters))
  if (anyDuplicated(names(filters))) {
    stop("Duplicate filter columns are not supported.", call. = FALSE)
  }

  for (nm in names(filters)) {

    values <- filters[[nm]]
    if (is.list(values) || !is.atomic(values) ||
        !length(values) || anyNA(values)) {
      stop("Invalid values for filter: ", nm, call. = FALSE)
    }
    values <- as.character(values)
    if (any(!nzchar(values))) {
      stop("Empty values for filter: ", nm, call. = FALSE)
    }

    if (nm %in% c("timefrom", "timeto")) {
      if (!"time" %in% names(dat)) {
        stop("Time column is missing.", call. = FALSE)
      }
      if (length(values) != 1L || !grepl("^[0-9]{4}$", values)) {
        stop("Invalid four-digit year for: ", nm, call. = FALSE)
      }
      years <- suppressWarnings(as.integer(substr(as.character(dat[["time"]]), 1L, 4L)))
      bound <- as.integer(values)
      matched <- if (nm == "timefrom") years >= bound else years <= bound
      keep <- keep & !is.na(matched) & matched
      next
    }

    if (!nm %in% names(dat)) {
      stop("Unknown filter column: ", nm, call. = FALSE)
    }

    x <- as.character(dat[[nm]])
    selected <- rep(FALSE, nrow(dat))

    # Explicit OR for multiple values, preserving partial matching.
    for (value in values) {
      matched <- if (fixed) {
        stringr::str_detect(x, stringr::fixed(value))
      } else {
        stringr::str_detect(x, value)
      }
      selected <- selected | (!is.na(matched) & matched)
    }

    keep <- keep & selected
  }

  keep
}


#' Disabled legacy helper that evaluated downloaded Shiny application code.
#'
#' Executing R scripts retrieved from remote data locations is not a safe
#' library feature. If needed, restore this capability separately using
#' reviewed, locally packaged applications without parsing external text.
#' @keywords internal
#' @noRd
.runapps <- function(name) {
  stop(
    "Remote Shiny application code execution is disabled in Rilostat.",
    call. = FALSE
  )
}

#' Internal utility to construct a user agent string.
#'
#' Creates a string identifying the package name, version, R platform, and OS.
#'
#' @return A character string for the User-Agent header.
#' @keywords internal
#' @noRd
build_user_agent <- function() {
  sys <- Sys.info()
  os <- paste(sys[["sysname"]], sys[["release"]])
  platform <- R.version$platform

  paste0(
    "Rilostat/", utils::packageVersion("Rilostat"),
    " (", platform, "; ", os, ") "
  )
}

# Set encoding option (not requiring a roxygen block)
options(encoding="UTF-8")