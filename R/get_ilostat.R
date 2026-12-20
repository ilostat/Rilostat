#' @title Read ilostat Data
#' @description Download datasets from ilostat \url{https://ilostat.ilo.org} via bulk download facility 
#' \url{https://ilostat.ilo.org/data/bulk/}.
#' @param id A code name for the dataset of interest.
#'        See \code{\link{get_ilostat_toc}} or details for how to get code.
#' @param segment A character, way to get datasets by: \code{"indicator"} (default) or \code{"ref_area"}.
#'        Can be set also with options(ilostat_segment = "ref_area"),   
#' @param type a character, type of variables, \code{"code"} (default), \code{"label"} or \code{"both"}.
#'        Can be set also with options(ilostat_type = "both"),  
#' @param lang a character, code for language. Available are \code{"en"} (default), 
#'        \code{"fr"} and \code{"es"}. Can be set also with options(ilostat_lang = "fr"),
#' @param time_format a string giving a type of the conversion of the time
#'        column from the ilostat format. "raw" (default)
#'        does not do conversion and return time as character (ie. "2017", "2017Q1", "2017M01"). A "date" converted to
#'        a \code{\link{Date}} with a first date of the period. A "date_last" converted to a \code{\link{Date}} with
#'        a last date of the period and "num" converted to a numeric. Can be set also with 
#'        options(ilostat_time_format = "date"),  
#' @param filters a list; \code{"none"} (default) to get a whole dataset or a named list of
#'			filters to get just part of the table. Names of list objects are
#'			ilostat variable codes and values are vectors of observation codes.
#'			filters detect on variables, so could be partial, ie. \code{list(sex = "T")} is
#'			enough but equivalent to \code{list(sex = "SEX_T")}. Additional options:
#' 			\itemize{ 
#' 				\item{\code{timefrom}} : starting year of the return dataset,
#' 				\item{\code{timeto}} : ending year of the return dataset.
#'    		}
#' @param best_source a character; \code{"yes"} (default) to get secondary source if exist \code{"all"}, \code{"no"} for secondary only.
#' @param latestyear A logical; if \code{TRUE}, retain observations
#'   from the latest available time period for each combination of
#'   reference area and indicator, after applying the requested filters.
#'   Defaults to \code{FALSE}, which returns all available periods.
#'   Assumes observations are ordered by descending time.
#'   Can also be set using \code{options(ilostat_latestyear = TRUE)}.
#' @param fixed a logical, if \code{TRUE} (default), filters arguments pattern is a string to be matched as is,
#'        Change to \code{FALSE} if more complex regex matching is needed.
#' @param cache a logical whether to do caching. Default is \code{TRUE}. Affects
#' 			only queries from the ilostat bulk download facility. 
#'			Can be set also with options(ilostat_cache = FALSE),
#' @param cache_update Validate metadata daily and compare the native dataset publication version when TRUE.
#' @param cache_dir Cache root; NULL uses the persistent user cache directory.
#' @param cache_format Native cache always uses RDS. Other supported formats (csv, dta, sav, sas7bdat) are separate exports when cache is TRUE.
#' @param back If FALSE, stage the native dataset (and requested export) and return NULL.
#' @param cmd Deprecated and disabled for security. Only \code{"none"} is accepted.
#'        Apply custom transformations to the returned data frame in R instead.
#' @param quiet a logical, if \code{TRUE} , don't return message from processing, \code{FALSE} (default).
#' 			Can be set also with options(ilostat_quiet = TRUE), 
#' @author David Bescond \email{bescond@ilo.org} 
#'
#' @section others:
#'
#'   Data sets are downloaded from the
#'   ilostat bulk download facility. 
#'   If only the table \code{id} is given, the whole table is downloaded from the
#'   bulk download facility. 
#' 
#'   The bulk download facility is the fastest method to download whole datasets.
#'
#'   By default datasets from the bulk download facility are cached as they are
#'   often rather large. 
#'
#'   Native RDS files are stored in a persistent user cache by default,
#'   under native-v1, or under the configured cache root.
#'   The cache can be emptied with \code{\link{clean_ilostat_cache}}.
#' 
#'   The \code{id}, a code, for the dataset can be searched with
#'   the \code{\link{get_ilostat_toc}} or from the [bulk download facility](https://ilostat.ilo.org/data/bulk/).
#'
#' @references
#' See citation("Rilostat")
#' ilostat bulk download facility user guidelines \url{https://ilostat.ilo.org/data/bulk/}
#' @return a tibble. One column for each dimension in the data and
#'         the values column for numerical values, as well as the metadata columns.
#'         The time column for a time dimension.  
#' @seealso \code{\link{get_ilostat_toc}}, \code{\link{label_ilostat}}
#' @examples 
#' \dontrun{
#' ############# get simple dataset
#'  dat <- get_ilostat("UNE_TUNE_SEX_AGE_NB_A")
#'  head(dat)
#'  dat <- get_ilostat("NZL_Q", segment = "ref_area")
#'  head(dat)
#'
#'  dir.create(file.path(tempdir(), "r_cache"))
#'  dat <- get_ilostat("UNE_TUNE_SEX_AGE_NB_A", 
#'                   cache_dir = file.path(tempdir(), "r_cache"))
#'  head(dat)
#'
#'  clean_ilostat_cache(cache_dir = file.path(tempdir(), "r_cache")) 
#'
#'  options(ilostat_update = TRUE)
#'  dat <- get_ilostat("UNE_TUNE_SEX_AGE_NB_A")
#'  head(dat)
#'  options(ilostat_update = FALSE)
#'  options(ilostat_cache_dir = file.path(tempdir(), "r_cache"))
#'  dat <- get_ilostat("UNE_TUNE_SEX_AGE_NB_A")
#'
#'  clean_ilostat_cache() 
#'
#' ############# get multiple datasets
#'  dat <- get_ilostat(c("CPI_ACPI_COI_RT_M", "CPI_ACPI_COI_RT_Q"), cache = FALSE)
#'  head(dat)
#'  toc <- get_ilostat_toc(search = "CPI_")
#'  head(toc)
#'  dat <- get_ilostat(toc, cache = FALSE) #id as a tibble
#'
#' ############# get datasets with filters
#'  dat <- get_ilostat(id = c("UNE_TUNE_SEX_AGE_NB_A", "EMP_TEMP_SEX_AGE_NB_A"), 
#'          filters = list(	ref_area = "FRA", 
#'          classif1 = "_YGE15", 
#'          time = "2016",
#'          sex = c("T", "SEX_F")), quiet = TRUE)
#'  head(dat)
#'  clean_ilostat_cache() 
#'
#' ############# store in other format
#'  dir.create(file.path(tempdir(), "ilostat"))
#'
#'  dat <- get_ilostat("UNE_TUNE_SEX_AGE_NB_A", 
#'                   cache_dir = file.path(tempdir(), "r_cache"), cache_format = "csv")
#'  dat <- get_ilostat("UNE_TUNE_SEX_AGE_NB_A", 
#'                   cache_dir = file.path(tempdir(), "r_cache"), cache_format = "dta")
#'
#' ############# advanced manipulation
#'
#'  dat <- get_ilostat("UNE_TUNE_SEX_AGE_NB_A", quiet = TRUE)
#'  dat <- dplyr::count(dat, ref_area)
#'  label_ilostat(dat, code = "ref_area")
#'
#'  clean_ilostat_cache()
#' }
#' @export

get_ilostat <- function(id, 
						segment = getOption('ilostat_segment', 'indicator'), 
						type = getOption('ilostat_type', 'code'),
						lang = getOption('ilostat_lang', 'en'),
						time_format = getOption('ilostat_time_format', 'raw'),
						filters = getOption('ilostat_filter', 'none'),
						best_source = getOption('ilostat_best_source', 'yes'),
						latestyear = getOption('ilostat_latestyear', FALSE),
						fixed = getOption('ilostat_fixed', TRUE),
						cache = getOption('ilostat_cache', TRUE),
						cache_update = getOption('ilostat_cache_update', TRUE),
						cache_dir = getOption('ilostat_cache_dir', NULL),
						cache_format = getOption('ilostat_cache_format', 'rds'),
						back = getOption('ilostat_back', TRUE),
						cmd = getOption('ilostat_cmd', 'none'),
						quiet = getOption('ilostat_quiet', TRUE)){

  # get multi id from tibble
  if (is_tibble(id)) { 
    
	ref_id <- unique(id$id) 
  
  } else {
  
    ref_id <- unique(id)
  
  }

  # Prevent path traversal in local RDS lookups and cache file names.
  ref_id <- as.character(ref_id)
  if (!length(ref_id) || anyNA(ref_id) ||
      any(!grepl("^[A-Za-z0-9_]+$", ref_id))) {
    stop("Invalid ILOSTAT dataset id.", call. = FALSE)
  }
  if (!is.character(segment) || length(segment) != 1L ||
      is.na(segment) || !segment %in% c("indicator", "ref_area")) {
    stop("Invalid ILOSTAT segment.", call. = FALSE)
  }

  # The old cmd argument parsed and executed arbitrary R source.
  # Reject it BEFORE loading any data rather than silently ignoring it.
  if (!is.character(cmd) || length(cmd) != 1L ||
      is.na(cmd) || !identical(cmd, "none")) {
    stop("The cmd argument has been disabled. Transform the returned data in R.",
         call. = FALSE)
  }
 

# normalize best_source into a vector
best_source_vec <- switch(
  tolower(as.character(best_source)),
  "yes" = c(1),
  "no" = c(0),
  "all" = c(1, 0),
  stop("Invalid best_source value. Use 'yes', 'no', or 'all'")
)



  dat <- NULL

 for (i in seq_along(ref_id)) {
	    
    dat <- 	bind_rows(
				
				dat, 
				
				get_ilostat_dat(
						  id = ref_id[i],
						  segment = segment,
						  type = type,
						  lang = lang,
						  time_format = time_format,
						  filters = filters,
						  best_source_vec = best_source_vec,
						  latestyear = latestyear,
						  fixed = fixed,
						  cache = cache,
						  cache_update = cache_update,
						  cache_dir = cache_dir,
						  cache_format = cache_format,
						  back = back,
						  cmd = cmd,
						  quiet = quiet
				)
			)
  }

  if (!back || is.null(dat)) return(NULL)
  ref_cols <- ilostat_cols_ref[ilostat_cols_ref %in% colnames(dat)]
	
  order_cols <- c(ref_cols, colnames(dat)[!colnames(dat) %in% ref_cols])
	
  dat %>% select(all_of(order_cols))
 
}



get_ilostat_dat <- function(id,
                            segment,
                            type,
                            lang,
                            time_format,
                            filters,
                            best_source_vec,
							latestyear,
                            fixed,
                            cache,
                            cache_update,
                            cache_dir,
                            cache_format,
                            back,
                            cmd,
                            quiet) {

  if (!type %in% c("code", "both", "label")) stop("Invalid type.")
  if (!cache_format %in% c("rds", "csv", "dta", "sav", "sas7bdat")) stop("Unsupported cache format.")
  backend <- tolower(Sys.getenv("ILOSTAT_BACKEND", unset = "remote"))
  if (!backend %in% c("remote", "local")) stop("Invalid ILOSTAT_BACKEND.")
  if (backend == "local") {
    dat <- get_ilostat_raw(id, segment, NULL, NULL, "rds", quiet, best_source_vec)
  } else {
    toc <- get_ilostat_toc(segment = segment, lang = lang, search = "none",
      filters = "none", cache_dir = cache_dir, cache_update = cache_update, quiet = quiet)
    version <- unique(as.character(toc$last.update[toc$id == id]))
    if (!length(version)) return(NULL)
    if (length(version) != 1L || is.na(version) || !nzchar(version)) stop("Invalid TOC publication version.")
    root <- ilostat_native_root(cache_dir)
    dat <- ilostat_native_dataset(root, segment, id, version, cache, cache_update, quiet)
    dat <- tibble::as_tibble(dat)
    dat <- dat[dat[["best_source"]] %in% best_source_vec, , drop = FALSE]
    dat <- dplyr::mutate(dat, dplyr::across(where(is.factor), as.character))
    dat$time <- as.character(dat$time)
  }
  if (type != "code") {
    old <- options(ilostat_cache_dir = if (is.null(cache_dir)) getOption("ilostat_cache_dir") else cache_dir, ilostat_cache_update = cache_update,
                   ilostat_quiet = quiet)
    on.exit(options(old), add = TRUE)
    dat <- label_ilostat(dat, code = "all", lang = lang)
  }

  # ------------------------------------------------------------
  # 3. COMMON TIME CONVERSION
  # ------------------------------------------------------------

  # Native data is converted on every request.


  if (tolower(time_format) %in% "num" &&
      stringr::str_sub(id, -1, -1) %in% c("Q", "M")) {

    lookup <- setNames(
      ilostat_date_convert[["num"]],
      ilostat_date_convert$code
    )

    dat$time <- paste0(
      stringr::str_sub(dat$time, 1, 4),
      lookup[stringr::str_sub(dat$time, 5, -1)]
    ) |>
      as.numeric()

  } else if (tolower(time_format) %in% "num") {

    dat$time <- as.numeric(dat$time)
  }

  if (tolower(stringr::str_sub(time_format, 1, 4)) %in% "date") {

    if (stringr::str_sub(id, -1, -1) %in% c("Q", "M")) {

      lookup_date <- setNames(
        ilostat_date_convert[["date"]],
        ilostat_date_convert$code
      )

      dat$time <- paste0(
        stringr::str_sub(dat$time, 1, 4),
        lookup_date[stringr::str_sub(dat$time, 5, -1)]
      )

    } else {

      dat$time <- paste0(dat$time, "-01-01")
    }

    if (tolower(time_format) == "date_last") {

      if (stringr::str_sub(id, -1, -1) %in% c("Q", "M")) {

        shift <- c(
          A = 367,
          Q = 96,
          M = 32
        )[stringr::str_sub(id, -1, -1)]

        u <- unique(dat$time)

        lookup_last <- setNames(
          as.Date(
            cut(as.Date(u) + shift, "month")
          ) - 1,
          u
        )

        dat$time <- lookup_last[dat$time]

      } else {

        dat$time <- stringr::str_replace(
          dat$time,
          "-01-01",
          "-12-31"
        )
      }
    }
  }


  # Non-RDS exports retain the historical pre-filter representation.
  if (backend == "remote" && cache && cache_format != "rds") {
    ilostat_export_dataset(dat, root, segment, id, cache_format, lang,
                           if (type == "label") "both" else type,
                           time_format, best_source_vec)
  }

  # ------------------------------------------------------------
  # 5. COMMON POST-PROCESSING
  # ------------------------------------------------------------

  if (!back) {
    return(NULL)
  }

  # Apply filters as data-only row masks. Never parse HTTP or R-client values.
  keep <- filters_ilostat(filters, dat, fixed)
  dat <- dat[keep, , drop = FALSE]

  # ------------------------------------------------------------
  # LATEST YEAR: preserve the first period in existing row order,
  # independently for each reference area and indicator.
  # ------------------------------------------------------------
  if (isTRUE(latestyear)) {
    dat <- dat %>%
      dplyr::group_by(.data$ref_area, .data$indicator) %>%
      dplyr::filter(
        as.character(.data$time) ==
          as.character(dplyr::first(.data$time))
      ) %>%
      dplyr::ungroup()
  }

  # For label-only output, drop the original code columns only AFTER
  # filtering, latestyear, and cache processing. Keep their .label peers.
  if (type == "label") {
    code_cols <- intersect(ilostat_cols_ref, names(dat))
    code_cols <- code_cols[
      paste0(code_cols, ".label") %in% names(dat)
    ]
    dat <- dplyr::select(dat, -dplyr::all_of(code_cols))
  }

  # No cmd execution here: get_ilostat() rejects non-default cmd at entry.



	  # ------------------------------------------------------------
	  # 7. HIDE BEST_SOURCE FOR DEFAULT SELECTION
	  # ------------------------------------------------------------

	  if (length(best_source_vec) == 1L &&
		  best_source_vec == 1) {

		dat <- dat %>%
		  dplyr::select(
			-tidyselect::contains("best_source")
		  )
	  }
	  dat

}




get_ilostat_raw <- function(id,
                            segment,
                            cache_file,
                            cache_dir,
                            cache_format,
                            quiet,
                            best_source_vec = NULL) {

  if (!is.character(id) || length(id) != 1L || is.na(id) ||
      !grepl("^[A-Za-z0-9_]+$", id)) {
    stop("Invalid ILOSTAT dataset id.", call. = FALSE)
  }
  if (!is.character(segment) || length(segment) != 1L ||
      is.na(segment) || !segment %in% c("indicator", "ref_area")) {
    stop("Invalid ILOSTAT segment.", call. = FALSE)
  }

  backend <- tolower(
    Sys.getenv("ILOSTAT_BACKEND", unset = "remote")
  )

  base <- paste0(
    ilostat_url(),
    segment,
    "/",
    id,
    ".rds"
  )

  # ------------------------------------------------------------
  # LOCAL BACKEND
  # Direct RDS access with early best_source filtering.
  # ------------------------------------------------------------

  if (backend == "local") {

    if (!file.exists(base)) {
      stop(
        "Dataset with id = '", id,
        "' does not exist or is not readable",
        call. = FALSE
      )
    }

    dat <- readr::read_rds(base)

    # Filter before converting the full dataset.
    if (!is.null(best_source_vec)) {

		if (!"best_source" %in% names(dat)) {
		  stop(
			"Dataset '", id, "' is missing the best_source column.",
			call. = FALSE
		  )
		}

		if (data.table::is.data.table(dat)) {

		  keep <- dat[["best_source"]] %in% best_source_vec

		  dat <- dat[keep]

		} else {

		  dat <- dplyr::filter(
			dat,
			.data$best_source %in% best_source_vec
		  )
		}
    }

    # Preserve the original time conversion.
    if ("time" %in% names(dat)) {
      dat$time <- as.character(dat$time)
    }

    # Convert only the selected observations.
    dat <- dat %>%
      tibble::as_tibble() %>%
      dplyr::mutate(
        dplyr::across(
          where(is.factor),
          as.character
        )
      )

    return(dat)
  }

  stop(
    "Invalid ILOSTAT_BACKEND: ", backend,
    call. = FALSE
  )
}
