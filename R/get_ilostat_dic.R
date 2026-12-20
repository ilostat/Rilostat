#' @title Read ilostat Dictionary
#' @description Downloads one ilostat dictionary from ilostat \url{https://ilostat.ilo.org} via bulk download facility 
#' \url{https://ilostat.ilo.org/data/bulk/}.
#' @details For a given coded variable from ilostat \url{https://ilostat.ilo.org/}.
#'    The dictionaries link codes with human-readable labels.
#'    To translate codes to labels, use \code{\link{label_ilostat}}.
#' @param dic A character, dictionary for the variable to be downloaded,
#' @param lang a character, code for language. Available are \code{"en"} (default), 
#'        \code{"fr"} and \code{"es"}. Can be set also with options(ilostat_lang = 'fr'),
#' @param cache_dir a path to a cache directory. The directory has to exist.
#'        	The \code{NULL} (default) uses and creates
#'        	'ilostat' directory in the temporary directory from
#'        	\code{\link{tempdir}}. The directory can also be set with
#'        	\code{option} ilostat_cache_dir,
#' @param quiet a logical, if \code{FALSE} , return message from processing, \code{TRUE} (default).
#' @param cache_update Logical. Automatically validate cached
#'   dictionaries once per publication cycle. Defaults to TRUE.
#'   If FALSE, an existing valid cache is reused without
#'   remote validation.
#' @param force_refresh Logical. If TRUE, immediately validates
#'   the remote dictionary regardless of the publication cycle.
#'   Defaults to FALSE.
#' 			Can be set also with options(ilostat_quiet = TRUE), 
#' @return tibble with two columns: code names and full names.
#' @seealso \code{\link{label_ilostat}}, \code{\link{get_ilostat}}.
#' @keywords utilities database
#' @author David Bescond \email{bescond@ilo.org}
#' @references
#' See citation("Rilostat")
#' ilostat bulk download facility user guidelines 
#' \url{https://ilostat.ilo.org/data/bulk/}
#' @examples
#' \dontrun{
#'  tmp <- get_ilostat_dic("indicator")
#'  head(tmp)
#'  tmp <- get_ilostat_dic("classif1", lang = "fr")
#'  head(tmp)
#' }
#' @export

get_ilostat_dic <- function(
    dic,
    lang = getOption("ilostat_lang", "en"),
    cache_dir = getOption("ilostat_cache_dir", NULL),
    quiet = getOption("ilostat_quiet", TRUE),
    cache_update = getOption("ilostat_cache_update", TRUE),
    force_refresh = FALSE) {

  backend <- tolower(
    Sys.getenv("ILOSTAT_BACKEND", unset = "remote")
  )

  if (!backend %in% c("remote", "local")) {
    stop("Invalid ILOSTAT_BACKEND.", call. = FALSE)
  }

  dic <- tolower(dic)
  lang <- tolower(lang)

  dictlang <- paste0(dic, "_", lang)

  # ------------------------------------------------------------
  # LOCAL BACKEND
  # Direct RDS access without disk or memory caching.
  # ------------------------------------------------------------

  if (backend == "local") {

    path <- file.path(
      ilostat_url(),
      "dic",
      paste0(dictlang, ".rds")
    )

    if (!file.exists(path)) {
      stop(
        "Dictionary not available: ", dictlang,
        call. = FALSE
      )
    }

    get_dic <- readr::read_rds(path)

    if (!tibble::is_tibble(get_dic)) {
      stop(
        "Invalid dictionary: ", dictlang,
        call. = FALSE
      )
    }

    # Preserve the remote output convention.
    get_dic <- dplyr::select(
      get_dic,
      -tidyselect::contains("description")
    )

    return(get_dic)
  }

   # ----------------------------------------------------------
  # Remote backend - publication-aware dictionary cache
  # ----------------------------------------------------------

  cache_dir <- ilostat_cache_dir(cache_dir)

  cache_file <- file.path(
    cache_dir,
    paste0(dictlang, ".rds")
  )

  url <- paste0(
    ilostat_url(),
    "dic/",
    dictlang,
    ".rds"
  )

  get_dic <- ilostat_metadata_cache(
    url = url,
    cache_file = cache_file,
    cache_update = cache_update,
    force = force_refresh,
    quiet = quiet,
    validate = tibble::is_tibble,
    transform = function(x) {
      dplyr::select(
        x,
        -tidyselect::contains("description")
      )
    }
  )

  get_dic
}
 