# ============================================================
# Rilostat - Internal metadata cache management
# ============================================================
#
# Publication-aware persistent caching for TOCs and dictionaries.
#
# Local backend remains independent of this module.
# ============================================================


# ------------------------------------------------------------
# Resolve persistent cache directory
# ------------------------------------------------------------

ilostat_cache_dir <- function(
    cache_dir = getOption("ilostat_cache_dir", NULL)) {

  if (is.null(cache_dir)) {
    cache_dir <- tools::R_user_dir(
      "Rilostat",
      which = "cache"
    )
  }

  cache_dir <- path.expand(cache_dir)

  dir.create(
    cache_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (!dir.exists(cache_dir)) {
    stop(
      "Cannot create ILOSTAT cache directory: ",
      cache_dir,
      call. = FALSE
    )
  }

  cache_dir
}


# ------------------------------------------------------------
# Determine current publication cycle
# ------------------------------------------------------------

ilostat_cache_cycle <- function(
    now = Sys.time(),
    refresh_time = getOption(
      "ilostat_cache_refresh_time", "00:00"
    ),
    timezone = getOption(
      "ilostat_cache_timezone", "Europe/Zurich"
    )) {

  if (
    length(refresh_time) != 1L ||
    is.na(refresh_time) ||
    !grepl(
      "^([01][0-9]|2[0-3]):[0-5][0-9]$",
      refresh_time
    )
  ) {
    stop("Invalid ILOSTAT cache refresh time.")
  }

  if (
    length(timezone) != 1L ||
    !timezone %in% OlsonNames()
  ) {
    stop("Invalid ILOSTAT cache timezone.")
  }

  day <- as.Date(
    format(now, "%Y-%m-%d", tz = timezone)
  )

  clock <- format(
    now,
    "%H:%M",
    tz = timezone
  )

  if (clock < refresh_time) {
    day <- day - 1L
  }

  as.character(day)
}


# ------------------------------------------------------------
# Safely read an existing cache file
# ------------------------------------------------------------

ilostat_cache_read <- function(path) {

  if (!file.exists(path)) {
    return(NULL)
  }

  tryCatch(
    readRDS(path),
    error = function(e) NULL
  )
}


# ------------------------------------------------------------
# Save cache through a temporary file
# ------------------------------------------------------------

ilostat_cache_write <- function(object, path) {

  tmp <- tempfile(
    pattern = ".ilostat-",
    tmpdir = dirname(path),
    fileext = ".tmp"
  )

  on.exit(unlink(tmp), add = TRUE)

  saveRDS(object, tmp)

  if (!file.rename(tmp, path)) {
    stop(
      "Cannot replace ILOSTAT cache file: ",
      path,
      call. = FALSE
    )
  }

  invisible(path)
}


# ------------------------------------------------------------
# Retrieve and validate remote metadata
# ------------------------------------------------------------

ilostat_metadata_cache <- function(
    url,
    cache_file,
    cache_update = getOption(
      "ilostat_cache_update", TRUE
    ),
    force = FALSE,
    quiet = getOption("ilostat_quiet", TRUE),
    transform = identity,
    validate = tibble::is_tibble) {

  conditional <- getOption(
    "ilostat_cache_conditional", TRUE
  )

  stale_on_error <- getOption(
    "ilostat_cache_stale_on_error", FALSE
  )

  cycle <- ilostat_cache_cycle()

  # Metadata sidecar
  meta_file <- sub(
    "\\.rds$",
    ".meta.rds",
    cache_file
  )

  cached <- ilostat_cache_read(cache_file)
  meta <- ilostat_cache_read(meta_file)

  valid_cache <- !is.null(cached) &&
    isTRUE(validate(cached))

  valid_meta <- is.list(meta) &&
    identical(meta$url, url) &&
    valid_cache &&
    identical(
      meta$checksum,
      unname(tools::md5sum(cache_file))
    )

  # ----------------------------------------------------------
  # Reuse cache without HTTP
  # ----------------------------------------------------------

  if (valid_cache && !isTRUE(force)) {

    if (
      !isTRUE(cache_update) ||
      (
        valid_meta &&
        identical(meta$cycle, cycle)
      )
    ) {

      if (!quiet) {
        message("Using cached metadata: ", cache_file)
      }

      return(cached)
    }
  }

  # ----------------------------------------------------------
  # Prepare HTTP request
  # ----------------------------------------------------------

  req <- httr2::request(url) |>
    httr2::req_headers(
      `User-Agent` = build_user_agent()
    ) |>
    httr2::req_timeout(30)

  if (
    isTRUE(conditional) &&
    valid_cache &&
    valid_meta
  ) {

    if (!is.null(meta$etag)) {

      req <- httr2::req_headers(
        req,
        `If-None-Match` = meta$etag
      )

    } else if (!is.null(meta$last_modified)) {

      req <- httr2::req_headers(
        req,
        `If-Modified-Since` = meta$last_modified
      )
    }
  }

  # ----------------------------------------------------------
  # Execute HTTP request
  # ----------------------------------------------------------

  if (!quiet) {
    message("Validating metadata: ", url)
  }

  resp <- tryCatch(
    httr2::req_perform(req),
    error = function(e) {

      if (valid_cache && isTRUE(stale_on_error)) {

        warning(
          "Metadata validation failed; using stale cache: ",
          cache_file,
          call. = FALSE
        )

        return(NULL)
      }

      stop(e)
    }
  )

  if (is.null(resp)) {
    return(cached)
  }

  status <- httr2::resp_status(resp)

  # ----------------------------------------------------------
  # HTTP 304 - unchanged resource
  # ----------------------------------------------------------

  if (status == 304L) {

    if (!valid_cache || !valid_meta) {
      stop(
        "HTTP 304 received without a valid cache.",
        call. = FALSE
      )
    }

    meta$validated_at <- Sys.time()
    meta$cycle <- cycle

    ilostat_cache_write(meta, meta_file)

    if (!quiet) {
      message("Metadata unchanged: ", cache_file)
    }

    return(cached)
  }

  # ----------------------------------------------------------
  # HTTP 200 - new or modified resource
  # ----------------------------------------------------------

  if (status != 200L) {
    stop(
      "Unexpected HTTP status: ",
      status,
      call. = FALSE
    )
  }

  tmp <- tempfile(fileext = ".rds")

  on.exit(unlink(tmp), add = TRUE)

  writeBin(
    httr2::resp_body_raw(resp),
    tmp
  )

  object <- readRDS(tmp)

  if (!isTRUE(validate(object))) {
    stop(
      "Invalid ILOSTAT metadata resource: ",
      url,
      call. = FALSE
    )
  }

  object <- transform(object)

  ilostat_cache_write(object, cache_file)

  meta <- list(
    url = url,
    etag = httr2::resp_header(resp, "etag"),
    last_modified = httr2::resp_header(
      resp,
      "last-modified"
    ),
    validated_at = Sys.time(),
    cycle = cycle,
    checksum = unname(
      tools::md5sum(cache_file)
    )
  )

  ilostat_cache_write(meta, meta_file)

  if (!quiet) {
    message("Metadata cache updated: ", cache_file)
  }

  object
}