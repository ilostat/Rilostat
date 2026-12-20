#' @title Clean ilostat Cache
#' @description Removes managed native cache resources, preserving exports and legacy files.
#'              See \code{\link{get_ilostat}} for more on cache.
#' @param cache_dir Cache root; NULL uses the persistent user cache directory.
#' @param cache_update If TRUE remove outdated datasets only; otherwise remove managed native datasets and metadata. Exports and legacy files are preserved.
#' @param quiet a logical, if \code{TRUE} , don't return message from processing, \code{FALSE} (default).
#' 			Can be set also with options(ilostat_quiet = TRUE), 
#' @author David Bescond \email{bescond@ilo.org}
#' @references
#' See citation("Rilostat")
#' ilostat bulk download facility user guidelines 
#' \url{https://ilostat.ilo.org/data/bulk/}
#' @examples 
#' \dontrun{
#' clean_ilostat_cache() 
#' }
#' @export

clean_ilostat_cache <- function(cache_dir = getOption("ilostat_cache_dir", NULL),
                                cache_update = FALSE,
                                quiet = getOption("ilostat_quiet", TRUE)) {
  root <- ilostat_native_root(cache_dir)
  # Never recursively delete the supplied root or legacy files.
  for (segment in c("indicator", "ref_area")) {
    folder <- file.path(root, segment)
    manifest <- file.path(folder, ".cache_manifest.rds")
    if (!file.exists(manifest)) next
    lock <- ilostat_lock(manifest)
    tryCatch({
    toc <- if (cache_update) get_ilostat_toc(segment = segment, lang = "en",
      search = "none", filters = "none", cache_dir = cache_dir,
      cache_update = TRUE, force_refresh = TRUE, quiet = quiet) else NULL
      entries <- ilostat_manifest_read(manifest)
      for (id in names(entries)) {
        if (!grepl("^[A-Za-z0-9_]+$", id)) next
        version <- unique(as.character(toc$last.update[toc$id == id]))
        if (!cache_update || (length(version) == 1L && !is.na(version) &&
            !identical(entries[[id]]$version, version))) {
          path <- file.path(folder, paste0(id, ".rds"))
          if (!file.exists(path) || unlink(path) == 0L) entries[[id]] <- NULL
        }
      }
      ilostat_cache_write(entries, manifest)
    }, finally = filelock::unlock(lock))
  }
  if (!cache_update) {
    for (folder in c("indicator", "ref_area", "dic")) {
      paths <- list.files(file.path(root, folder), full.names = TRUE,
        pattern = if (folder == "dic") "^[A-Za-z0-9_]+_(en|fr|es)\\.rds$" else
          "^table_of_contents_(en|fr|es)\\.rds$")
      for (path in paths) {
        lock <- ilostat_lock(path)
        tryCatch(unlink(c(path, sub("\\.rds$", ".meta.rds", path))),
                 finally = filelock::unlock(lock))
      }
    }
  }
  if (!cache_update) {
    for (path in list.files(file.path(root, "sdmx"), pattern = "^[A-Za-z0-9_]+_meta\\.json$", full.names = TRUE)) {
      lock <- ilostat_lock(path)
      tryCatch(unlink(path), finally = filelock::unlock(lock))
    }
  }
  if (!quiet) message("Native cache cleanup complete. Exports and legacy files preserved.")
  invisible(TRUE)
}
