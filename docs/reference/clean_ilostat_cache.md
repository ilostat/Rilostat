# Clean ilostat Cache

Removes managed native cache resources, preserving exports and legacy
files. See
[`get_ilostat`](https://ilostat.github.io/Rilostat/reference/get_ilostat.md)
for more on cache.

## Usage

``` r
clean_ilostat_cache(
  cache_dir = getOption("ilostat_cache_dir", NULL),
  cache_update = FALSE,
  quiet = getOption("ilostat_quiet", TRUE)
)
```

## Arguments

- cache_dir:

  Cache root; NULL uses the persistent user cache directory.

- cache_update:

  If TRUE remove outdated datasets only; otherwise remove managed native
  datasets and metadata. Exports and legacy files are preserved.

- quiet:

  a logical, if `TRUE` , don't return message from processing, `FALSE`
  (default). Can be set also with options(ilostat_quiet = TRUE),

## References

See citation("Rilostat") ilostat bulk download facility user guidelines
<https://ilostat.ilo.org/data/bulk/>

## Author

David Bescond <bescond@ilo.org>

## Examples

``` r
if (FALSE) { # \dontrun{
clean_ilostat_cache() 
} # }
```
