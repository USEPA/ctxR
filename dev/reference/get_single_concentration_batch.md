# Get single concentration data batch

Get single concentration data batch

## Usage

``` r
get_single_concentration_batch(
  AEID = NULL,
  Projection = "single-conc",
  API_key = NULL,
  Server = bioactivity_api_server,
  rate_limit = 0L,
  verbose = FALSE
)
```

## Arguments

- AEID:

  The assay endpoint identifier AEIDs

- Projection:

  The format and concentration data returned. Allowed values are
  'single-conc' and 'ccd-single-conc'. The default format is
  'single-conc'.

- API_key:

  The user-specific API key

- Server:

  The root address for the API endpoint

- rate_limit:

  Number of seconds to wait between each request

- verbose:

  A logical indicating if some "progress report" should be given.

## Value

A named list of data.frames of single concentration screening data for
requested ToxCast assay component endpoint IDs (AEID).

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Get single conc data for AEID 3032 and 743
aeid_concs <- get_single_concentration_batch(AEID = c(3032, 743))
}
```
