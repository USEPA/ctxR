# Retrieve bioactivity summary data from AEID batch

Retrieve bioactivity summary data from AEID batch

## Usage

``` r
get_bioactivity_summary_batch(
  DTXSID = NULL,
  AEID = NULL,
  API_key = NULL,
  Server = NULL,
  rate_limit = 0L,
  verbose = FALSE
)
```

## Arguments

- DTXSID:

  A list of chemical identifier DTXSIDs

- AEID:

  A list of AEID identifiers

- API_key:

  The user-specific API key.

- Server:

  The root address for the API endpoint

- rate_limit:

  Number of seconds to wait between each request

- verbose:

  A logical indicating if some “progress report” should be given.

## Value

A named list of data.frames containing bioactivity summary information
for the assays with AEID matching the input parameter.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Get bioactivity summary for multiple aeids
aeids <- get_bioactivity_summary_batch(AEID = c(159, 160))
}
```
