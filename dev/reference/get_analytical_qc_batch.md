# Get analytical QC data for a chemical batch

Get analytical QC data for a chemical batch

## Usage

``` r
get_analytical_qc_batch(
  DTXSID = NULL,
  API_key = NULL,
  Server = NULL,
  rate_limit = 0L,
  verbose = FALSE
)
```

## Arguments

- DTXSID:

  The chemical identifier DTXSIDs

- API_key:

  The user-specific API key

- Server:

  The root address for the API endpoint

- rate_limit:

  Number of seconds to wait between each request

- verbose:

  A logical indicating if some “progress report” should be given.

## Value

A named list of data.frames of analytical QC data for the requested
DTXSIDs.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Get QC data for DTXSID7020182 and DTXSID0020232
aq <- get_analytical_qc(DTXSID = c('DTXSID7020182', 'DTXSID0020232'))
aq
}
```
