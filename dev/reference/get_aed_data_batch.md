# Get administered equivalent dose (AED) data for a given chemical batch

Get administered equivalent dose (AED) data for a given chemical batch

## Usage

``` r
get_aed_data_batch(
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

  A logical indicating if some "progress report" should be given.

## Value

A data.table of AED data derived from ToxCast in virto bioactivity data
for given DTXSIDs.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Get data for DTXSID5021209 and DTXSID7020182
aed <- get_aed_data_batch(DTXSID = c('DTXSID5021209', 'DTXSID7020182'))
aed
}
```
