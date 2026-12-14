# Get administered equivalent dose (AED) data for a given chemical

Get administered equivalent dose (AED) data for a given chemical

## Usage

``` r
get_aed_data(
  DTXSID = NULL,
  API_key = NULL,
  Server = bioactivity_api_server,
  verbose = FALSE
)
```

## Arguments

- DTXSID:

  The chemical identifier DTXSID

- API_key:

  The user-specific API key

- Server:

  The root address for the API endpoint

- verbose:

  A logical indicating if some "progress report" should be given.

## Value

A data.frame of AED data derived from ToxCast in virto bioactivity data
for given DTXSID.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Get data for DTXSID5021209
aed <- get_aed_data(DTXSID = 'DTXSID5021209')
aed
}
```
