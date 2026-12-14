# Get list of chemical DTXSIDs for a given assay batch

Get list of chemical DTXSIDs for a given assay batch

## Usage

``` r
get_chemicals_by_assay_batch(
  AEID = NULL,
  Projection = "dtxsidonly",
  API_key = NULL,
  Server = NULL,
  rate_limit = 0L,
  verbose = FALSE
)
```

## Arguments

- AEID:

  The assay endpoint identifier AEIDs

- Projection:

  The format and DTXSID data returned. Allowed values are 'dtxsidonly'
  and 'ccdassaydetails'. The default format is 'dtxsidonly'.

- API_key:

  The user-specific API key

- Server:

  The root address for the API endpoint

- rate_limit:

  Number of seconds to wait between each request

- verbose:

  A logical indicating if some “progress report” should be given.

## Value

A named list of DTXSIDs or data.frame of assay information.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
dtxsid_list <- get_chemicals_by_assay_batch(AEID = c(3032, 743))
dtxsid_list
}
```
