# Get list of chemical DTXSIDs for a given assay

Get list of chemical DTXSIDs for a given assay

## Usage

``` r
get_chemicals_by_assay(
  AEID = NULL,
  Projection = "dtxsidonly",
  API_key = NULL,
  Server = bioactivity_api_server,
  verbose = FALSE
)
```

## Arguments

- AEID:

  The assay endpoint identifier AEID

- Projection:

  The format and DTXSID data returned. Allowed values are 'dtxsidonly'
  and 'ccdassaydetails'. The default format is 'dtxsidonly'.

- API_key:

  The user-specific API key

- Server:

  The root address for the API endpoint

- verbose:

  A logical indicating if some “progress report” should be given.

## Value

A list of DTXSIDs or data.frame of assay information.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
dtxsid_list <- get_chemicals_by_assay(AEID = 3032)
}
```
