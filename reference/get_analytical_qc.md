# Get analytical QC data for a chemical

Get analytical QC data for a chemical

## Usage

``` r
get_analytical_qc(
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

  A logical indicating if some “progress report” should be given.

## Value

A data.frame of analytical QC data for the requested DTXSID.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Get QC data for DTXSID7020182
bpa_aq <- get_analytical_qc(DTXSID = 'DTXSID7020182')
bpa_aq
}
```
