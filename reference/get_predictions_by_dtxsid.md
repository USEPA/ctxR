# Get bioactivity model predictions by DTXSID

Get bioactivity model predictions by DTXSID

## Usage

``` r
get_predictions_by_dtxsid(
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

A data.frame of ToxCast model prediction data for given DTXSID.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Get predictions for DTXSID70201082
bpa_predictions <- get_predictions_by_dtxsid(DTXSID = 'DTXSID7020182')
bpa_predictions
}
```
