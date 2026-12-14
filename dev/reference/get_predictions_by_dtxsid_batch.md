# Get bioactivity model predictions by DTXSID batch

Get bioactivity model predictions by DTXSID batch

## Usage

``` r
get_predictions_by_dtxsid_batch(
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

A named list of data.frames of ToxCast model prediction data for given
DTXSIDs.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Get predictions for DTXSID70201082 and DTXSID0020232
predictions <- get_predictions_by_dtxsid_batch(DTXSID = c('DTXSID7020182',
                                                          'DTXSID0020232'))
predictions
}
```
