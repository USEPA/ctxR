# Get bioactivity model predictions by DTXSID and Model

Get bioactivity model predictions by DTXSID and Model

## Usage

``` r
get_predictions_by_dtxsid_and_model(
  DTXSID = NULL,
  Model = NULL,
  API_key = NULL,
  Server = bioactivity_api_server,
  verbose = FALSE
)
```

## Arguments

- DTXSID:

  The chemical identifier DTXSID

- Model:

  The ToxCast model type. Model type options include: 'CERAPP Potency
  Level (Consensus)', 'CERAPP Potency Level (From Literature)', 'COMPARA
  (Consensus)', and 'ToxCast Pathway Model (AUC)'.

- API_key:

  The user-specific API key

- Server:

  The root address for the API endpoint

- verbose:

  A logical indicating if some “progress report” should be given.

## Value

A data.frame of ToxCast model predictions for the given DTXSID and
Model.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Get predictions for DTXSID70201082 and CERAPP models
bpa_predictions <- get_predictions_by_dtxsid_and_model(DTXSID = 'DTXSID7020182',
                                                       Model = 'CERAPP')
bpa_predictions
}
```
