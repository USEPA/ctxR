# Get single concentration data

Get single concentration data

## Usage

``` r
get_single_concentration(
  AEID = NULL,
  Projection = "single-conc",
  API_key = NULL,
  Server = bioactivity_api_server,
  verbose = FALSE
)
```

## Arguments

- AEID:

  The assay endpoint identifier AEID

- Projection:

  The format and concentration data returned. Allowed values are
  'single-conc' and 'ccd-single-conc'. The default format is
  'single-conc'.

- API_key:

  The user-specific API key

- Server:

  The root address for the API endpoint

- verbose:

  A logical indicating if some "progress report" should be given.

## Value

A data.frame of single concentration screening data for requested
ToxCast assay component endpoint ID (AEID).

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Get single conc data for AEID 3032 in different projections
aeid_3032 <- get_single_concentration(AEID = 3032)
aeid_ccd_3032 <- get_single_concentration(AEID = 3032,
                                          Projection = 'ccd-single-conc')
}
```
