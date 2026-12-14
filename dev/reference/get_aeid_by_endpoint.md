# Get AEID by assay component endpoint name

Get AEID by assay component endpoint name

## Usage

``` r
get_aeid_by_endpoint(
  endpoint = NULL,
  API_key = NULL,
  Server = bioactivity_api_server,
  verbose = FALSE
)
```

## Arguments

- endpoint:

  The assay component endpoint name.

- API_key:

  The user-specific API key

- Server:

  The root address for the API endpoint

- verbose:

  A logical indicating if some "progress report" should be given.

## Value

An integer corresponding to the AEID of the given assay endpoint.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Retrieve AEID for end point 'APR_HepG2_MicrotubuleCSK_1hr'
aeid <- get_aeid_by_endpoint(endpoint = 'APR_HepG2_MicrotubuleCSK_1hr')
aeid
}
```
