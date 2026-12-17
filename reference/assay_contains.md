# Retrieve assays by substring

Retrieve assays by substring

## Usage

``` r
assay_contains(
  word = NULL,
  API_key = NULL,
  Server = bioactivity_api_server,
  verbose = FALSE,
  top = NULL
)
```

## Arguments

- word:

  A character string of an assay name

- API_key:

  The user-specific API key

- Server:

  The root address for the API endpoint

- verbose:

  A logical indicating if some “progress report” should be given.

- top:

  Limit the number of returned entries.

## Value

A data.frame of assay information for the given input.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Retrieve assays that contain the character string `AT3_CIS`
at3_cis_assays <- assay_contains(word = 'AT3_CIS')
at3_cis_assays
}
```
