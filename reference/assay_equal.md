# Retrieve assays by exact match

Retrieve assays by exact match

## Usage

``` r
assay_equal(
  word = NULL,
  API_key = NULL,
  Server = bioactivity_api_server,
  verbose = FALSE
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

## Value

A data.frame of assay information for the given input.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Retrieve assays that match with the character string `ATG_STAT3_CIS`
atg_stat3_cis_assay <- assay_equal(word = 'ATG_STAT3_CIS')
atg_stat3_cis_assay
}
```
