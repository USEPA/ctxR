# Retrieve assays by starting characters

Retrieve assays by starting characters

## Usage

``` r
assay_starts_with(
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
# Retrieve assays that start with the character string `ATG_S`
atg_s_assays <- assay_starts_with(word = 'ATG_S')
atg_s_assays
}
```
