# Retrieve assays by exact match batch

Retrieve assays by exact match batch

## Usage

``` r
assay_equal_batch(
  word_list = NULL,
  API_key = NULL,
  Server = bioactivity_api_server,
  rate_limit = 0L,
  verbose = FALSE
)
```

## Arguments

- word_list:

  A vector of character strings of an assay names

- API_key:

  The user-specific API key

- Server:

  The root address for the API endpoint

- rate_limit:

  Number of seconds to wait between each request

- verbose:

  A logical indicating if some “progress report” should be given.

## Value

A named list of data.frames of assay information for the given input.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Retrieve assays that start with the character string `ATG_STAT3_CIS` and
# `APR_HepG2_MicrotubuleCSK_1hr`
assays <- assay_starts_with_batch(word_list = c('ATG_STAT3_CIS',
                                                'APR_HepG2_MicrotubuleCSK_1hr'))
assays
}
```
