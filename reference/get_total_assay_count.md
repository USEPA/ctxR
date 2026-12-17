# Get total assay count

Get total assay count

## Usage

``` r
get_total_assay_count(
  API_key = NULL,
  Server = bioactivity_api_server,
  verbose = FALSE
)
```

## Arguments

- API_key:

  The user-specific API key

- Server:

  The root address for the API endpoint

- verbose:

  A logical indicating if some “progress report” should be given.

## Value

An integer indicating the total number of assays.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
assay_count <- get_total_assay_count()
print(assay_count)
}
```
