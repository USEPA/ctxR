# Get assay summary data by gene symbol batch

Get assay summary data by gene symbol batch

## Usage

``` r
get_assay_summary_by_gene_batch(
  geneSymbol = NULL,
  API_key = NULL,
  Server = bioactivity_api_server,
  rate_limit = 0L,
  verbose = FALSE
)
```

## Arguments

- geneSymbol:

  The gene symbol.

- API_key:

  The user-specific API key

- Server:

  The root address for the API endpoint

- rate_limit:

  Number of seconds to wait between each request

- verbose:

  A logical indicating if some "progress report" should be given.

## Value

A named list of data.frames of assay summary data for applicable assays
for requested offical gene symbols.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Retrieve summary data for gene symbol TUBA1A and IYD
summary <- get_assay_summary_by_gene_batch(geneSymbol = c('TUBA1A', 'IYD'))
summary
}
```
