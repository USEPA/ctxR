# Get assay summary data by gene symbol

Get assay summary data by gene symbol

## Usage

``` r
get_assay_summary_by_gene(
  geneSymbol = NULL,
  API_key = NULL,
  Server = bioactivity_api_server,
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

- verbose:

  A logical indicating if some "progress report" should be given.

## Value

A data.frame of assay summary data for applicable assays for requested
offical gene symbol.

## Examples

``` r
if (FALSE) { # has_ctx_key() & is.na(ctx_key() == "FAKE_KEY")
# Retrieve summary data for gene symbol TUBA1A
summary_tuba1a <- get_assay_summary_by_gene(geneSymbol = 'TUBA1A')
summary_tuba1a
}
```
