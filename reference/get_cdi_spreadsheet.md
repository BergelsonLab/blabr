# Get the CDI spreadsheet for SEEDLingS babies (raw form)

Get the CDI spreadsheet for SEEDLingS babies (raw form)

## Usage

``` r
get_cdi_spreadsheet(version = NULL, type = "feather")
```

## Arguments

- version:

  version tag to checkout

- type:

  "feather" or "csv". defaults to "feather"

## Value

a tibble containing the SEEDLingS CDI spreadsheet

## Examples

``` r
cdi <- get_cdi_spreadsheet(version='0.0.7')
#> Warning: This is an old function for getting SEEDLingS CDIs in its raw form.
#> For more options for wrangling the CDI table, such as getting 
#>         summary values for gestures, or getting the table in long format,
#> consider using the new blabr function `get_seedlings_cdi()`.
#> Error in run_git_command(repo, "fetch --tags --prune --prune-tags"): Expected to find the "cdi_spreadsheet" repository at the following location: /home/runner/BLAB_DATA/cdi_spreadsheet. Please clone it.
```
