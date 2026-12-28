# List all available databases

This function lists all publicly available Metapsy databases and their
[shorthands](https://docs.metapsy.org/databases/#shorthand). Use a
shorthand in [`getData()`](getData.md) to import the database. An
internet connection is required.

## Usage

``` r
listData()
```

## Value

Returns a `data.frame` with the shorthand (`shorthand`) of all available
databases and the URL of their documentation entry (`url`).

## See also

[`getData`](getData.md)

## Author

Mathias Harrer <mathias.h.harrer@gmail.com>

## Examples

``` r
if (FALSE) { # \dontrun{
# List all available databases
listData()

# Get latest version of the 'depression-psyctr' database
d <- getData("depression-psyctr")

# Get version 22.2.0 of the 'depression-inpatients' database
d <- getData("depression-inpatients", "22.2.0")

# Show variable description
d$variableDescription()

# Open online documentation
d$openDocumentation()

# Analyze using metapsyTools
library(metapsyTools)
runMetaAnalysis(d, which.run = "combined")
} # }
```
