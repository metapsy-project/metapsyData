# `metapsyData`

### Overview {#overview}

The `metapsyData` package gives you access to the [Metapsy](https://www.metapsy.org) meta-analytic psychotherapy databases in R.

Use [`getData()`](reference/getData.html) with a [database shorthand](https://docs.metapsy.org/databases/#shorthand) to load a database into your R environment. To see all available databases and their shorthands, run [`listData()`](reference/listData.html). Each database has a detailed documentation entry on [docs.metapsy.org](https://docs.metapsy.org/databases/).

Databases that are loaded into R can be analyzed directly with the [`metapsyTools`](https://tools.metapsy.org) package.

### Usage Example {#usage-example}

``` r
library(metapsyData)

# List all available databases
listData()

# Get latest version of the 'depression-inpatients' database
d <- getData("depression-inpatients")

# Show variable description
d$variableDescription()

# Open online documentation
d$openDocumentation()

# Analyze using metapsyTools
library(metapsyTools)
runMetaAnalysis(d)
```

### Installation {#installation}

The `metapsyData` package lives in a **GitHub repository**. You can install it using the code below:

``` r
if (!require("pak"))
  install.packages("pak")
pak::pkg_install("metapsy-project/metapsyData")
```
