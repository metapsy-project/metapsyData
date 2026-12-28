<h1>
  <code style="background: white;">metapsyData</code>
</h1> <a href='https://www.metapsy.org'><img src='https://tools.metapsy.org/logo.png' align="right" height="139" /></a>

![R CMD Check](https://img.shields.io/badge/R%20CMD%20Check-passing-brightgreen)
[![DOI](https://img.shields.io/badge/DOI-10.5281/zenodo.6566924-blue)](https://doi.org/10.5281/zenodo.6566924)
[![Netlify Status](https://api.netlify.com/api/v1/badges/68f8ecb5-abc5-4cd3-a3e3-0d0526768abf/deploy-status)](https://app.netlify.com/sites/metapsydata/deploys)

This package gives you access to the [Metapsy](https://www.metapsy.org) meta-analytic psychotherapy databases in R. To install the `metapsyData` package, use the following code:

```r
if (!require("devtools"))
  install.packages("devtools")
devtools::install_github("metapsy-project/metapsyData")
```

Once installed, use the `getData()` function with a [database shorthand](https://docs.metapsy.org/databases/#shorthand) to load a database into your R environment. The documentation of the package can be found at [data.metapsy.org](https://data.metapsy.org).

To see all available databases and their shorthands, run `listData()`. Each database has a detailed documentation entry on [docs.metapsy.org](https://docs.metapsy.org/databases).

## Usage Example

```r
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

## Repository Rules

You are allowed to use, fork and share the package. Please note that we will **not consider** pull requests or issue reports from **external users** who are not part of the Metapsy project collaboration. 
