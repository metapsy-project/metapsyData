# Import Metapsy databases into the R environment

This function downloads any publicly available version of the Metapsy
databases into your R environment.

## Usage

``` r
getData(shorthand,
        version = NULL,
        include.metadata = TRUE)
```

## Arguments

- shorthand:

  `character`. The shorthand of the database that should be downloaded.
  Shorthands are listed under "Metadata" in the [database documentation
  entry](https://docs.metapsy.org/databases). You can also run
  [`listData()`](listData.md) to see all available databases and their
  shorthands.

- version:

  `character`. The version number to be downloaded. Default is `NULL`,
  which downloads the latest version.

- include.metadata:

  `logical`. If set to `TRUE`, the function will return an
  [`R6::R6Class()`](https://r6.r-lib.org/reference/R6Class.html) object
  that also includes the metadata of this database version (see
  "Value"). If set to `FALSE`, only the dataset is returned.

## Value

If `include.metadata` is set to `TRUE`, the `getData` function returns
the requested dataset (stored in the `data` element) together with its
metadata. The following metadata items are included:

- `database.doi`: The digital object identifier of the database (the
  "Concept DOI" on [Zenodo](https://zenodo.org/)). This DOI always
  resolves to the latest database version.

- `documentation.url`: URL of the database documentation entry on the
  [Metapsy Documentation page](https://docs.metapsy.org/databases/).

- `github.repo.url`: URL of the GitHub repository in the state in which
  this version was released.

- `last.search`: Date of the last literature search.

- `last.updated`: Date of the last database update (release).

- `license`: License of the database.

- `repository.download.url`: Link to download the entire database from
  Zenodo.

- `title`: Title of the database (including its version).

- `variable.description`: Description of the variables included in the
  dataset.

- `version`: Version of the database.

- `version.doi`: DOI associated with the specific version of the
  database. In contrast to the `database.doi`, this identifier always
  links to this specific version.

The returned
[`R6::R6Class()`](https://r6.r-lib.org/reference/R6Class.html) object
also contains a few helpful functions, which can be called directly from
the object, e.g. `d$openDocumentation()`:

- `downloadZip()`: Downloads the database (including metadata) as a .zip
  file from its Zenodo repository.

- `openDocumentation()`: Opens the database documentation entry on the
  [Metapsy Documentation page](https://docs.metapsy.org/databases/).

- `openGitRepo()`: Opens the GitHub repository of the database in the
  state of its release.

- `returnMetadata()`: Returns all metadata stored in the
  `metapsyDatabase` R6 object as a `list`.

- `variableDescription()`: Prints a description of all variables in the
  database to the R console.

If `include.metadata` is `FALSE`, the function returns the dataset as a
simple `data.frame`.

## Details

Columns of the dataset are returned as numbers if all values in them are
numbers (written with a decimal comma or a decimal point). All other
columns, for example those with entries such as `6 to 8`, are returned
as text. Identifiers such as `study` or `doi` are always returned as
text.

The metadata are retrieved from Zenodo. If Zenodo is not available, the
function uses a copy at [docs.metapsy.org](https://docs.metapsy.org),
which is updated with each release. The data themselves are always
downloaded from GitHub.

The function can work with or without a Zenodo API access token. While a
token is not required, setting one provides several benefits:

- **Higher rate limits**: Authenticated requests can fetch up to 100
  records per page, compared to 25 records per page for unauthenticated
  requests. This significantly speeds up data retrieval for databases
  with many versions.

- **Reduced rate limiting**: Authenticated requests are less likely to
  hit Zenodo's rate limits, especially when fetching multiple pages of
  results.

- **Automatic pagination**: The function automatically handles
  pagination to retrieve all versions, but this is faster with a token
  due to larger page sizes.

If no token is set, the function asks if you want to set one; you can
also continue without a token. You can set or update your token at any
time using [`updateZenodoAccessToken()`](updateZenodoAccessToken.md).

To create a Zenodo API access token:

1.  Log into your Zenodo account.

2.  Visit [this
    page](https://zenodo.org/account/settings/applications/tokens/new/).

3.  Create a new personal access token.

4.  Copy the token and use
    [`updateZenodoAccessToken()`](updateZenodoAccessToken.md) to save
    it.

The token will be saved to your `.Renviron` file for permanent storage
across R sessions. The function checks the token each time it is used.
Tokens that turn out to be invalid or expired are removed, also from the
`.Renviron` file.

## See also

[`listData`](listData.md),
[`updateZenodoAccessToken`](updateZenodoAccessToken.md)

## Author

Mathias Harrer <m.harrer@vu.nl>

## Examples

``` r
if (FALSE) { # \dontrun{
# List all available databases
listData()

# Get latest version of the 'depression-psyctr' database
d <- getData("depression-psyctr")

# Get version 24.0.2 of the 'depression-psyctr' database
d <- getData("depression-psyctr", "24.0.2")

# Show variable description
d$variableDescription()

# Open online documentation
d$openDocumentation()

# Analyze using metapsyTools
library(metapsyTools)
runMetaAnalysis(d)
} # }
```
