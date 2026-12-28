# Update Zenodo API Access Token

This function sets or updates your Zenodo API access token. The token is
saved in your `.Renviron` file, so that it is available in all future R
sessions, and is also set for the current session. A token is optional,
but makes [`getData()`](getData.md) faster and less likely to reach
Zenodo's rate limits.

## Usage

``` r
updateZenodoAccessToken(token = NULL)
```

## Arguments

- token:

  `character`. The Zenodo API access token. If `NULL` (default), the
  function will interactively prompt you to enter the token. Tokens can
  be created [on
  Zenodo](https://zenodo.org/account/settings/applications/tokens/new/).

## Value

Invisibly returns `TRUE` if successful, `FALSE` otherwise.

## Details

The function performs the following actions:

- If `token` is `NULL`, prompts you to enter the token

- Strips any quotes from the token if accidentally included

- Saves the token to your `.Renviron` file (located at `~/.Renviron`)

- Updates the token in your current R session

- If a token already exists in `.Renviron`, it will be updated

The token can be used in the current session immediately. Other R
sessions that are already open must be restarted to use it.

Treat your token like a password: do not include it in scripts that you
share.

## See also

[`getData`](getData.md)

## Author

Mathias Harrer <mathias.h.harrer@gmail.com>

## Examples

``` r
if (FALSE) { # \dontrun{
# Update token interactively
updateZenodoAccessToken()

# Update token directly
updateZenodoAccessToken("your_token_here")
} # }
```
