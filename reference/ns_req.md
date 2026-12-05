# Basic Nettskjema httr2 request

Sets the API url and access token. This is used for almost all the
functionality in this package. If you want to use endpoints not yet
covered by functions in the package, this is the basis function you can
build from.

## Usage

``` r
ns_req(...)
```

## Arguments

- ...:

  arguments passed to `ns_req_auth`

## Value

`httr2` request

## Examples

``` r
if (FALSE) { # \dontrun{
ns_req() |>
 httr2::req_url_path_append("me") |>
 httr2::req_perform() |>
 httr2::resp_body_json()
} # }
```
