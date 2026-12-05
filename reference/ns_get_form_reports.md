# Download files associated with a form

Each Nettskjema form has several auxiliary forms that can be retrieved.

## Usage

``` r
ns_get_form_reports(
  form_id,
  type = c("csv", "excel", "spss"),
  path = report_path(form_id, type)
)
```

## Arguments

- form_id:

  integer. Number of the form to retrieve

- type:

  Character. Either "csv", "excel" or "spss".

- path:

  Character. Full path to where the downloaded file should be saved.
  Defaults to current directory with correct extension.

## Value

httr2-response

## Examples

``` r
if (FALSE) { # \dontrun{
ns_get_form_reports(123823, type="csv")
ns_get_form_reports(123823, type="excel")
ns_get_form_reports(123823, type="spss")
} # }
```
