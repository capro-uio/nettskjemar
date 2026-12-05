# Check if form has codebook

Codebook is by default turned off in Nettskjema, but best practices in
handling data is to have it on. This function checks if the codebook of
a form has been activated or not

## Usage

``` r
has_codebook(form_id)
```

## Arguments

- form_id:

  integer. Number of the form to retrieve

## Value

logical is codebook is turned on

## Examples

``` r
has_codebook(123823)
#> [1] TRUE
```
