# List Nettskjema attachments for a submission

Each unique submission ID in Nettskjema may have some attachments. These
can be listed using this function, which will provide the information on
where in the Nettskjema API the files are located, their original file
names, and a suggested standardized file names for tidier data output.

## Usage

``` r
ns_list_submission_attachments(submission_id)
```

## Arguments

- submission_id:

  integer. Unique identifier of a specific Nettskjema submission.

## Value

a data.frame with information on attachments available.

## Examples

``` r
if (FALSE) { # \dontrun{
submission_id <- 22222
ns_list_submission_attachments(submission_id)

} # }
```
