# Get Nettskjema attachments for a submission

Each unique submission ID in Nettskjema may have some attachments. This
function saves all attachments associated with a submission ID.

## Usage

``` r
ns_get_submission_attachments(
  submission_id,
  filenames = "standardized",
  output_dir = paste0("./", submission_id)
)
```

## Arguments

- submission_id:

  integer. Unique identifier of a specific Nettskjema submission.

- filenames:

  Character of either 'standardized' (default) or 'original' indicating
  which file names to use.

- output_dir:

  directory to output the files to

## Value

a data.frame with information on attachments available, files written to
path

## Examples

``` r
if (FALSE) { # \dontrun{
submission_id <- 22222
ns_get_submission_attachments(submission_id)
ns_get_submission_attachments(submission_id, "original")

} # }
```
