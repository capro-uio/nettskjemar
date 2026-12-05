# Save Nettskjema attachments to file

The Nettskjema forms has an option to upload attachments with forms.
These can be retrieved by this function. Recommended workflow is to
first call
[`ns_list_submission_attachments`](ns_list_submission_attachments.md),
and use the output of this to pass along to the function. This function
is called by [`ns_get_form_attachments`](ns_get_form_attachments.md),
but you can use it to define your own output file names.

## Usage

``` r
ns_get_attachment(attachment_id, path = NULL)
```

## Arguments

- attachment_id:

  integer. Unique ID of attachment, as found in the submission data.

- path:

  Character. Location to save the file.

## Value

httr2-response. saves attachment to file.

## Examples

``` r
if (FALSE) { # \dontrun{
#submission_id <- c(22222, 1232, 21555)
#attach_dt <- ns_list_submission_attachments(submission_id)
#ns_save_attachment(path = attach_dt$path, output = attach_dt$standardized)
} # }
```
