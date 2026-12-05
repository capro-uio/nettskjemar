# Package index

## Retrieveing data and working with data

Functions for retrieving answers to forms

- [`ns_get_data()`](ns_get_data.md)
  [`ns_get_submissions()`](ns_get_data.md) : Get data from a form
- [`ns_get_submission()`](ns_get_submission.md) : Get an individual
  submission answer
- [`ns_alter_checkbox()`](ns_alter_checkbox.md) : Alter checkbox matrix
  variables in a dataset
- [`ns_add_labels()`](ns_add_labels.md) : Add Labels to Dataset

## Working with the codebooks

Functions for retrieveing and writing codebook information

- [`has_codebook()`](has_codebook.md) : Check if form has codebook
- [`ns_get_codebook()`](ns_get_codebook.md) : Get codebook for a form
- [`ns_write_codebook()`](ns_write_codebook.md) : Write codebook to file

## Finding all meta-data

Functions for retrieveing and writing all meta-data associated with a
form

- [`ns_get_meta()`](ns_get_meta.md) : Get metadata for a form
- [`ns_write_meta()`](ns_write_meta.md) : Write meta-data to file

## Inspecting accessible forms

Functions for finding forms you have access to

- [`ns_get_form_attachments()`](ns_get_form_attachments.md) : Retrieve
  all attachments associated with a Nettskjema
- [`ns_get_form_reports()`](ns_get_form_reports.md) : Download files
  associated with a form
- [`ns_get_forms()`](ns_get_forms.md) : Get all forms you have access to
- [`ns_list_form_attachments()`](ns_list_form_attachments.md) : Retrieve
  all attachments associated with a Nettskjema

## Attachments

Functions for listing and downloading uploaded attachments

- [`ns_get_attachment()`](ns_get_attachment.md) : Save Nettskjema
  attachments to file
- [`ns_get_form_attachments()`](ns_get_form_attachments.md) : Retrieve
  all attachments associated with a Nettskjema
- [`ns_get_submission_attachments()`](ns_get_submission_attachments.md)
  : Get Nettskjema attachments for a submission
- [`ns_list_form_attachments()`](ns_list_form_attachments.md) : Retrieve
  all attachments associated with a Nettskjema
- [`ns_list_submission_attachments()`](ns_list_submission_attachments.md)
  : List Nettskjema attachments for a submission

## User verification and inspection

Functions for authenticating and inspecting the user

- [`ns_has_auth()`](ns_has_auth.md) : Check Environment Variables for
  Nettskjema Authentication
- [`ns_req_auth()`](ns_req_auth.md) : Authenticate Nettskjema request
- [`ns_get_me()`](ns_get_me.md) : Information about the current user
- [`ns_client()`](ns_client.md) : Create an OAuth2 Client for Nettskjema
  API
- [`ns_sitrep()`](ns_sitrep.md) : Nettskjema API Sitrep
- [`ns_get_token()`](ns_get_token.md) : Get Current Nettskjema Access
  Token
- [`ns_validate_client_pattern()`](ns_validate_client_pattern.md)
  [`ns_validate_client_id()`](ns_validate_client_pattern.md)
  [`ns_validate_client_secret()`](ns_validate_client_pattern.md) :
  Validate Nettskjema Client Pattern

## Open online urls

Functions for easy opening of relevant URLs

- [`ns_api_docs()`](ns_api_docs.md) : Access Nettskjema API
  Documentation
- [`ns_create_client()`](ns_create_client.md) : Create a Nettskjema
  Client

## Base request function

Function for creating custom resuests towards the API, used with httr2.

- [`ns_req()`](ns_req.md) : Basic Nettskjema httr2 request
