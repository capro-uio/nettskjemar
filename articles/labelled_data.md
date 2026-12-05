# Enhanced Workflow with Labelled Data

## Introduction to using Labelled data

Labelled data is a type of dataset where variables or their values
contain additional metadata. These datasets, common in tools like SPSS
or Stata, allow for better understanding and documentation of variables.

The [haven](https://haven.tidyverse.org) package in R is specifically
designed for working with such datasets. It enhances metadata handling
by allowing you to embed variable and value labels directly into your
data.

In this vignette, we’ll explore how labelled data works, leveraging key
[haven](https://haven.tidyverse.org) package functionalities to extract,
inspect, and manipulate labels.

## Getting labelled data from nettskjemar

``` r

library(nettskjemar)

# Replace this with your form ID
formid <- 123823

data <- ns_get_data(formid)
data
#>   formid $submission_id                  $created       freetext radio
#> 1 123823       27685292 2023-06-01T20:57:15+02:00      some text     1
#> 2 123823       27685302 2023-06-01T20:58:33+02:00 another answer    -1
#> 3 123823       27685319 2023-06-01T20:59:50+02:00                   -1
#>   checkbox.questionnaires checkbox.events checkbox.logs dropdown
#> 1                       1               1             0        4
#> 2                       0               0             1        9
#> 3                       1               1             1        4
#>   radio_matrix.grants radio_matrix.lecture radio_matrix.email
#> 1                   1                    2                  2
#> 2                   3                    3                  1
#> 3                   1                    1                  1
#>   checkbox_matrix.1.IT checkbox_matrix.1.colleague checkbox_matrix.1.admin
#> 1                    1                           1                       0
#> 2                    0                           0                       0
#> 3                    0                           1                       0
#>   checkbox_matrix.1.union checkbox_matrix.1.internet checkbox_matrix.2.IT
#> 1                       0                          0                    0
#> 2                       0                          1                    0
#> 3                       0                          1                    1
#>   checkbox_matrix.2.colleague checkbox_matrix.2.admin checkbox_matrix.2.union
#> 1                           0                       1                       0
#> 2                           0                       1                       1
#> 3                           1                       1                       1
#>   checkbox_matrix.2.internet       date  time         datetime number_decimal
#> 1                          0 2023-06-01 12:00 2023-06-12T13:33            4.5
#> 2                          0 2023-02-07 14:45 2024-02-15T08:55            2.2
#> 3                          0 2022-09-28 05:11 2022-03-03T07:29           10.0
#>   number_integer slider attachment_1 attachment_2 $answer_time_ms
#> 1           77.0      3    sølvi.png                        74630
#> 2           45.0      1               marius.jpeg           71313
#> 3           98.0      9                                     70230
```

Here we have our example data, displayed as a standard data.frame. There
is nothing particularly special about it. To continue, we also need to
download the form codebook, as we need this to add the labels.

``` r

cb <- ns_get_codebook(formid)
cb
#>    element_no    element_type                element_code
#> 1           1         HEADING                        <NA>
#> 2           2            TEXT                        <NA>
#> 3           3           IMAGE                        <NA>
#> 4           4      PAGE_BREAK                        <NA>
#> 5           5        QUESTION                    freetext
#> 6           6           RADIO                       radio
#> 7           6           RADIO                       radio
#> 8           7        CHECKBOX     checkbox.questionnaires
#> 9           7        CHECKBOX             checkbox.events
#> 10          7        CHECKBOX               checkbox.logs
#> 11          8          SELECT                    dropdown
#> 12          8          SELECT                    dropdown
#> 13          9    MATRIX_RADIO         radio_matrix.grants
#> 14          9    MATRIX_RADIO         radio_matrix.grants
#> 15          9    MATRIX_RADIO         radio_matrix.grants
#> 16          9    MATRIX_RADIO        radio_matrix.lecture
#> 17          9    MATRIX_RADIO        radio_matrix.lecture
#> 18          9    MATRIX_RADIO        radio_matrix.lecture
#> 19          9    MATRIX_RADIO          radio_matrix.email
#> 20          9    MATRIX_RADIO          radio_matrix.email
#> 21          9    MATRIX_RADIO          radio_matrix.email
#> 22         10 MATRIX_CHECKBOX        checkbox_matrix.1.IT
#> 23         10 MATRIX_CHECKBOX checkbox_matrix.1.colleague
#> 24         10 MATRIX_CHECKBOX     checkbox_matrix.1.admin
#> 25         10 MATRIX_CHECKBOX     checkbox_matrix.1.union
#> 26         10 MATRIX_CHECKBOX  checkbox_matrix.1.internet
#> 27         10 MATRIX_CHECKBOX        checkbox_matrix.2.IT
#> 28         10 MATRIX_CHECKBOX checkbox_matrix.2.colleague
#> 29         10 MATRIX_CHECKBOX     checkbox_matrix.2.admin
#> 30         10 MATRIX_CHECKBOX     checkbox_matrix.2.union
#> 31         10 MATRIX_CHECKBOX  checkbox_matrix.2.internet
#> 32         11            DATE                        date
#> 33         12            DATE                        time
#> 34         13            DATE                    datetime
#> 35         14          NUMBER              number_decimal
#> 36         15          NUMBER              number_integer
#> 37         16    LINEAR_SCALE                      slider
#> 38         17      ATTACHMENT                attachment_1
#> 39         18      ATTACHMENT                attachment_2
#>                                                                               element_text
#> 1                                         Let talk about Nettskjema! This is a subheading!
#> 2                                                                                     <NA>
#> 3                                                                                     <NA>
#> 4                                                                                     <NA>
#> 5  This is a question about something super important, where the user can input free text.
#> 6                                                        How happy are we with Nettskjema?
#> 7                                                        How happy are we with Nettskjema?
#> 8                                                  What do we use it for?:: Questionnaires
#> 9                                                  What do we use it for?:: Event sign-ups
#> 10                                                   What do we use it for?:: Data logging
#> 11                                                     Who is responsible with Nettskjema?
#> 12                                                     Who is responsible with Nettskjema?
#> 13                               In the last month I have: written some grant applications
#> 14                               In the last month I have: written some grant applications
#> 15                               In the last month I have: written some grant applications
#> 16                                                In the last month I have: held a lecture
#> 17                                                In the last month I have: held a lecture
#> 18                                                In the last month I have: held a lecture
#> 19                                             In the last month I have: sent some e-mails
#> 20                                             In the last month I have: sent some e-mails
#> 21                                             In the last month I have: sent some e-mails
#> 22                                      In the last year, I have :: sought help from :: IT
#> 23                             In the last year, I have :: sought help from :: A colleague
#> 24                          In the last year, I have :: sought help from :: Administration
#> 25                                   In the last year, I have :: sought help from :: Union
#> 26                                In the last year, I have :: sought help from :: Internet
#> 27                                 In the last year, I have :: received e-mails from :: IT
#> 28                        In the last year, I have :: received e-mails from :: A colleague
#> 29                     In the last year, I have :: received e-mails from :: Administration
#> 30                              In the last year, I have :: received e-mails from :: Union
#> 31                           In the last year, I have :: received e-mails from :: Internet
#> 32                                                                    Choose a random date
#> 33                                                               now choose a random time!
#> 34                                                          Lastly choose a date AND time!
#> 35                                                         Pick a number between 0 and 10!
#> 36                                                     Choose an integer between 0 and 100
#> 37                                                           Choose a point on the slider!
#> 38                                                                     Upload a fun image!
#> 39                                                                  This is an attachment2
#>                                                                                  element_desc
#> 1                                                                                        <NA>
#> 2  <p>This is some text in the form, not a question but a descriptive text.</p>\n\n<p> </p>\n
#> 3                                                                                        <NA>
#> 4                                                                                        <NA>
#> 5    <p>With a description field giving details on what should be answered.</p>\n\n<p> </p>\n
#> 6                                 <p>This is a question with radio buttons.</p>\n\n<p> </p>\n
#> 7                                 <p>This is a question with radio buttons.</p>\n\n<p> </p>\n
#> 8         <p>This is a checkbox question, where respondents can choose several options.</p>\n
#> 9         <p>This is a checkbox question, where respondents can choose several options.</p>\n
#> 10        <p>This is a checkbox question, where respondents can choose several options.</p>\n
#> 11                                               <p>This is a dropdown list</p>\n\n<p> </p>\n
#> 12                                               <p>This is a dropdown list</p>\n\n<p> </p>\n
#> 13                                                                                       <NA>
#> 14                                                                                       <NA>
#> 15                                                                                       <NA>
#> 16                                                                                       <NA>
#> 17                                                                                       <NA>
#> 18                                                                                       <NA>
#> 19                                                                                       <NA>
#> 20                                                                                       <NA>
#> 21                                                                                       <NA>
#> 22                                                                                       <NA>
#> 23                                                                                       <NA>
#> 24                                                                                       <NA>
#> 25                                                                                       <NA>
#> 26                                                                                       <NA>
#> 27                                                                                       <NA>
#> 28                                                                                       <NA>
#> 29                                                                                       <NA>
#> 30                                                                                       <NA>
#> 31                                                                                       <NA>
#> 32                                                    <p>Choose whatever date you want!</p>\n
#> 33                                                                     <p> </p>\n\n<p> </p>\n
#> 34                                                                     <p> </p>\n\n<p> </p>\n
#> 35                                                       <p>with description</p>\n\n<p></p>\n
#> 36                                                          <p>as an integer</p>\n\n<p></p>\n
#> 37                                                                                       <NA>
#> 38                                                                     <p> </p>\n\n<p> </p>\n
#> 39                                                       <p>with description</p>\n\n<p></p>\n
#>    subelement_seq    answer_text    answer_code answer_seq
#> 1              NA           <NA>           <NA>         NA
#> 2              NA           <NA>           <NA>         NA
#> 3              NA           <NA>           <NA>         NA
#> 4              NA           <NA>           <NA>         NA
#> 5              NA           <NA>           <NA>         NA
#> 6              NA    Very happy!              1          1
#> 7              NA  Very unhappy!             -1          2
#> 8              NA Questionnaires questionnaires          1
#> 9              NA Event sign-ups         events          2
#> 10             NA   Data logging           logs          3
#> 11             NA            UiO              4          1
#> 12             NA        OsloMet              9          2
#> 13              1            yes              1          1
#> 14              1             no              2          2
#> 15              1 not applicable              3          3
#> 16              2            yes              1          1
#> 17              2             no              2          2
#> 18              2 not applicable              3          3
#> 19              3            yes              1          1
#> 20              3             no              2          2
#> 21              3 not applicable              3          3
#> 22              1             IT             IT          1
#> 23              1    A colleague      colleague          2
#> 24              1 Administration          admin          3
#> 25              1          Union          union          4
#> 26              1       Internet       internet          5
#> 27              2             IT             IT          1
#> 28              2    A colleague      colleague          2
#> 29              2 Administration          admin          3
#> 30              2          Union          union          4
#> 31              2       Internet       internet          5
#> 32             NA           <NA>           <NA>         NA
#> 33             NA           <NA>           <NA>         NA
#> 34             NA           <NA>           <NA>         NA
#> 35             NA           <NA>           <NA>         NA
#> 36             NA           <NA>           <NA>         NA
#> 37             NA           <NA>           <NA>         NA
#> 38             NA           <NA>           <NA>         NA
#> 39             NA           <NA>           <NA>         NA
```

To add the labels, we use the `ns_add_labels` function, using both the
unlabelled data and the codebook.

``` r

lab_data <- data |>
  ns_add_labels(cb)

lab_data
#>   formid $submission_id                  $created       freetext radio
#> 1 123823       27685292 2023-06-01T20:57:15+02:00      some text     1
#> 2 123823       27685302 2023-06-01T20:58:33+02:00 another answer    -1
#> 3 123823       27685319 2023-06-01T20:59:50+02:00                   -1
#>   checkbox.questionnaires checkbox.events checkbox.logs dropdown
#> 1                       1               1             0        4
#> 2                       0               0             1        9
#> 3                       1               1             1        4
#>   radio_matrix.grants radio_matrix.lecture radio_matrix.email
#> 1                   1                    2                  2
#> 2                   3                    3                  1
#> 3                   1                    1                  1
#>   checkbox_matrix.1.IT checkbox_matrix.1.colleague checkbox_matrix.1.admin
#> 1                    1                           1                       0
#> 2                    0                           0                       0
#> 3                    0                           1                       0
#>   checkbox_matrix.1.union checkbox_matrix.1.internet checkbox_matrix.2.IT
#> 1                       0                          0                    0
#> 2                       0                          1                    0
#> 3                       0                          1                    1
#>   checkbox_matrix.2.colleague checkbox_matrix.2.admin checkbox_matrix.2.union
#> 1                           0                       1                       0
#> 2                           0                       1                       1
#> 3                           1                       1                       1
#>   checkbox_matrix.2.internet       date  time         datetime number_decimal
#> 1                          0 2023-06-01 12:00 2023-06-12T13:33            4.5
#> 2                          0 2023-02-07 14:45 2024-02-15T08:55            2.2
#> 3                          0 2022-09-28 05:11 2022-03-03T07:29           10.0
#>   number_integer slider attachment_1 attachment_2 $answer_time_ms
#> 1           77.0      3    sølvi.png                        74630
#> 2           45.0      1               marius.jpeg           71313
#> 3           98.0      9                                     70230
```

You will notice that this does on the surface look completely normal,
with no added extras. Inspecting the data with the `str` function will
however expose what lies beneath the surface.

``` r

str(data)
#> 'data.frame':    3 obs. of  31 variables:
#>  $ formid                     : num  123823 123823 123823
#>  $ $submission_id             : int  27685292 27685302 27685319
#>  $ $created                   : chr  "2023-06-01T20:57:15+02:00" "2023-06-01T20:58:33+02:00" "2023-06-01T20:59:50+02:00"
#>  $ freetext                   : chr  "some text" "another answer" ""
#>  $ radio                      : int  1 -1 -1
#>  $ checkbox.questionnaires    : int  1 0 1
#>  $ checkbox.events            : int  1 0 1
#>  $ checkbox.logs              : int  0 1 1
#>  $ dropdown                   : int  4 9 4
#>  $ radio_matrix.grants        : int  1 3 1
#>  $ radio_matrix.lecture       : int  2 3 1
#>  $ radio_matrix.email         : int  2 1 1
#>  $ checkbox_matrix.1.IT       : int  1 0 0
#>  $ checkbox_matrix.1.colleague: int  1 0 1
#>  $ checkbox_matrix.1.admin    : int  0 0 0
#>  $ checkbox_matrix.1.union    : int  0 0 0
#>  $ checkbox_matrix.1.internet : int  0 1 1
#>  $ checkbox_matrix.2.IT       : int  0 0 1
#>  $ checkbox_matrix.2.colleague: int  0 0 1
#>  $ checkbox_matrix.2.admin    : int  1 1 1
#>  $ checkbox_matrix.2.union    : int  0 1 1
#>  $ checkbox_matrix.2.internet : int  0 0 0
#>  $ date                       : chr  "2023-06-01" "2023-02-07" "2022-09-28"
#>  $ time                       : chr  "12:00" "14:45" "05:11"
#>  $ datetime                   : chr  "2023-06-12T13:33" "2024-02-15T08:55" "2022-03-03T07:29"
#>  $ number_decimal             : chr  "4.5" "2.2" "10.0"
#>  $ number_integer             : chr  "77.0" "45.0" "98.0"
#>  $ slider                     : int  3 1 9
#>  $ attachment_1               : chr  "sølvi.png" "" ""
#>  $ attachment_2               : chr  "" "marius.jpeg" ""
#>  $ $answer_time_ms            : int  74630 71313 70230
str(lab_data)
#> Classes 'ns-data' and 'data.frame':  3 obs. of  31 variables:
#>  $ formid                     : num  123823 123823 123823
#>  $ $submission_id             : int  27685292 27685302 27685319
#>  $ $created                   : chr  "2023-06-01T20:57:15+02:00" "2023-06-01T20:58:33+02:00" "2023-06-01T20:59:50+02:00"
#>  $ freetext                   : 'character' chr  "some text" "another answer" ""
#>   ..- attr(*, "label")= chr "This is a question about something super important, where the user can input free text."
#>   ..- attr(*, "ns_type")= chr "QUESTION"
#>  $ radio                      : 'haven_labelled' int  1 -1 -1
#>   ..- attr(*, "labels")= Named int [1:2] 1 -1
#>   .. ..- attr(*, "names")= chr [1:2] "Very happy!" "Very unhappy!"
#>   ..- attr(*, "label")= chr "How happy are we with Nettskjema?"
#>   ..- attr(*, "ns_type")= chr "RADIO"
#>  $ checkbox.questionnaires    : 'haven_labelled' int  1 0 1
#>   ..- attr(*, "labels")= Named chr "questionnaires"
#>   .. ..- attr(*, "names")= chr "Questionnaires"
#>   ..- attr(*, "label")= chr "What do we use it for?:: Questionnaires"
#>   ..- attr(*, "ns_type")= chr "CHECKBOX"
#>  $ checkbox.events            : 'haven_labelled' int  1 0 1
#>   ..- attr(*, "labels")= Named chr "events"
#>   .. ..- attr(*, "names")= chr "Event sign-ups"
#>   ..- attr(*, "label")= chr "What do we use it for?:: Event sign-ups"
#>   ..- attr(*, "ns_type")= chr "CHECKBOX"
#>  $ checkbox.logs              : 'haven_labelled' int  0 1 1
#>   ..- attr(*, "labels")= Named chr "logs"
#>   .. ..- attr(*, "names")= chr "Data logging"
#>   ..- attr(*, "label")= chr "What do we use it for?:: Data logging"
#>   ..- attr(*, "ns_type")= chr "CHECKBOX"
#>  $ dropdown                   : 'haven_labelled' int  4 9 4
#>   ..- attr(*, "labels")= Named int [1:2] 4 9
#>   .. ..- attr(*, "names")= chr [1:2] "UiO" "OsloMet"
#>   ..- attr(*, "label")= chr "Who is responsible with Nettskjema?"
#>   ..- attr(*, "ns_type")= chr "SELECT"
#>  $ radio_matrix.grants        : 'haven_labelled' int  1 3 1
#>   ..- attr(*, "labels")= Named int [1:3] 1 2 3
#>   .. ..- attr(*, "names")= chr [1:3] "yes" "no" "not applicable"
#>   ..- attr(*, "label")= chr "In the last month I have: written some grant applications"
#>   ..- attr(*, "ns_type")= chr "MATRIX_RADIO"
#>  $ radio_matrix.lecture       : 'haven_labelled' int  2 3 1
#>   ..- attr(*, "labels")= Named int [1:3] 1 2 3
#>   .. ..- attr(*, "names")= chr [1:3] "yes" "no" "not applicable"
#>   ..- attr(*, "label")= chr "In the last month I have: held a lecture"
#>   ..- attr(*, "ns_type")= chr "MATRIX_RADIO"
#>  $ radio_matrix.email         : 'haven_labelled' int  2 1 1
#>   ..- attr(*, "labels")= Named int [1:3] 1 2 3
#>   .. ..- attr(*, "names")= chr [1:3] "yes" "no" "not applicable"
#>   ..- attr(*, "label")= chr "In the last month I have: sent some e-mails"
#>   ..- attr(*, "ns_type")= chr "MATRIX_RADIO"
#>  $ checkbox_matrix.1.IT       : 'haven_labelled' int  1 0 0
#>   ..- attr(*, "labels")= Named chr "IT"
#>   .. ..- attr(*, "names")= chr "IT"
#>   ..- attr(*, "label")= chr "In the last year, I have :: sought help from :: IT"
#>   ..- attr(*, "ns_type")= chr "MATRIX_CHECKBOX"
#>  $ checkbox_matrix.1.colleague: 'haven_labelled' int  1 0 1
#>   ..- attr(*, "labels")= Named chr "colleague"
#>   .. ..- attr(*, "names")= chr "A colleague"
#>   ..- attr(*, "label")= chr "In the last year, I have :: sought help from :: A colleague"
#>   ..- attr(*, "ns_type")= chr "MATRIX_CHECKBOX"
#>  $ checkbox_matrix.1.admin    : 'haven_labelled' int  0 0 0
#>   ..- attr(*, "labels")= Named chr "admin"
#>   .. ..- attr(*, "names")= chr "Administration"
#>   ..- attr(*, "label")= chr "In the last year, I have :: sought help from :: Administration"
#>   ..- attr(*, "ns_type")= chr "MATRIX_CHECKBOX"
#>  $ checkbox_matrix.1.union    : 'haven_labelled' int  0 0 0
#>   ..- attr(*, "labels")= Named chr "union"
#>   .. ..- attr(*, "names")= chr "Union"
#>   ..- attr(*, "label")= chr "In the last year, I have :: sought help from :: Union"
#>   ..- attr(*, "ns_type")= chr "MATRIX_CHECKBOX"
#>  $ checkbox_matrix.1.internet : 'haven_labelled' int  0 1 1
#>   ..- attr(*, "labels")= Named chr "internet"
#>   .. ..- attr(*, "names")= chr "Internet"
#>   ..- attr(*, "label")= chr "In the last year, I have :: sought help from :: Internet"
#>   ..- attr(*, "ns_type")= chr "MATRIX_CHECKBOX"
#>  $ checkbox_matrix.2.IT       : 'haven_labelled' int  0 0 1
#>   ..- attr(*, "labels")= Named chr "IT"
#>   .. ..- attr(*, "names")= chr "IT"
#>   ..- attr(*, "label")= chr "In the last year, I have :: received e-mails from :: IT"
#>   ..- attr(*, "ns_type")= chr "MATRIX_CHECKBOX"
#>  $ checkbox_matrix.2.colleague: 'haven_labelled' int  0 0 1
#>   ..- attr(*, "labels")= Named chr "colleague"
#>   .. ..- attr(*, "names")= chr "A colleague"
#>   ..- attr(*, "label")= chr "In the last year, I have :: received e-mails from :: A colleague"
#>   ..- attr(*, "ns_type")= chr "MATRIX_CHECKBOX"
#>  $ checkbox_matrix.2.admin    : 'haven_labelled' int  1 1 1
#>   ..- attr(*, "labels")= Named chr "admin"
#>   .. ..- attr(*, "names")= chr "Administration"
#>   ..- attr(*, "label")= chr "In the last year, I have :: received e-mails from :: Administration"
#>   ..- attr(*, "ns_type")= chr "MATRIX_CHECKBOX"
#>  $ checkbox_matrix.2.union    : 'haven_labelled' int  0 1 1
#>   ..- attr(*, "labels")= Named chr "union"
#>   .. ..- attr(*, "names")= chr "Union"
#>   ..- attr(*, "label")= chr "In the last year, I have :: received e-mails from :: Union"
#>   ..- attr(*, "ns_type")= chr "MATRIX_CHECKBOX"
#>  $ checkbox_matrix.2.internet : 'haven_labelled' int  0 0 0
#>   ..- attr(*, "labels")= Named chr "internet"
#>   .. ..- attr(*, "names")= chr "Internet"
#>   ..- attr(*, "label")= chr "In the last year, I have :: received e-mails from :: Internet"
#>   ..- attr(*, "ns_type")= chr "MATRIX_CHECKBOX"
#>  $ date                       : 'character' chr  "2023-06-01" "2023-02-07" "2022-09-28"
#>   ..- attr(*, "label")= chr "Choose a random date"
#>   ..- attr(*, "ns_type")= chr "DATE"
#>  $ time                       : 'character' chr  "12:00" "14:45" "05:11"
#>   ..- attr(*, "label")= chr "now choose a random time!"
#>   ..- attr(*, "ns_type")= chr "DATE"
#>  $ datetime                   : 'character' chr  "2023-06-12T13:33" "2024-02-15T08:55" "2022-03-03T07:29"
#>   ..- attr(*, "label")= chr "Lastly choose a date AND time!"
#>   ..- attr(*, "ns_type")= chr "DATE"
#>  $ number_decimal             : 'numeric' chr  "4.5" "2.2" "10.0"
#>   ..- attr(*, "label")= chr "Pick a number between 0 and 10!"
#>   ..- attr(*, "ns_type")= chr "NUMBER"
#>  $ number_integer             : 'numeric' chr  "77.0" "45.0" "98.0"
#>   ..- attr(*, "label")= chr "Choose an integer between 0 and 100"
#>   ..- attr(*, "ns_type")= chr "NUMBER"
#>  $ slider                     : int  3 1 9
#>   ..- attr(*, "label")= chr "Choose a point on the slider!"
#>   ..- attr(*, "ns_type")= chr "LINEAR_SCALE"
#>  $ attachment_1               : 'character' chr  "sølvi.png" "" ""
#>   ..- attr(*, "label")= chr "Upload a fun image!"
#>   ..- attr(*, "ns_type")= chr "ATTACHMENT"
#>  $ attachment_2               : 'character' chr  "" "marius.jpeg" ""
#>   ..- attr(*, "label")= chr "This is an attachment2"
#>   ..- attr(*, "ns_type")= chr "ATTACHMENT"
#>  $ $answer_time_ms            : int  74630 71313 70230
```

You can see there are lots of label attributes attached to `lab_data`
that are not there in the `data` object. These labels are attached from
the codebook, and provide important context to what the data source
actually is. These hidden features of the data are unlocked when working
with functions from the [{haven}](https://haven.tidyverse.org/) package.

Notice how the metadata (variable and value labels) are now embedded in
the dataset.

## Exploring Labelled Data with `{haven}`

Once your data has been labelled, the
[haven](https://haven.tidyverse.org) package provides functionalities to
inspect and manipulate labels with ease.

### Inspecting Labels

Use
[`var_label()`](https://larmarange.github.io/labelled/reference/var_label.html)
to extract variable-level labels and
[`val_labels()`](https://larmarange.github.io/labelled/reference/val_labels.html)
to extract value-level labels:

``` r

library(labelled)
```

``` r

# Variable labels
var_label(lab_data$freetext)
#> [1] "This is a question about something super important, where the user can input free text."
```

``` r

# Value labels for 'radio'
val_labels(lab_data$radio)
#>   Very happy! Very unhappy! 
#>             1            -1
```

### Modifying Labels

If you need to modify labels, we suggest you do this directly in the
Nettskjema codebook setup. However, if you are working on a form that is
no longer available in Nettskjema, and you have downloaded and saved
both the data and the codebook (or the labelled data), labels can be
modified using [haven](https://haven.tidyverse.org):

``` r

lab_data$freetex
#> [1] "some text"      "another answer" ""              
#> attr(,"label")
#> [1] "This is a question about something super important, where the user can input free text."
#> attr(,"ns_type")
#> [1] "QUESTION"
#> attr(,"class")
#> [1] "character"
# Update variable-level label for 'freetext'
var_label(lab_data$freetext) <- "Important freetext comment"

lab_data$radio
#> <labelled<integer>[3]>: How happy are we with Nettskjema?
#> [1]  1 -1 -1
#> 
#> Labels:
#>  value         label
#>      1   Very happy!
#>     -1 Very unhappy!
# Update value labels for 'radio'
val_labels(lab_data$radio) <- c(Unhappy = -1, Happy = 1)

# Check updated labels
var_label(lab_data$freetext)
#> [1] "Important freetext comment"
val_labels(lab_data$radio)
#> Unhappy   Happy 
#>      -1       1
```

## Benefits of Using Labelled Data

Some key benefits include the following: 1. **Enhanced Documentation**:
Embedding metadata directly in the dataset improves clarity. 2.
**Consistency**: Reduces ambiguity when working across different teams
or systems. 3. **Compatibility**: Facilitates interoperability with
SPSS, Stata, and other statistical software.

For more information, check out the [labelled package
documentation](https://larmarange.github.io/labelled/).
