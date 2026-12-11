# recordcleanR

<!-- badges: start -->

<!-- badges: end -->

The goal of `recordcleanR` is to checks observations of taxa in the UK, allowing users to identify records that may require closer attention. It does this by providing a link to the Record Cleaner Service using an API.

Records are formed from the following fields:

- Taxon name or taxon version key

- Observation date

- Spatial reference (grid reference or lat/long)

- Stage

- Vice-county

Stage and vice-county are not required to run Record Cleaner, however they increase the number of checks that can be run on your data.

The Record Cleaner Service performs two types of check:

### Validation

Validation checks that the format of your records is correct. It will then return the data in the a standard format. It flags records that fail the following tests:

- Is the taxon name or taxon version key on the [UK Species Inventory](https://www.nhm.ac.uk/our-science/data/uk-species/index "UKSI")?

- Is the date (or date range) a valid date in a [recognised format](https://biologicalrecordscentre.github.io/record-cleaner-service/validate/date.html)?

- Is the spatial reference in a standard format?

- If a vice county is provided, does it match the spatial reference?

### Verification

Verification checks that your records are consistent with known information about the species. Failing a verification check does not mean that the record is incorrect, but it might require additional scrutiny to assess its accuracy. Record Cleaner assesses external consistency by checking your record against rulesets created by recording schemes, using expert-verified records from the scheme datasets. The following checks are carried out:

- ID difficulty: How difficult is the species to identify?

- Phenology: Is the record within the period of the year the species can be seen in?

- Distribution: Is the provided spatial reference within the 10 km grid reference of a previous verified record (or near to a previous record)?

- Period: Is the record from before the species was known to be present in the UK, or after the species was believed to be regionally extinct?

- Additional: Is there another reason that records of the species should be checked more closely (such as being on a Red List or otherwise rare).

ID difficulty and Phenology are stage-specific, so will return different results depending on the life stage of the species in the record.

## Accessing the Record Cleaner Service through recordcleanR

At the moment, the API performs best when sent batches of up to 100 records. We are working on updating the server to accommodate larger requests, but until this point it is best to batch your data and send it to the API in sections. 

As Record Cleaner runs through an API, to use the package you will need a username and password. You can get these by contacting brc\@ceh.ac.uk.

### Installation

You can install the development version of `recordcleanR` with this code:

``` R
devtools::install_github("BiologicalRecordsCentre/recordcleanR")

library(recordcleanR)
```
