# Reviewer Object

Who reviewed a surface, for
[`sdm_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_review.md).
A STAC document is public, so a reviewer is named by a persistent
identifier and never by a contact detail: an `@` in any of the three
fields is refused (as the schema refuses it), and `id` must be an
`http(s)` URL. The publisher keeps the contact details it collected with
the review outside the catalog; a reviewer who wants to be found
publishes their own contact on their ORCID or OceanExpert profile. A
reviewer who does not want to be named is recorded by a publisher-issued
`id` alone.

## Usage

``` r
sdm_reviewer(name = NULL, id = NULL, affiliation = NULL)
```

## Arguments

- name:

  name as the reviewer wants it shown

- id:

  persistent identifier of the reviewer as an `http(s)` URL: an ORCID iD
  (`"https://orcid.org/0000-0002-1825-0097"`), an OceanExpert profile
  URL, or a URL the publisher issues

- affiliation:

  organisation of the reviewer

## Value

a named list with at least one of `name`, `id`, `affiliation`

## Examples

``` r
sdm_reviewer("Josiah Carberry", "https://orcid.org/0000-0002-1825-0097",
  "Example Marine Institute")
#> $name
#> [1] "Josiah Carberry"
#> 
#> $id
#> [1] "https://orcid.org/0000-0002-1825-0097"
#> 
#> $affiliation
#> [1] "Example Marine Institute"
#> 
sdm_reviewer(id = "https://example.org/reviewers/r-0042")
#> $id
#> [1] "https://example.org/reviewers/r-0042"
#> 
```
