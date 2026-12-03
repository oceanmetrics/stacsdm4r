# Draft an ODMAP protocol from a STAC document

Fills the elements of the ODMAP protocol that the crosswalk maps to
fields the document carries, so a producer starts the protocol from what
the catalog already says instead of from an empty form. Elements the
extension does not cover stay empty: the draft is a start, not a
finished protocol.

## Usage

``` r
sdm_odmap_draft(item, path = NULL)
```

## Arguments

- item:

  Item (or Collection) as a list, or its path or URL

- path:

  CSV file to write, in the layout the ODMAP application imports
  (`section`, `subsection`, `element`, `Value`); `NULL` (default) writes
  nothing

## Value

data frame with `section`, `subsection`, `element`, `element_id`,
`value` (`NA` where the document has nothing), `match` and `optional`

## Examples

``` r
draft <- sdm_odmap_draft(sdm_example("item-gam-diagnostics.json"))
draft[!is.na(draft$value), c("element", "value")][1:5, ]
#>           element
#> 1     Study title
#> 2    Author names
#> 5 Model objective
#> 6   Target output
#> 7     Focal Taxon
#>                                                                                                                                                                                                                                                                         value
#> 1                                                                                                                                                                                                              Probability of occurrence of Gadus morhua (Atlantic cod), 2019
#> 2                                                                                                                             sdm:source_authority: Example Marine Institute; sci:citation: Example Marine Institute (2026). Illustrative distribution model of Atlantic cod.
#> 5 Illustrative presence-absence generalized additive model fitted to bottom-trawl survey hauls and predicted for one calendar year. Shows the v1.1.0 predictor, evaluation, diagnostics, uncertainty, observation, effort and report conventions. All hrefs are placeholders.
#> 6                                                                                                                                                                                                                                                                 probability
#> 7                                                                                                                                                                                                                                                 Gadus morhua (Atlantic cod)
```
