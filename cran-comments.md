## R CMD check results

0 errors | 0 warnings | 0 notes

## Resubmission / CRAN check fix

* Fixed `address_to_coords()` (as well as downstream functions, examples, tests, and vignette) to fail gracefully with an informative `message()` and return `invisible(NULL)` (without throwing errors or warnings) when the Norwegian Mapping Authority's address API (`https://ws.geonorge.no/adresser/v1/`) is unavailable or has changed.
* Removed dependency on `RCurl`, `reshape2`, `purrr`, `stringr`, and `tidyselect`, and optimized road network processing and routing functions (`vegnett_to_R()`, `coords_to_node()`, `coords_to_google()`, `shortest_path_cppRouting()`, `shortest_path_igraph()`, and `path_leaflet()`).
