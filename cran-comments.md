## Submission

This is a new submission of enoeR 0.1.0.

enoeR downloads public microdata of Mexico's labour force survey (ENOE)
from the website of INEGI, Mexico's national statistics office, joins its
tables, builds the survey's rotating panel and estimates labour-state
transitions.

## Examples that are not run

* `enoe_load()` and `enoe_list()` keep their examples in `\dontrun{}`: each
  quarter is a ZIP file of tens of MB downloaded from INEGI, so the examples
  take minutes and depend on a third-party server.
* All other exported functions have runnable examples that use `enoe_toy`, a
  small synthetic object (about 4 KB, documented as not real data) with the
  same structure as the downloaded data, so they run offline in seconds.
* `inegi_series()` and `enoe_reference()` need a personal INEGI API token
  (read from the `INEGI_TOKEN` environment variable) and have no examples.

## Internet resources

Functions that download data fail with an informative error of class
`enoe_download_error` when INEGI cannot be reached. Tests and examples do
not access the internet. Files are written only to `tempdir()`.

## R CMD check results

<!-- Fill in after the final runs -->
Local (Windows 11, R 4.5.2) and win-builder (R-devel):

0 errors | 0 warnings | 1 note

* This is a new release.
