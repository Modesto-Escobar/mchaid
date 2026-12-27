## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Test environments

* Local Windows 11 x64, R-devel (2026-12-26 r91163 ucrt): `R CMD check --as-cran`, with the suggested packages
  and also with `_R_CHECK_DEPENDS_ONLY_=true`.
* Local Windows 11 x64, R 4.6.1: `R CMD check --as-cran`.

## Comments for the reviewers

* Words of DESCRIPTION that may be reported as misspelled (CHAID, AID, Biggs, Bonferroni, de Ville, Kass, Suen) are the names of the methods and of their authors.
* `inst/www/d3.min.js` is a subset of D3 v5.16.0 (BSD 3-Clause), the same file that the CRAN package 'rD3plot' ships. Its sources are in [https://github.com/d3/d3](https://github.com/d3/d3). Its author and the copyright holder of the Roboto font (Apache License 2.0) are listed in Authors@R; see `inst/www/NOTICE.md`.
