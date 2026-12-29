## Submission

This is a new release. An earlier version (0.1.0) was in the incoming queue in
November 2026 and was withdrawn at my request, together with my other packages.

## Test environments

* Local: Windows 11 x64, R 4.6.2 ucrt.
* GitHub Actions: Ubuntu (R devel, release and oldrel-1), Windows and macOS
  (release).

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.

Possibly misspelled words in DESCRIPTION, if reported, are proper names or the
name of the field: Cabanac, Labbe, Magazinov, Heathers, Scientometrics.

## Notes

* Only `fs_collect_openalex()`, `fs_collect_trials()`, `fs_add_review_dates()`,
  `fs_add_full_text()`, `fs_check_references()`, `fs_check_links()` and
  `fs_check_article(online = TRUE)` use the internet, and only when the user
  calls them. Their examples are in
  `\donttest{}`, check for a connection and do not fail without one. Tests never use the network.
* `fs_simulate()` takes the seed as an argument and restores the user's random
  number state on exit.
* All example data are synthetic; names, journals and DOIs are fictitious.
* Functions write only to the path given by the user; examples and tests, only
  to `tempdir()`.
