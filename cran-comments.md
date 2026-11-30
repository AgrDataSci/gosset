<!-- Before submitting, confirm the win-builder, local and revdepcheck results below and edit them if they differ. -->

## Patch release

This release, 2.0.1, updates the example dataset `cassava`. It adds 
four survey variables, corrects the state prefixes of the Nigerian 
records and documents the data source and licence.

`kendallTau_permute()` no longer uses `parallel::mclapply()` with all 
but one core, which failed on Windows. parallel is removed from Imports.

## Test environments

* GitHub Actions, ubuntu-latest, macos-latest and windows-latest, R release
* win-builder, R-devel
* local, R release

## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependencies

Checked with revdepcheck. No new problems.
