## Resubmission 2026-12-19

This is a resubmission. In this version I have:

* Updated the email associated with main author Andrew Ghazi from andrew_ghazi@hms.harvard.edu to ghazi.research@gmail.com
* Made slight changes to the test scripts + data to diminish false positives
* Fixed a rare warning related to zero length arrows
* incremented the version number to 0.1.3

The package's functionality is unchanged.

## R CMD check results

R CMD check yields 1 NOTE:

* checking CRAN incoming feasibility ... [3s/19s] NOTE
Maintainer: ‘Andrew Ghazi <ghazi.research@gmail.com>’

New maintainer:
  Andrew Ghazi <ghazi.research@gmail.com>
Old maintainer(s):
  Andrew Ghazi <andrew_ghazi@hms.harvard.edu>
  
This email change is intended.

* Certain flags to R CMD check may issue a NOTE flagging four words in the 
    Description field of DESCRIPTION as possibly misspelled: Gansner, Schoch, 
    et, and al. I double-checked and these are all spelled correctly. 

## revdepcheck results

There are currently no downstream dependencies for this package.
