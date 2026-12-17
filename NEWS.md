# GMPEhaz 0.1.14

## Predictions

* Corrected the CY08 native argument order, Camp03H integer flags, and
  tabulated sigma outputs for BI14.tw.B01 and BI14.tw.C01.
* Reset the Chao2017 magnitude switch on each call to prevent unpredictable
  crustal predictions below magnitude 7.6.
* Removed reads of undefined terms in ASK14, CY14 and regional 2018 BC
  Hydro routines. Disabled directivity contributes zero. Regional BC Hydro
  branches exclude the Cascadia adjustment.
* Restored missing period interpolation for PhungCru17. Aligned the reported
  between-event terms of PhungCru17 and PhungCru18 with their variance equations.
* Protected spectral coefficient tables from in-place modification, handled
  exact knots explicitly and kept Fortran character buffers out of R calls.
* Scalar wrappers reject invalid inputs, including unintended vectors,
  unsupported periods and nonpositive log inputs. CY08 accepts region 0 only.

## Interfaces and documentation

* Added predict_gmpe() for paired scenarios, with separate lnY and median_g.
  Fixed single-row atten2(), plotting and model-specific argument forwarding.
  Its historical lnY field remains linear acceleration in g.
* Reconciled 122 wrappers with the model catalogue. Added common forms,
  model-specific negative codes and ordered argument vectors. Removed the
  unavailable LL08.E04 catalogue entry while retaining its legacy name vector.
* Rewrote examples, added a Traditional Chinese tutorial, model finder,
  citation guidance and tests for all model families.

# GMPEhaz 0.1.13.59

## Package compliance updates

* Fixed `DESCRIPTION`: corrected `Title` and `Description` text, removed deprecated `Maintainer` field,
  moved `lattice` from `Depends` to `Imports`, raised minimum R version to 4.1.0, updated
  `RoxygenNote` to 7.3.2, added `Config/testthat/edition: 3`, removed `| file LICENSE` from
  `License` field.
* Updated all `\url{http://dx.doi.org/...}` and `\url{http://doi.org/...}` documentation tags to
  the `\doi{}` Rd macro (58 occurrences across 30+ source files).
* Fixed repeated documentation typos: `momnet` → `moment`, `fytpe=` → `ftype=`,
  `response spetra` → `response spectra` (across many files).
* Removed invalid `@param libpath` tag from the package-level documentation (`R/GMPEhaz.R`).
* Removed `FIXME` comment block from `src/GMPEhaz_init.c`.
* Added `src/Makevars.win` for Windows build environment support.

## Test suite modernisation (testthat v3)

* Removed deprecated `context()` calls from all test files.
* Replaced `expect_that(length(x), equals(n))` with `expect_length(x, n)` in `test-LL08.R` and
  `test-Chao2017.R`.

## Code quality

* `R/atten2.R`: replaced `plot=F` with `plot=FALSE`, `log=T` with `log=TRUE`.
* `R/atten2.R`: replaced `1:(dim(Data)[1])` with `seq_len(nrow(Data))`.

## CI/CD

* Removed redundant `.github/workflows/r.yml` (superseded by `R-CMD-check.yml`).
