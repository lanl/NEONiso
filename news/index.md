# Changelog

## NEONiso (development version)

## NEONiso 0.9.0

CRAN release: 2026-11-23

### Performance

Calibration is 21-25% faster on monthly and site-year runs (one to
twelve ONAQ months, all three methods), with bit-identical output, and
peak memory is lower in most cases. Most of the remaining time is spent
in
[`neonUtilities::stackEddy()`](https://rdrr.io/pkg/neonUtilities/man/stackEddy.html).

- [`convert_POSIXct_to_NEONhdf5_time()`](https://lanl.github.io/NEONiso/reference/convert_POSIXct_to_NEONhdf5_time.md)
  formats POSIXct input directly instead of re-parsing it with
  [`lubridate::ymd_hms()`](https://lubridate.tidyverse.org/reference/ymd_hms.html)
  (about 3.5x faster; see also the midnight/time-zone fix below).
- Ambient observations are assigned to calibration periods with
  [`findInterval()`](https://rdrr.io/r/base/findInterval.html) instead
  of one `%within%` scan per period, which made this step O(rows x
  days).
- [`filter_median_brock86()`](https://lanl.github.io/NEONiso/reference/filter_median_brock86.md)
  computes its rolling median with one vectorized sort instead of
  [`zoo::rollapply()`](https://rdrr.io/pkg/zoo/man/rollapply.html)
  (about 15x faster); `zoo` is still used for unusual inputs.
- Added a benchmark harness (`benchmarks/`, not part of the built
  package).

### Bug fixes

- `calibrate_carbon(write_to_file = TRUE)` works again on current
  DP4.00200.001 files. Output validation expected only 9-minute groups
  and counted the input file’s own `isoCo2/calData` group twice, so it
  failed on every 6-minute file after the output had been written
  ([\#97](https://github.com/lanl/NEONiso/issues/97)).
  [`validate_output_file()`](https://lanl.github.io/NEONiso/reference/validate_output_file.md)
  gains an `avg_suffix` argument.
- Averaging intervals of 10 minutes or more (e.g. `avg = 30`) produced
  group names such as `000_010_030m`; they are now zero-padded to two
  digits (`30m`), matching NEON’s names.
- `force_cal_to_beginning` and `force_cal_to_end` now take effect. They
  previously assigned to non-existent columns. With the carbon defaults
  (`TRUE`), ambient data after the last (before the first) calibration
  day are now calibrated with that day’s parameters.
- Ambient rows outside every calibration period are now `NA` in
  [`calibrate_water()`](https://lanl.github.io/NEONiso/reference/calibrate_water.md)
  and `calibrate_carbon(method = "linreg")`. Previously they carried
  raw, uncalibrated values in the calibrated columns. **This changes
  water output at the default settings** (`force_cal_to_* = FALSE`):
  data before the first or after the last calibration period are now
  `NA`. Set `force_cal_to_beginning`/`force_cal_to_end` to `TRUE` to
  extend the nearest calibration instead. Better handling is tracked in
  [\#105](https://github.com/lanl/NEONiso/issues/105).
- `method = "gainoffset"` now writes its calibration parameters
  (`calData/calGainsOffsets`) to the output file; only the deprecated
  `"Bowling_2003"` name did before.
- [`convert_POSIXct_to_NEONhdf5_time()`](https://lanl.github.io/NEONiso/reference/convert_POSIXct_to_NEONhdf5_time.md)
  no longer returns `NA` (with a parse warning) for times exactly at
  midnight, and converts non-UTC times to UTC instead of relabelling
  them ([\#66](https://github.com/lanl/NEONiso/issues/66)).
- Daily calibration windows now cover `[00:00:00, 23:59:59.999]`,
  closing a one-second gap at each day boundary in which ambient data
  were left uncalibrated.
- [`calibrate_carbon()`](https://lanl.github.io/NEONiso/reference/calibrate_carbon.md)
  now passes `gap_fill_parameters` to the ambient calibration functions;
  it previously had no effect.
- [`calculate_13CO2()`](https://lanl.github.io/NEONiso/reference/calculate_13CO2.md)
  now uses its `f` argument when computing 12CO2.
- [`manage_local_EC_archive()`](https://lanl.github.io/NEONiso/reference/manage_local_EC_archive.md)
  no longer errors when `sites` lists more than one site
  (`sites == "all"` gave a length \> 1 `if()` condition, an error since
  R 4.2).

### Dependencies

- Now requires R \>= 4.1.0: the package uses the native `|>` pipe and no
  longer imports `magrittr`.

### Testing

- Added regression tests for each of the bug fixes above
  (`test-calibration_edge_cases.R`) and direct tests of
  [`filter_median_brock86()`](https://lanl.github.io/NEONiso/reference/filter_median_brock86.md)
  against
  [`zoo::rollapply()`](https://rdrr.io/pkg/zoo/man/rollapply.html). The
  gold-file and stable-value snapshots were updated for the intended
  output changes (`force_cal_to_end` in carbon, `NA` outside calibration
  periods in water).
- Now requires `testthat` \>= 3.1.7 (for `local_mocked_bindings()`).

## NEONiso 0.8.0

CRAN release: 2026-02-22

- Added an HDF5 abstraction layer (`R/hdf5_utils.R`) that supports both
  hdf5r (CRAN) and rhdf5 (Bioconductor) backends. Both packages are now
  listed as suggested dependencies rather than hard imports, and the
  backend is selected automatically at runtime based on availability.
- Removed the dependency on the `caret` package. Cross-validation in
  [`estimate_calibration_error()`](https://lanl.github.io/NEONiso/reference/estimate_calibration_error.md)
  is now performed using base R, which reduces the package’s dependency
  footprint. Note that `Rsquared` is no longer included in the
  cross-validation output (R-squared is still reported from the model
  fit itself).
- Various performance improvements to calibration regression routines:
  - Data frames in
    [`fit_carbon_regression()`](https://lanl.github.io/NEONiso/reference/fit_carbon_regression.md)
    and
    [`fit_water_regression()`](https://lanl.github.io/NEONiso/reference/fit_water_regression.md)
    are now pre-allocated to the correct size rather than a fixed
    200,000 rows.
  - Time vectors are constructed once outside the calibration loop
    instead of being grown element-by-element inside it.
  - Formula objects and the calibration half-width are hoisted out of
    the loop to avoid repeated construction.
  - Model summaries are cached to avoid redundant recomputation.
- Simplified
  [`convert_POSIXct_to_NEONhdf5_time()`](https://lanl.github.io/NEONiso/reference/convert_POSIXct_to_NEONhdf5_time.md)
  to use [`format()`](https://rdrr.io/r/base/format.html) instead of
  manual string construction with individual `lubridate` accessor
  functions.
- Output file writing functions (`setup_output_file`, `write_carbon_*`,
  `write_water_*`) now accept an open file identifier, reducing
  redundant file open/close operations during calibration output. The
  [`rhdf5::h5closeAll()`](https://huber-group-embl.github.io/rhdf5/reference/h5closeAll.html)
  calls in the main calibration functions have been replaced with
  targeted `h5_close()` calls.
- Now requires `neonUtilities` \>= 2.3.0 (previously \>= 2.1.1).
- Expanded the test suite with new test files for HDF5 utility
  functions, HDF5 round-trip operations, and regression snapshot tests.

## NEONiso 0.7.2

CRAN release: 2025-02-13

- Fixes a bug that causes the manage_local_ec_archive function to miss a
  large set of files that are on the remote server.

## NEONiso 0.7.1

CRAN release: 2025-01-08

- Substantial upgrades to package documentation.

- The name “Bowling_2003” in methods and functions has been deprecated
  in favor of “gainoffset.” This change was made primarily to improve
  clarity of what the methods actually do. Code that uses the old
  “Bowling_2003” nomenclature will continue to work until at least
  version 0.8.0, but will issue a deprecation warning. \# NEONiso 0.7.0

- calibrate_carbon_bymonth and calibrate_water_bymonth have been
  removed. Use calibrate_carbon and calibrate_water instead.

- terrestrial_relocatable_sites() has been renamed
  terrestrial_gradient_sites() to comply with a similar change made by
  NEON.

- Patch to hard-coded 9 minute interval to comply with switch to 6
  minute averaging interval for isoCo2 product, following ATM ISO TWG
  recommendations.

## NEONiso 0.6.4

CRAN release: 2023-09-20

- Small patch adding a minimum number of observations argument to the
  calibrate_carbon functions.

## NEONiso 0.6.3

CRAN release: 2023-08-23

- Small patch to address change requested by CRAN. Issue with package
  documentation introduced in ROxygen 7.0.0:
  <https://github.com/r-lib/roxygen2/issues/1491>.

## NEONiso 0.6.2

CRAN release: 2023-08-07

- This will be the last release that has the \*\_by_month functions!
  They have deprecated for about a year, and will be removed before next
  release. Use calibrate_carbon (mature) or calibrate_water
  (experimental).
- Adds an argument to manage_local_EC_archive that allows checking out
  specific releases (e.g., RELEASE-2023) instead of release +
  provisional. To check out all data, set to NULL.
- Exports get_Rstd, a helper function to return the heavy-to-light
  isotope ratio of the relevant international standard.
- Allows use of the useFasttime argument in dependency
  neonUtilities::stackEddy, for neonUtilities \>= 2.3.0.
  stackEddy(useFasttime = TRUE) is ~3x faster on large datasets than
  stackEddy(useFasttime = FALSE), which improves performance
  significantly when trying to work on larger timeseries in the NEON
  archives.
- Adds new cross-validation error metrics to linear regression
  calibration method for carbon. Note that these metrics are still to be
  considered experimental and may continue to change.

## NEONiso 0.6.1

CRAN release: 2022-09-22

- Exports new helper function for getting sites with water isotopes,
  water_isotope_sites().
- The reference_corrections vignette was blank in the previous release -
  it is updated in this release
  ([\#81](https://github.com/lanl/NEONiso/issues/81))
- Makes select functions used internally consistent with upcoming
  changes to tidyselect (h/t Hadley Wickham)

## NEONiso 0.6.0

CRAN release: 2022-08-08

- An experimental calibration routine for water isotopes has been added.
  It does have some known issues (e.g., no correction is made for
  concentration dependence of the analyzers yet), and any data produced
  from this function should be considered provisional.
- Added capability to plot data used in carbon calibration regression in
  order to help identify periods where calibration parameters seem to be
  okay, but quality of calibrated data is degraded.
- Added cross-validation error estimates to carbon calibration routines.
- The calibrate_carbon_bymonth() function has been marked as deprecated,
  but will be removed no earlier than version 0.7.0 or the end of 2022.
  The more flexible calibrate_carbon() function should be used.
- A bug that generated non-nonsensical CO2 and d13C values has been
  fixed ([\#72](https://github.com/lanl/NEONiso/issues/72)).
- The calibrate_carbon() function now also provides calibrated values
  for reference material measurement. These are useful for determining
  calibration error when one of the reference materials is omitted from
  the calibration (e.g., generate calibration relationships to the high
  and medium standards, then estimate error as the difference between
  calibrated measurement and known reference values).
- Reduced the number of tests that run on CRAN to minimize compute
  resources requested.
- Made a function that corrects a few mismatched reference values more
  visible, and added a few more instances where reference data needs to
  be corrected.

## NEONiso 0.5.3

CRAN release: 2022-01-03

- Small maintenance release that addresses a NOTE on CRAN.

## NEONiso 0.5.2

CRAN release: 2021-11-17

- Fixes a bug where an rhdf5 function was not being imported properly,
  generating warnings and errors on CRAN.
- Updates manage_local_ec_archive to avoid a scenario that was creating
  duplicate files, thereby being more efficient with drive space.

## NEONiso 0.5.1

CRAN release: 2021-08-12

- This update takes advantage of upgrades to the stackEddy function in
  neonUtilities 2.1.1, which allows the calibration routines to run more
  efficiently on NEON’s HDF5 files. For example, calibrate_carbon(),
  runs ~2x faster if neonUtilities 2.1.1 is used instead of earlier
  versions.

## NEONiso 0.5.0

CRAN release: 2021-07-07

- Adds the calibrate_carbon() function, which can be used to generate
  monthly output files or can be used to bundle all of the months of
  data available for an individual site into a single file. In the
  long-term, calibrate_carbon() will be the ‘workhorse’ function for
  NEON’s carbon data, and calibrate_carbon_bymonth will be deprecated in
  a future release.

## NEONiso 0.4.0

CRAN release: 2021-03-19

- This is the initial release on CRAN.
