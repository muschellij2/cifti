## R CMD check results

0 errors | 0 warnings | 1 note

* The NOTE is "checking for future file timestamps ... unable to verify
  current time", which comes from the local check environment and is not
  related to the package.

## Resubmission / response to CRAN

This update (0.5.1) addresses the check errors reported on
<https://cran.r-project.org/web/checks/check_results_cifti.html> and the
reminder of the CRAN policy that packages using Internet resources should
fail gracefully with an informative message if the resource is not
available or has changed.

The errors were caused by NITRC (the host of the CIFTI test data) now
returning an HTML bot-check page with a 200 status instead of the zip file,
so the download "succeeded" but the data were missing.

Changes:

* `download_cifti_data()` now checks that the downloaded file is a zip
  archive before unzipping. If NITRC is unavailable or returns something
  else, it falls back to a GitHub mirror of the NIfTI test files.
  It no longer errors when the resources are unavailable: it returns only
  the files that were obtained and gives an informative warning listing
  the missing files.
* The `test_dims_MSC` vignette wraps all downloads (including the
  OpenNeuro file) in `tryCatch()`. If any required file cannot be
  downloaded, the remaining chunks are not evaluated and a note explaining
  this is shown in the vignette, so the vignette builds without error.
* Examples only run code that uses downloaded data if the data are present.
