cifti_test_files = function() {
  c("ones.dscalar.nii",
    "Conte69.MyelinAndCorrThickness.32k_fs_LR.dscalar.nii",
    "Conte69.R.inflated.32k_fs_LR.surf.gii",
    "Conte69.L.inflated.32k_fs_LR.surf.gii",
    "Conte69_AverageT1w_restore.nii.gz",
    "Conte69.MyelinAndCorrThickness.32k_fs_LR.ptseries.nii",
    "Conte69.parcellations_VGD11b.32k_fs_LR.dlabel.nii",
    "Conte69.MyelinAndCorrThickness.32k_fs_LR.dtseries.nii")
}

# Mirror of the CIFTI-2 test data hosted by nibabel
# (does not include the surface GIFTI files or the T1w volume)
cifti_mirror_url = function() {
  paste0("https://raw.githubusercontent.com/demianw/",
         "nibabel-nitest-cifti2/",
         "26b7cb95d76066b93fd2ee65121b9bdb7e034713/")
}

# Check that a file is a zip archive (NITRC may return an HTML
# bot-check page with a 200 status instead of the file)
is_zip_file = function(file) {
  if (!file.exists(file) || file.size(file) < 4) {
    return(FALSE)
  }
  con = file(file, "rb")
  on.exit(close(con), add = TRUE)
  magic = readBin(con, what = "raw", n = 4)
  identical(magic, as.raw(c(0x50, 0x4b, 0x03, 0x04)))
}

# Check that a file looks like a NIfTI-2/CIFTI file
is_nifti2_file = function(file) {
  if (!file.exists(file) || file.size(file) < 540) {
    return(FALSE)
  }
  con = file(file, "rb")
  on.exit(close(con), add = TRUE)
  sizeof_hdr = readBin(con, what = "integer", n = 1, size = 4,
                       endian = "little")
  isTRUE(sizeof_hdr == 540L)
}

safe_download = function(url, destfile, ...) {
  res = tryCatch({
    suppressWarnings(
      utils::download.file(url = url, destfile = destfile, mode = "wb",
                           quiet = TRUE, ...)
    )
  }, error = function(e) {
    1L
  })
  isTRUE(res == 0L) && file.exists(destfile)
}

#' @title Download CIFTI Test Data
#' @description Downloads CIFTI test data from
#' \url{https://www.nitrc.org/projects/cifti/}.  If that fails
#' (e.g. the site is unreachable or returns a bot-check page), the
#' NIfTI test files are downloaded from a mirror hosted on GitHub
#' (the surface and T1w files are not available from the mirror).
#' The function does not error if the resource is unavailable; it
#' returns only the files that were successfully obtained and gives
#' a warning otherwise.
#' @param outdir Output directory for test file directory
#' @param overwrite Should files be overwritten if already exist?
#' @param ... additional arguments to \code{\link{download.file}}
#'
#' @return Vector of file names that exist after downloading.
#' May be of length zero if the resource is unavailable.
#' @export
#'
#' @importFrom utils download.file unzip
download_cifti_data = function(
    outdir = system.file(package = "cifti"),
    overwrite = FALSE,
    ...
) {
  # simple workaround for vignettes
  if (missing(outdir)) {
    if (outdir == "") {
      outdir = tempdir()
    }
  }
  if (!dir.exists(outdir)) {
    dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
  }
  expected_files = file.path("cifti-2_test_data", cifti_test_files())
  out_files = file.path(outdir, expected_files)
  if (all(file.exists(out_files)) && !overwrite) {
    return(out_files)
  }

  # Primary source: NITRC zip archive
  url = paste0("https://www.nitrc.org/frs/download.php",
               "/8541/cifti-2_test_data-1.2.zip")
  destfile = tempfile(fileext = ".zip")
  on.exit(unlink(destfile), add = TRUE)
  if (safe_download(url, destfile, ...) && is_zip_file(destfile)) {
    tryCatch({
      utils::unzip(destfile, exdir = outdir, files = expected_files,
                   overwrite = overwrite)
    }, error = function(e) NULL, warning = function(w) NULL)
  }

  # Fallback: GitHub mirror of the NIfTI files
  nii_files = out_files[grepl("[.]nii$", out_files)]
  missing_files = nii_files[!file.exists(nii_files) | overwrite]
  if (length(missing_files) > 0) {
    dir.create(file.path(outdir, "cifti-2_test_data"),
               recursive = TRUE, showWarnings = FALSE)
    for (ifile in missing_files) {
      tfile = tempfile(fileext = ".nii")
      ok = safe_download(paste0(cifti_mirror_url(), basename(ifile)),
                         tfile, ...)
      if (ok && is_nifti2_file(tfile)) {
        file.copy(tfile, ifile, overwrite = TRUE)
      }
      unlink(tfile)
    }
  }

  have = file.exists(out_files)
  if (!all(have)) {
    warning("Could not download all CIFTI test data, missing: ",
            paste(basename(out_files[!have]), collapse = ", "))
  }
  return(out_files[have])
}

#' @title Check Presence of CIFTI Test Data
#' @description Checks if CIFTI test data is downloaded
#'
#' @param outdir Output directory for test file directory
#'
#' @return Logical indicator
#' @export
have_cifti_test_data = function(
    outdir = system.file(package = "cifti")
) {
  # simple workaround for vignettes
  if (missing(outdir)) {
    if (outdir == "") {
      outdir = tempdir()
    }
  }
  expected_files = file.path("cifti-2_test_data", cifti_test_files())
  out_files = file.path(outdir, expected_files)
  res = all(file.exists(out_files))
  return(res)
}
