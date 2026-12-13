# cifti 0.5.1

* `download_cifti_data()` now checks that the NITRC download is a zip file (NITRC may serve a bot-check HTML page) and falls back to a GitHub mirror for the NIfTI test files. It no longer errors when online resources are unavailable.
* Vignettes fail gracefully if online data cannot be downloaded.

# gifti 0.5.0

* Fixing defunct issues with `rgl` package.
* Fixes URL issues with openneuro.

# 0.4.7

* Fixing #6 so that multi-matrix data attributes are exported.


# 0.4.6.0

* Update to read non-standard cifti (e.g., MSC) where dense data comes in first dimension. See .md in vignettes for example (@mychan24).

* Update parse_brain_model to include attributes for voxel-based structures (e.g., subcortical) (@mychan24).


# 0.4.5

* Added a `NEWS.md` file to track changes to the package.

* Trying to incorporate a writing function.  Not done yet.  Fixing problems 
with some reading of files.


