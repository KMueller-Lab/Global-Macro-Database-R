## Resubmission

This is a resubmission. In this version we have:

- Increased the version to 2.0.0.
- Changed the maintainer from Riccardo Dal Cero to Mohamed Lehbib.
- Removed the redundant "R Package" from the title.
- Replaced \dontrun{} with \donttest{} in the examples of gmd(), since they
  download data.
- Added examples to get_available_versions() and get_current_version()
  (in \donttest{}, as they download data).
- Added a small executable example to gmd() that needs no download.
- Limited the \donttest{} examples of gmd() to small downloads that fall back
  to files bundled with the package when the server cannot be reached.
- Removed an inaccurate statement about dependencies from the Description.

Previous resubmission:

- Replaced the non-standard license with the MIT license.
- Added the DOI for the reference in the Description field.

## Notes

This is the first CRAN submission of the Global Macro Database R package (GMD R).

### Changes in v1.2.0

- Fixed: moved `haven` from Suggests to Imports (required for reading .dta files)

### Installation tested

- Package installs correctly with dependencies
- `gmd(country = c("USA", "CHN"), variables = c("rGDP", "infl"))` returns expected data
- All unit tests pass

### Package information

- **Package**: Global Macro Database R Package (GMD R)
- **Authors**: Mohamed Lehbib, Karsten Müller
- **License**: MIT
- **Repository**: https://github.com/KMueller-Lab/Global-Macro-Database-R
- **Paper**: Müller, K., Xu, C., Lehbib, M., & Chen, Z. (2025). The Global Macro Database: A New International Macroeconomic Dataset (NBER Working Paper No. 33714).

### Data source

The package fetches macroeconomic data from a public S3 bucket and GitHub mirror. No local data files included in package — all data downloaded on demand.
