## Update from 0.1.0 to 0.2.0

This update adds `coef()` and `confint()` methods, improves solver diagnostics,
and fixes cumulative precalibration, variance calculations, and handling of
categorical inputs.

## Test environments

* Local: Windows 10, R 4.6.2
* Win-builder: Windows Server 2022, R-devel (2026-11-13 r90888)

## R CMD check results

Both checks used the same source tarball.

* Local `R CMD check --as-cran`: 0 errors, 0 warnings, 0 notes.
* Win-builder R-devel: 0 errors, 0 warnings, 1 note.

The Win-builder incoming check timed out while connecting to the GNU GPL
license URL in the README (https://www.gnu.org/licenses/gpl-3.0). A subsequent
local check of that exact URL using `curl -I -L` returned HTTP 200.

## Downstream dependencies

The CRAN package page lists no reverse dependencies for version 0.1.0.
