## Test environments

* Local macOS 26.0.1 (`aarch64-apple-darwin20`), R 4.3.1
* win-builder (R-devel and R-release, R 4.6.2)
* R-hub v2 (`ubuntu-release`): Ubuntu 26.04.1 LTS (`x86_64-pc-linux-gnu`), R 4.6.2 (release)
* R-hub v2 (`linux`): Ubuntu 26.04.1 LTS (`x86_64-pc-linux-gnu`), R-devel (2026-12-04 r91029)
* R-hub v2 (`r-release-macos-arm64`): macOS Tahoe 26.7.2 (`aarch64-apple-darwin23`), R 4.6.2 (release)
* R-hub v2 (`macos-arm64`): macOS Tahoe 26.7.2 (`aarch64-apple-darwin23`), R-devel (2026-12-03 r91024)
* R-hub v2 (`r-release-windows`): Windows Server 2022 x64 (`x86_64-w64-mingw32`), R 4.6.2 (release)
* R-hub v2 (`windows`): Windows Server 2022 x64 (`x86_64-w64-mingw32`), R-devel (2026-11-17 r90926 ucrt)

## R CMD check results

* Local macOS (`R CMD check --as-cran`): `0 errors | 0 warnings | 1 note` (`New submission`).
* win-builder (R-devel and R-release): `0 errors | 0 warnings | 1 note` (`New submission`).
* All six R-hub v2 checks (R 4.6.2 release and R-devel across Linux, macOS arm64, and Windows): `0 errors | 0 warnings | 0 notes` (`149 PASS | 0 FAIL | 0 WARN`). R-hub v2 does not run CRAN's incoming-feasibility check, so it does not emit the `New submission` NOTE.

* `checking CRAN incoming feasibility ... NOTE`: `New submission` (`Maintainer: 'Michael Wild <michael.wild@me.com>'`). This is the initial CRAN submission of `susolisting` (v0.2.0).

## Additional notes

* Interactive Shiny application launchers (`runListingApp()`, `runListingAppServer()`) guard `shiny::runApp()` inside `if (interactive())` in their `@examples` sections as recommended by the CRAN Cookbook.
* In non-interactive sessions (such as `R CMD check`, examples, and automated unit tests), local file storage defaults to `tempdir()`, ensuring the user's home filespace is never modified.
* All URLs were verified with `urlchecker::url_check()` (18/18 valid, including `https://michael-cw.github.io/susolisting/` returning HTTP 200).
