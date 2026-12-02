## R CMD check results

0 errors | 0 warnings | 0 notes

## Test environments

* local: Linux Mint 22.1, R 4.6.2, with S7 1.0.0 and ggplot2 4.0.4
  `R CMD check --as-cran --run-donttest` (incl. CRAN incoming feasibility):
  only NOTE is the missing local HTML Tidy
  `R CMD check --as-cran` with `_R_CHECK_DEPENDS_ONLY_=true`: OK
  `pkgdown::build_site()`: OK
* R-hub: linux, macos-arm64, windows (all R-devel): OK
* win-builder: R-devel and R-release 

## Release comments

Patch release fixing the check ERRORs (examples, tests, vignettes) caused by
S7 1.0.0: subsets of ggplot2's S7 `aes()` mappings that were re-classed as
"uneval" are now treated as S7 objects and rejected by `ggplot()`. Mappings
are now always rebuilt via `aes()`. Also includes small new plotting features
(phase-plane plots, colour-by-argument trajectories).

Vignette figures are now quantized to 256 colours with pngquant at build
time, which shrinks the source tarball from 6.9 MB to 3.7 MB.

## Reverse dependencies

No reverse dependencies.
