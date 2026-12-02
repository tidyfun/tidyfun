## R CMD check results

0 errors | 0 warnings | 0 notes

## Test environments

* local: Linux Mint 22.1, R 4.6.2, with S7 1.0.0 and ggplot2 4.0.4
  `R CMD check --run-donttest`
  `R CMD check --as-cran`
* win-builder: R-devel and R-release (TODO: run before submission)
* R-hub: linux, macos, macos-arm64, windows (R-devel) (TODO: run before submission)

## Release comments

Patch release fixing the check ERRORs (examples, tests, vignettes) caused by
S7 1.0.0: subsets of ggplot2's S7 `aes()` mappings that were re-classed as
"uneval" are now treated as S7 objects and rejected by `ggplot()`. Mappings
are now always rebuilt via `aes()`. Also includes small new plotting features
(phase-plane plots, colour-by-argument trajectories).

## Reverse dependencies

No reverse dependencies.
