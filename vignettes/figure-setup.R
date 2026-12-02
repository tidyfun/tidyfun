# Figure settings shared by all vignettes (sourced from their setup chunks).
#
# Two modes:
# * website (pkgdown sets IN_PKGDOWN=true): large, sharp figures
#   (retina, ragg device), no compression.
# * everything else, notably the CRAN tarball built by R CMD build: smaller
#   PNGs, quantized to 256 colours if pngquant is available, to keep the
#   package small.
# Force either mode with the environment variable TIDYFUN_VIGNETTE_HIRES
# (true/false).
local({
  hires <- Sys.getenv(
    "TIDYFUN_VIGNETTE_HIRES",
    unset = Sys.getenv("IN_PKGDOWN", unset = "false")
  )
  hires <- tolower(hires) %in% c("true", "1", "yes")

  knitr::opts_chunk$set(fig.width = 8, fig.height = 5, out.width = "100%")

  # base graphics shrink all text to 66% in layouts with 3 or more rows or
  # columns (layout(), par(mfrow = ...)); keep it at least at the 2x2 size
  setHook("before.plot.new", function() {
    if (graphics::par("cex") < 0.83) graphics::par(cex = 0.83)
  })

  if (hires) {
    # opaque white background: pkgdown's default is transparent, which leaves
    # black axes and labels unreadable in the site's dark mode
    knitr::opts_chunk$set(dpi = 96, fig.retina = 2, dev.args = list(bg = "white"))
    if (requireNamespace("ragg", quietly = TRUE)) {
      knitr::opts_chunk$set(dev = "ragg_png")
    }
  } else {
    knitr::opts_chunk$set(dpi = 80, fig.retina = 1)
    if (nzchar(Sys.which("pngquant"))) {
      knitr::knit_hooks$set(pngquant = knitr::hook_pngquant)
      knitr::opts_chunk$set(pngquant = "--speed=1 --quality=70-95")
    }
  }
})
