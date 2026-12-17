# Regenerate the README and pkgdown figure with the current package installed.
library(GMPEhaz)
local({
  magnitudes <- c(5.5, 6.5, 7.5)
  colour <- c("#ffb261", "#f2fbff", "#59e1cd")
  values <- vapply(magnitudes, function(m) {
    predict_gmpe("BSSA14", Mag = m, Rjb = 20, Prd = periods.T,
                 Vs30 = 760, Z1.0 = 0.5)$median_g
  }, numeric(length(periods.T)))
  stopifnot(all(is.finite(values)), min(values) >= 1e-4, max(values) <= 1)
  # Use log coordinates, with text left as text for accessible scaling.
  x <- function(t) 116 + (log10(t) + 2) * 250
  y <- function(g) 95 - log10(g) * 75
  xt <- c(.01, .02, .05, .1, .2, .5, 1, 2, 5, 10)
  yt <- c(1, .1, .01, .001, .0001)
  lines <- c(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 910 480" role="img" aria-labelledby="title desc">',
    '<title id="title">BSSA14 median response spectra</title>',
    '<desc id="desc">At Rjb 20 km and Vs30 760 m/s, the longer-period accelerations increase more strongly with magnitude. Both axes are logarithmic.</desc>',
    '<rect width="910" height="480" rx="20" fill="#102d40"/>',
    '<g font-family="Segoe UI, Arial, sans-serif" font-size="17" fill="#c7dce7">',
    '<text x="40" y="48" font-size="21" font-weight="bold" fill="#fff">BSSA14</text>',
    '<text x="146" y="48">Rjb 20 km &#183; Vs30 760 m/s</text>',
    sprintf('<path d="M%d 42h30" stroke="%s" stroke-width="4"/>', c(528, 648, 768), colour),
    sprintf('<text x="%d" y="48" fill="%s">M %.1f</text>', c(568, 688, 808), colour, magnitudes),
    '<g stroke="#426073" stroke-width="1">',
    sprintf('<path d="M%.2f 95v300"/>', x(xt)),
    sprintf('<path d="M116 %.2fh750"/>', y(yt)),
    '</g><g text-anchor="middle">',
    sprintf('<text x="%.2f" y="422">%s</text>', x(xt), as.character(xt)),
    '<text x="491" y="457" fill="#fff">Period (s)</text>',
    '<text transform="translate(29 245) rotate(-90)" fill="#fff">Median Sa (g)</text>',
    '</g><g text-anchor="end">',
    sprintf('<text x="103" y="%.2f">%s</text>', y(yt) + 6, as.character(yt)),
    '</g><g fill="none" stroke-width="3.6" stroke-linejoin="round" stroke-linecap="round">',
    vapply(seq_along(magnitudes), function(i) {
      points <- paste(sprintf("%.2f,%.2f", x(periods.T), y(values[, i])), collapse = " ")
      sprintf('<polyline stroke="%s" points="%s"/>', colour[i], points)
    }, character(1)),
    '</g></g></svg>'
  )
  dir.create("man/figures", showWarnings = FALSE)
  writeLines(lines, "man/figures/spectra.svg")
})
