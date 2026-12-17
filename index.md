# From earthquake scenarios to response spectra

<div class="gm-intro">
<p>Estimate peak ground acceleration, compare oscillator periods and inspect uncertainty with 122 model functions from HAZ, including regional adjustments and Taiwan common forms.</p>
<div class="gm-actions">
<a class="btn btn-primary" href="articles/GMPEhaz-introduction.html">Get started</a>
<a class="btn btn-outline-primary" href="articles/model-finder.html">Find a model</a>
<a href="articles/guide-zh.html" lang="zh-Hant">繁體中文入門 →</a>
</div>
</div>

![BSSA14 median spectral acceleration versus period at magnitudes 5.5, 6.5 and 7.5.](man/figures/spectra.svg)

At 20 km Joyner–Boore distance, the three curves spread farther apart at long periods. Each curve uses 105 periods, a site velocity of 760 m/s and a basin depth `Z1.0` of 0.5 km. The calculation uses [Boore et al. (2014)](https://doi.org/10.1193/070113EQS184M).

## Install in R

Use R 4.1 or later with GNU make and C and Fortran compilers. On Windows, install [Rtools](https://cran.r-project.org/bin/windows/Rtools/) for your version of R.

```r
install.packages("pak")
pak::pak("personlin/GMPEhaz")
```

## Reproduce the spectra

```r
library(GMPEhaz)

spectrum <- function(m) {
  predict_gmpe("BSSA14", Mag = m, Rjb = 20, Vs30 = 760,
               Z1.0 = 0.5, Prd = periods.T)$median_g
}
sa <- sapply(c(5.5, 6.5, 7.5), spectrum)
matplot(periods.T, sa, type = "l", lty = 1, log = "xy",
        xlab = "Period (s)", ylab = "Median Sa (g)")
legend("bottomleft", c("M 5.5", "M 6.5", "M 7.5"), col = 1:3, lty = 1)
```

Use `Prd = 0` for PGA in models with a period argument. For spectral acceleration, give a positive period in seconds within the limits from `get.GMPE.prd()`. In `predict_gmpe()`, `median_g` is acceleration in g and `lnY` is the natural log of acceleration in gal. Negative codes have model-specific meanings. The legacy `atten2()` function stores linear g in its `lnY` column.

## Choose an equation

1. [Filter the catalogue](articles/model-finder.html) by source, region and period. The 122 functions include site selectors and related versions of the same equation.
2. [Check the inputs](articles/gmpe-functions-guide.html). Distances, site parameters and mechanism codes vary by model.
3. [Read the function reference](reference/index.html) and the original paper for the calibration range and limitations. A successful calculation alone cannot establish applicability.

## Cite your analysis

Record the version, function name, arguments and units. Cite [GMPEhaz](authors.html#citation), [Norman Abrahamson’s HAZ](https://github.com/abrahamson/HAZ) and the model publication. Use `citation("GMPEhaz")` in R to retrieve the software citation.
