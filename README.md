# GMPEhaz

[![R-CMD-check](https://github.com/personlin/GMPEhaz/actions/workflows/R-CMD-check.yml/badge.svg)](https://github.com/personlin/GMPEhaz/actions/workflows/R-CMD-check.yml)
[![pkgdown](https://github.com/personlin/GMPEhaz/actions/workflows/pkgdown.yml/badge.svg)](https://personlin.github.io/GMPEhaz/)
[![License GPL-3](https://img.shields.io/badge/License-GPL--3-087568.svg)](https://www.gnu.org/licenses/gpl-3.0)

Estimate ground motion for an earthquake scenario in R. GMPEhaz wraps Fortran routines from [Norman Abrahamson's HAZ](https://github.com/abrahamson/HAZ). Its 122 model functions include site selectors, regional variants and 51 Taiwan common forms. The count includes related implementations of the same equation.

[Documentation](https://personlin.github.io/GMPEhaz/) · [Model finder](https://personlin.github.io/GMPEhaz/articles/model-finder.html) · [繁體中文入門](https://personlin.github.io/GMPEhaz/articles/guide-zh.html) · [Report an issue](https://github.com/personlin/GMPEhaz/issues)

## Installation

Use R 4.1 or later. Source installation requires a C compiler, a Fortran compiler and GNU make. On Windows use the matching version of [Rtools](https://cran.r-project.org/bin/windows/Rtools/).

```r
install.packages("pak")
pak::pak("personlin/GMPEhaz")
```

## Predict peak ground acceleration

For a magnitude 6 interface earthquake, use the Lin and Lee rock equation with a hypocentral distance of 20 km and a depth of 10 km. The historical argument name `Rrup` passes the distance directly to this equation.

```r
library(GMPEhaz)

rock <- LL08Rock(Mag = 6, Rrup = 20, depth = 10, ftype = 0, Prd = 0)
round(c(median_g = exp(rock$lnY - 6.89), sigma = rock$sigma), 4)
# median_g    sigma
#   0.0947   0.5268
```

## Compute a spectrum

```r
get.GMPE.prd(c("BSSA14", "LL08"))
sa <- predict_gmpe("BSSA14", Mag = 6.5, Rjb = 20, Prd = periods.T,
                   Vs30 = 760, Z1.0 = 0.5)
plot(sa$specT, sa$median_g, type = "l", log = "xy",
     xlab = "Period (s)", ylab = "Median spectral acceleration (g)")
```

![BSSA14 response spectra for three magnitudes](man/figures/spectra.svg)

## Read the output

| Function | `lnY` | Acceleration in g |
|---|---|---|
| Scalar models such as `ASK14()` | Natural log of acceleration in gal | `exp(lnY - 6.89)` |
| `predict_gmpe()` | Same as scalar model | `median_g` |
| `atten2()` | Historical linear g column | Use `lnY` directly |

For ordinary acceleration requests, `Prd = 0` selects PGA and positive periods select spectral acceleration in seconds. Negative codes are model-specific. `sigma` is a log standard deviation. Use the model paper to check distances, site conditions and calibration limits before applying results.

## Find a model

```r
subset(GMPEhaz.model, Taiwan == 1 & subduction_interface == 1,
       select = c(name, period.min, period.max))
cnames.ASK14
args(ASK14)
citation("GMPEhaz")
```

The [model guide](https://personlin.github.io/GMPEhaz/articles/gmpe-functions-guide.html) covers distance definitions, fault codes, uncertainty and common forms. Cite the software and the equation used, such as [Lin and Lee (2008)](https://doi.org/10.1785/0120060002) or [Boore et al. (2014)](https://doi.org/10.1193/070113EQS184M).

## Development

From the repository root, run `devtools::test()` and `devtools::check()`. After changing wrappers, regenerate metadata with `source("data-raw/GMPE-models.R")` (requires readxl), then run `devtools::document()`. With the updated package installed, run the following checks and rebuild the site.

```r
source("data-raw/validate-spectra.R") # Compare ascending and descending periods
source("data-raw/spectra.R")          # Refresh the chart
pkgdown::build_site()
```

Open `docs/index.html` for a local preview. The model finder works without a server. For full-text search, serve the site over HTTP, for example with `httpuv::runStaticServer("docs")` from the repository root.

GMPEhaz is distributed under [GPL-3](LICENSE).
