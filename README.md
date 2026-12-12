# Applied Spatial Data Analysis: Habitat selection

R lab code from **ENST689Q: Applied Spatial Data Analysis for Environmental Science and Technology**, Department of Environmental Science & Technology, University of Maryland (Spring 2025).

Instructor: **Zehidul Hussain, PhD** · [Website](https://hussain-ecomove.github.io) · [Google Scholar](https://scholar.google.ca/citations?user=jy37tM4AAAAJ&hl=en)

Habitat selection analysis in R with GPS-collared white-tailed deer: preparing covariates, resource selection functions and integrated step selection functions.

## Scripts

| Step | Script | What it covers |
|---|---|---|
| 1 | `Raster_stack.R` | Preparing a covariate stack (land use, distance to road) |
| 2 | `RSF.R` | Resource selection functions, relative selection strength, habitat suitability map |
| 3 | `iSSF.R` | Integrated step selection functions with movement, time of day and road effects |

## Data

Course datasets (deer GPS tracks and raster layers) are not included. Set the working directory in each script (`setwd()`) to your own data folder.

## Main packages

`sf`, `terra`, `tidyterra`, `amt`, `dplyr`, `ggplot2`, `sjPlot`

## Related modules

- [Movement metrics](https://github.com/Hussain-ecomove/Applied-Spatial-Data-Analysis-Movement-metrics)
- [Home range](https://github.com/Hussain-ecomove/Applied-Spatial-Data-Analysis-Home-range)
