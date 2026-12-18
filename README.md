# geotopbricks

[![CRAN status](https://www.r-pkg.org/badges/version/geotopbricks)](https://CRAN.R-project.org/package=geotopbricks)
[![r-universe](https://ecor.r-universe.dev/badges/geotopbricks)](https://ecor.r-universe.dev/geotopbricks)
[![DOI](https://zenodo.org/badge/16135363.svg)](https://zenodo.org/badge/latestdoi/16135363)

<p align="center">
  <img src="inst/sticker/sticker_geotopbricks_v1.png" alt="geotopbricks logo" height="220"/>
  &nbsp;&nbsp;
  <img src="inst/sticker/sticker_geotopbricks_v2_.png" alt="geotopbricks logo" height="220"/>
</p>

**geotopbricks** is an R plug-in for the distributed hydrological model **[GEOtop](http://www.geotop.org)** (versions 2.x and 3.x). It reads the keywords of a simulation's `geotop.inpts` file and imports GEOtop input and output files into R as raster maps, 3D soil "bricks", time series (`zoo`) and spatial points (`sf`), so that a GEOtop simulation can be set up, inspected and analysed entirely from R.

The package is on [CRAN](https://CRAN.R-project.org/package=geotopbricks) and listed in the CRAN Task View [Hydrology](https://CRAN.R-project.org/view=Hydrology). This repository hosts its development version.

## Installation

Stable version from CRAN:

```r
install.packages("geotopbricks")
```

Development version from [r-universe](https://ecor.r-universe.dev/geotopbricks) (binaries, no build tools needed):

```r
install.packages("geotopbricks", repos = c("https://ecor.r-universe.dev", "https://cloud.r-project.org"))
```

or from GitHub:

```r
# install.packages("remotes")
remotes::install_github("ecor/geotopbricks")
```

## Main functions

| Task | Functions |
|---|---|
| Read keywords of `geotop.inpts` (numbers, dates, file names, maps, tables, time series) | `get.geotop.inpts.keyword.value()`, `declared.geotop.inpts.keywords()` |
| Import soil 3D outputs (tensors) and 2D output maps | `brickFromOutputSoil3DTensor()`, `rasterFromOutput2DMap()`, `geotop_output_mapfile_timestep_keyword()`, `pointer.to.maps.xy.time()`, `pointer.to.maps.xyz.time()` |
| Work with soil bricks at depth | `getvalues.brick.at.depth()`, `vertical.aggregate.brick.within.depth()`, class `GeotopRasterBrick` with `brick()`, `plot()`, `KML()` and arithmetic methods |
| Meteorological stations and control points as `sf` objects | `get.geotop.points()` |
| Read / write ASCII grids and vectorized bricks | `read.ascii.vectorized.brick()`, `write.ascii.vectorized.brick()`, `writeRasterxGEOtop()`, `read.raster.from.url()` |
| Prepare a simulation: keywords, meteo files, tables | `create.geotop.inpts.keyword()`, `replace.keyword()`, `create.geotop.meteo.files()`, `write.geotop.table()` |
| Recovery (restart) files | `get.geotop.recovery.state()`, `set.geotop.recovery.state()`, `read.vectorized.geotop.recovery()`, `write.vectorized.geotop.recovery()`, `write_geotop_recovery_time()` |

See the [reference manual](https://CRAN.R-project.org/package=geotopbricks) for all functions and arguments.

The GEOtop output keywords accepted by `brickFromOutputSoil3DTensor()` and `rasterFromOutput2DMap()` (3D soil variables and 2D maps of surface water, radiation, energy balance, meteorology, snow and glaciers), with the keyword that sets their output interval, are listed in `?brickFromOutputSoil3DTensor`.

## Getting started

The example below reads parameters, meteorological forcings and an output soil-moisture profile from two GEOtop simulations published in [geotopbricks_doc](https://github.com/ecor/geotopbricks_doc). The working path `wpath` can be a local folder or a URL.

```r
library(geotopbricks)

## Simulation working path

wpath <-  'https://raw.githubusercontent.com/ecor/geotopbricks_doc/master/simulations/panola13_run2xC_test3'
## wpath (RAW VERSION) of https://github.com/ecor/geotopbricks_doc/tree/master/simulations/panola13_run2xC_test3
prefix <- get.geotop.inpts.keyword.value("SoilLiqWaterPressTensorFile",wpath=wpath)

slope <- get.geotop.inpts.keyword.value("SlopeMapFile",raster=TRUE,wpath=wpath) 
bedrock_depth <- get.geotop.inpts.keyword.value("BedrockDepthMapFile",raster=TRUE,wpath=wpath) 

layers <- get.geotop.inpts.keyword.value("SoilLayerThicknesses",numeric=TRUE,wpath=wpath)
names(layers) <- paste("L",1:length(layers),sep="")

##### set van genuchten parameters to estimate water volume 
theta_sat <- get.geotop.inpts.keyword.value("ThetaSat",numeric=TRUE,wpath=wpath)
theta_res <- get.geotop.inpts.keyword.value("ThetaRes",numeric=TRUE,wpath=wpath)
alphaVG <-  get.geotop.inpts.keyword.value("AlphaVanGenuchten",
                                           numeric=TRUE,wpath=wpath) # expressed in mm^-1

nVG <-  get.geotop.inpts.keyword.value("NVanGenuchten",numeric=TRUE,wpath=wpath) 

##### end set van genuchten parameters to estimate water volume

##### set meteo data

tz <- "Etc/GMT-1"  ## See help(timezones) In particular:
## Most platforms support time zones of the form Etc/GMT+n and Etc/GMT-n (possibly also without prefix Etc/), 
## which assume a fixed offset from UTC (hence no DST). Contrary to some expectations 
## (but consistent with names such as PST8PDT), negative offsets are times ahead of (east of) UTC, 
## positive offsets are times behind (west of) UTC.
start <-  get.geotop.inpts.keyword.value("InitDateDDMMYYYYhhmm",date=TRUE,wpath=wpath,tz=tz) 
end <- get.geotop.inpts.keyword.value("EndDateDDMMYYYYhhmm",date=TRUE,wpath=wpath,tz=tz) 

nmeteo <- get.geotop.inpts.keyword.value("NumberOfMeteoStations",numeric=TRUE,wpath=wpath)
level <- 1:nmeteo

## set meteo data

meteo <- get.geotop.inpts.keyword.value("MeteoFile",wpath=wpath,data.frame=TRUE,
                                        level=level,start_date=start,end_date=end,tz=tz)

##### end set meteo data

## IMPORTING AN OUTPUT SOIL MOISTURE PROFILE: 

wpath <-  'https://raw.githubusercontent.com/ecor/geotopbricks_doc/master/simulations/Muntatschini_pnt_1_225_B2_004'
## wpath (RAW VERSION) of https://github.com/ecor/geotopbricks_doc/tree/master/simulations/Muntatschini_pnt_1_225_B2_004
## Not run: 
SMC  <- get.geotop.inpts.keyword.value("SoilLiqContentProfileFile",
                                       wpath=wpath,data.frame=TRUE,date_field="Date12.DDMMYYYYhhmm.",
                                       formatter="%04d")

SMCz  <- get.geotop.inpts.keyword.value("SoilLiqContentProfileFile",
                                        wpath=wpath,data.frame=TRUE,date_field="Date12.DDMMYYYYhhmm.",
                                        formatter="%04d",zlayer.formatter="z%04d")

## End(Not run)
```

## Related projects

- [geotopbricks_doc](https://github.com/ecor/geotopbricks_doc): example simulations, scripts and conference material.
- [geotopshinyapp](https://github.com/ecor/geotopshinyapp): a Shiny app built on geotopbricks to explore and compare GEOtop simulations (maps, weather forcings, control points, soil profiles, discharge with goodness-of-fit scores).
- [GEOtop](http://www.geotop.org): the hydrological model.

## Presentations

- useR! 2019, Toulouse (France), 10 July 2019 — [video](https://www.youtube.com/watch?v=sKMCyoOnpf8)

## Citation

```r
citation("geotopbricks")
```

GEOtop is described in Endrizzi et al. (2014), *GEOtop 2.0: simulating the combined energy and water balance at and below the land surface accounting for soil freezing, snow cover and terrain effects*, Geoscientific Model Development, 7, 2831–2857, https://doi.org/10.5194/gmd-7-2831-2014.

## License

GPL (>= 3). Author and maintainer: Emanuele Cordano ([ORCID 0000-0002-3508-5898](https://orcid.org/0000-0002-3508-5898)).
