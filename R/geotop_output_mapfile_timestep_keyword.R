#' Output-interval keyword of a GEOtop output map file
#'
#' Returns the \code{geotop.inpts} keyword that sets the time interval between two consecutive output maps of a GEOtop output (map or tensor) keyword, e.g. \code{"OutputSnowMaps"} for \code{"SnowDepthMapFile"}. It is the default value of the argument \code{timestep} of \code{\link{brickFromOutputSoil3DTensor}} and \code{\link{rasterFromOutput2DMap}}.
#'
#' @param x character vector of GEOtop output keywords (e.g. \code{"SoilLiqContentTensorFile"}, \code{"NetRadiationMapFile"}).
#' @param default keyword returned for the keywords that are not in the table. Default is \code{"OutputSoilMaps"}.
#'
#' @return character vector, with the same length as \code{x}, of output-interval keywords: \code{"OutputSoilMaps"}, \code{"OutputSurfEBALMaps"}, \code{"OutputMeteoMaps"}, \code{"OutputVegetationMaps"}, \code{"OutputSnowMaps"} or \code{"OutputGlacierMaps"}.
#'
#' @details The correspondence refers to GEOtop 3.0 (\url{https://github.com/geotopmodel/geotop}, branch \code{v3.0}, \code{src/geotop/output.cc}). Without arguments, the whole table is returned as a named character vector. See \code{\link{brickFromOutputSoil3DTensor}} for a description of each output keyword.
#'
#' @author Emanuele Cordano
#' @export
#' @seealso \code{\link{brickFromOutputSoil3DTensor}}
#'
#' @examples
#' geotop_output_mapfile_timestep_keyword("SnowDepthMapFile")
#' geotop_output_mapfile_timestep_keyword(c("NetRadiationMapFile", "SoilTotWaterPressTensorFile"))
#' ## whole table
#' geotop_output_mapfile_timestep_keyword()
#'
geotop_output_mapfile_timestep_keyword <- function(x = NULL, default = "OutputSoilMaps") {

  table <- c(
    SoilTempTensorFile                   = "OutputSoilMaps",
    SoilAveragedTempTensorFile           = "OutputSoilMaps",
    SoilLiqContentTensorFile             = "OutputSoilMaps",
    SoilAveragedLiqContentTensorFile     = "OutputSoilMaps",
    SoilIceContentTensorFile             = "OutputSoilMaps",
    SoilAveragedIceContentTensorFile     = "OutputSoilMaps",
    SoilLiqWaterPressTensorFile          = "OutputSoilMaps",
    SoilTotWaterPressTensorFile          = "OutputSoilMaps",
    FirstSoilLayerTempMapFile            = "OutputSoilMaps",
    FirstSoilLayerAveragedTempMapFile    = "OutputSoilMaps",
    FirstSoilLayerLiqContentMapFile      = "OutputSoilMaps",
    FirstSoilLayerIceContentMapFile      = "OutputSoilMaps",
    LandSurfaceWaterDepthMapFile         = "OutputSoilMaps",
    ChannelSurfaceWaterDepthMapFile      = "OutputSoilMaps",
    NetRadiationMapFile                  = "OutputSurfEBALMaps",
    InLongwaveRadiationMapFile           = "OutputSurfEBALMaps",
    NetLongwaveRadiationMapFile          = "OutputSurfEBALMaps",
    NetShortwaveRadiationMapFile         = "OutputSurfEBALMaps",
    InShortwaveRadiationMapFile          = "OutputSurfEBALMaps",
    DirectInShortwaveRadiationMapFile    = "OutputSurfEBALMaps",
    ShadowFractionTimeMapFile            = "OutputSurfEBALMaps",
    SurfaceHeatFluxMapFile               = "OutputSurfEBALMaps",
    SurfaceSensibleHeatFluxMapFile       = "OutputSurfEBALMaps",
    SurfaceLatentHeatFluxMapFile         = "OutputSurfEBALMaps",
    SurfaceTempMapFile                   = "OutputSurfEBALMaps",
    PrecipitationMapFile                 = "OutputMeteoMaps",
    CanopyInterceptedWaterMapFile        = "OutputVegetationMaps",
    SnowDepthMapFile                     = "OutputSnowMaps",
    GlacierDepthMapFile                  = "OutputGlacierMaps",
    SnowMeltedMapFile                    = "OutputSnowMaps",
    SnowSublMapFile                      = "OutputSnowMaps",
    GlacierMeltedMapFile                 = "OutputGlacierMaps",
    GlacierSublimatedMapFile             = "OutputGlacierMaps",
    AirTempMapFile                       = "OutputMeteoMaps",
    WindSpeedMapFile                     = "OutputMeteoMaps",
    WindDirMapFile                       = "OutputMeteoMaps",
    RelHumMapFile                        = "OutputMeteoMaps",
    SWEMapFile                           = "OutputSnowMaps",
    GlacierWaterEqMapFile                = "OutputGlacierMaps",
    SnowDurationMapFile                  = "OutputSnowMaps",
    ThawedSoilDepthMapFile               = "OutputSoilMaps",
    ThawedSoilDepthFromAboveMapFile      = "OutputSoilMaps",
    WaterTableDepthMapFile               = "OutputSoilMaps",
    WaterTableDepthFromAboveMapFile      = "OutputSoilMaps",
    NetPrecipitationMapFile              = "OutputSoilMaps",
    EvapotranspirationFromSoilMapFile    = "OutputSoilMaps"
  )

  if (is.null(x)) return(table)
  out <- unname(table[x])
  out[is.na(out)] <- default
  out
}
