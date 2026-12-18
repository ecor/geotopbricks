NULL
#
#' brickFromOutputSoil3DTensor
#' 
#' Extracts a brick (3D soil variable) or a raster layer (2D map) from the output maps of a GEOtop simulation at a given date and time.
#' 
#' @param x string. GEOtop keyword of the output variable to import, as written in the \code{geotop.inpts} file (e.g. \code{"SoilLiqContentTensorFile"} or \code{"SnowDepthMapFile"}). Its value in \code{geotop.inpts} is the prefix (path) of the output map files. See Details for the supported keywords.
#' @param when \code{\link{POSIXct-class}} date(s) and time(s) at which the variable \code{x} is requested. The map written at the output time step that contains \code{when} is returned.
#' @param layers number of soil layers, or GEOtop keyword from which it is read (e.g. \code{"SoilLayerThicknesses"} or \code{"SoilFile"}). Default is \code{"SoilLayerThicknesses"}. Not used for 2D maps.
#' @param timestep interval between two consecutive output maps. Either a number, in seconds, or the GEOtop keyword of \code{geotop.inpts} that sets the output interval of the maps, whose value is in hours (\code{"OutputSoilMaps"}, \code{"OutputSurfEBALMaps"}, \code{"OutputMeteoMaps"}, \code{"OutputVegetationMaps"}, \code{"OutputSnowMaps"} or \code{"OutputGlacierMaps"}). By default it is the interval keyword of \code{x}, given by \code{\link{geotop_output_mapfile_timestep_keyword}} (\code{"OutputSoilMaps"} for keywords that are not in its table).
#' @param suffix character string with the decimal formatter used by GEOtop in the file names of 3D outputs (layer and time index). Default is \code{"L\%04dN\%04d.asc"}. It is recommended to keep the default value.
#' @param time_formatter,suffix_one.layer character strings with the decimal formatter of the time index in the output file names; \code{suffix_one.layer} is used for 2D maps. Defaults are \code{"N\%04d"} and \code{"N\%04d.asc"}. It is recommended to keep the default values.
#' @param wpath,tz,use.read.raster.from.url see \code{\link{get.geotop.inpts.keyword.value}}. \code{wpath} is the working directory (or URL) of the simulation.
#' @param projfile name of the \code{*.proj} file with the CRS of the maps. See \code{\link{get.geotop.inpts.keyword.value}}. Default is \code{"geotop.proj"}. If it is \code{NULL} or \code{NA}, or the file does not exist, it is not read. If \code{use.read.raster.from.url} is \code{TRUE} and \code{projfile} is neither \code{NULL} nor \code{NA}, the \code{*.proj} file is searched at the URL.
#' @param crs,start.from.zero see \code{\link{brick.decimal.formatter}}. If \code{crs} is not \code{NULL} (default), \code{projfile} is ignored.
#' @param one.layer logical value. If \code{TRUE} a \code{\link[raster]{RasterLayer-class}} object (2D map) is returned, otherwise a \code{\link[raster]{RasterBrick-class}} object (one layer per soil layer). Default for \code{brickFromOutputSoil3DTensor} is \code{FALSE}; \code{rasterFromOutput2DMap} sets it to \code{TRUE}.
#' @param start_date_key,end_date_key initial and final dates and times of the GEOtop simulation, or the respective keywords of the \code{*.inpts} file (default: \code{"InitDateDDMMYYYYhhmm"} and \code{"EndDateDDMMYYYYhhmm"}). They are used, together with \code{timestep}, to find the index of the output map at time \code{when}.
#' @param secondary.suffix optional string added at the end of the map file name, e.g. \code{"TOTAL"} or \code{"SNOW"} for the precipitation maps. Default is \code{NULL} (no secondary suffix).
#' @param only.map.filename logical value. If \code{TRUE}, only the map file names are returned and the maps are not imported. Default is \code{FALSE}.
#' @param add_suffix_dir,... additional arguments for \code{\link{get.geotop.inpts.keyword.value}} or \code{\link{brickFromOutputSoil3DTensor}}.
#'  
#' @rdname brickFromOutputSoil3DTensor
#' @author Emanuele Cordano
#' 
#' @details \code{brickFromOutputSoil3DTensor} and \code{rasterFromOutput2DMap} return 3D or 2D \code{\link[raster]{Raster-class}} objects respectively. \code{rasterFromOutput2DMap} is a wrapper of \code{brickFromOutputSoil3DTensor} with \code{one.layer=TRUE}.
#' 
#' The argument \code{x} is the name of a GEOtop output keyword. In \code{geotop.inpts} each of these keywords sets the prefix of the files written by GEOtop for that variable (e.g. \code{SoilLiqContentTensorFile = "output-tensors/thetaliq"}); a keyword that is not set in \code{geotop.inpts} means that the variable has not been written. The keywords that can be used as \code{x} are listed below, each with a short description. Maps are written every \code{Output*Maps} hours (\code{OutputSoilMaps}, \code{OutputSurfEBALMaps}, \code{OutputMeteoMaps}, \code{OutputVegetationMaps}, \code{OutputSnowMaps}, \code{OutputGlacierMaps}): for each keyword the interval keyword is given; it is the default value of \code{timestep} (see \code{\link{geotop_output_mapfile_timestep_keyword}}).
#' 
#' \strong{3D soil variables}, for \code{brickFromOutputSoil3DTensor} (one raster layer per soil layer):
#' \describe{
#'   \item{\code{"SoilTempTensorFile"}}{soil temperature of each layer [degC] at the output time. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"SoilAveragedTempTensorFile"}}{soil temperature of each layer [degC], averaged over the output interval. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"SoilLiqContentTensorFile"}}{volumetric liquid water content of each layer [-] at the output time. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"SoilAveragedLiqContentTensorFile"}}{volumetric liquid water content of each layer [-], averaged over the output interval. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"SoilIceContentTensorFile"}}{volumetric ice content of each layer [-] at the output time. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"SoilAveragedIceContentTensorFile"}}{volumetric ice content of each layer [-], averaged over the output interval. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"SoilLiqWaterPressTensorFile"}}{liquid water pressure head of each layer [mm] at the output time. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"SoilTotWaterPressTensorFile"}}{total water pressure head of each layer [mm] at the output time, computed from the total (liquid + ice) water content; it can be positive in frozen or saturated layers. Interval keyword: \code{OutputSoilMaps}.}
#' }
#' 
#' If the keyword \code{SoilPlotDepths} is set in \code{geotop.inpts}, the 3D soil variables are written at those depths instead of at the soil layers, so the raster layers correspond to \code{SoilPlotDepths}.
#' 
#' \strong{2D maps}, for \code{rasterFromOutput2DMap}:
#' \describe{
#'   \item{\code{"FirstSoilLayerTempMapFile"}}{temperature of the first soil layer [degC] at the output time. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"FirstSoilLayerAveragedTempMapFile"}}{temperature of the first soil layer [degC], averaged over the output interval. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"FirstSoilLayerLiqContentMapFile"}}{liquid water content of the first soil layer [-] at the output time. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"FirstSoilLayerIceContentMapFile"}}{ice content of the first soil layer [-] at the output time. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"LandSurfaceWaterDepthMapFile"}}{depth of the water above the land surface [mm] (positive pressure head at the surface, measured vertically). Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"ChannelSurfaceWaterDepthMapFile"}}{water depth in the channel cells [mm]; no value outside the channel network. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"NetRadiationMapFile"}}{net radiation (net short-wave + net long-wave) [W m-2], averaged over the output interval. Interval keyword: \code{OutputSurfEBALMaps}.}
#'   \item{\code{"InLongwaveRadiationMapFile"}}{incoming long-wave radiation [W m-2], averaged over the output interval. Interval keyword: \code{OutputSurfEBALMaps}.}
#'   \item{\code{"NetLongwaveRadiationMapFile"}}{net long-wave radiation [W m-2], averaged over the output interval. Interval keyword: \code{OutputSurfEBALMaps}.}
#'   \item{\code{"NetShortwaveRadiationMapFile"}}{net short-wave radiation [W m-2], averaged over the output interval. Interval keyword: \code{OutputSurfEBALMaps}.}
#'   \item{\code{"InShortwaveRadiationMapFile"}}{incoming short-wave radiation [W m-2], averaged over the output interval. Interval keyword: \code{OutputSurfEBALMaps}.}
#'   \item{\code{"DirectInShortwaveRadiationMapFile"}}{direct (beam) component of the incoming short-wave radiation [W m-2], averaged over the output interval. Interval keyword: \code{OutputSurfEBALMaps}.}
#'   \item{\code{"ShadowFractionTimeMapFile"}}{fraction of the sunlit time steps of the output interval in which the cell is in shadow [-]; -1 when the sun never rose in the interval. Interval keyword: \code{OutputSurfEBALMaps}.}
#'   \item{\code{"SurfaceHeatFluxMapFile"}}{ground (surface) heat flux [W m-2], averaged over the output interval. Interval keyword: \code{OutputSurfEBALMaps}.}
#'   \item{\code{"SurfaceSensibleHeatFluxMapFile"}}{sensible heat flux [W m-2], averaged over the output interval. Interval keyword: \code{OutputSurfEBALMaps}.}
#'   \item{\code{"SurfaceLatentHeatFluxMapFile"}}{latent heat flux [W m-2], averaged over the output interval. Interval keyword: \code{OutputSurfEBALMaps}.}
#'   \item{\code{"SurfaceTempMapFile"}}{surface temperature [degC], averaged over the output interval. Interval keyword: \code{OutputSurfEBALMaps}.}
#'   \item{\code{"PrecipitationMapFile"}}{precipitation [mm] of the last model time step before the output time; two files are written, total precipitation (\code{secondary.suffix="TOTAL"}) and snowfall (\code{secondary.suffix="SNOW"}). Interval keyword: \code{OutputMeteoMaps}.}
#'   \item{\code{"CanopyInterceptedWaterMapFile"}}{water stored on the canopy [mm]; two files are written, liquid water (\code{secondary.suffix="water"}) and snow (\code{secondary.suffix="snow"}). Interval keyword: \code{OutputVegetationMaps}.}
#'   \item{\code{"SnowDepthMapFile"}}{snow depth [mm] at the output time. Interval keyword: \code{OutputSnowMaps}.}
#'   \item{\code{"GlacierDepthMapFile"}}{glacier depth [mm] at the output time. Interval keyword: \code{OutputGlacierMaps}.}
#'   \item{\code{"SnowMeltedMapFile"}}{snow melt [mm] cumulated over the output interval. Interval keyword: \code{OutputSnowMaps}.}
#'   \item{\code{"SnowSublMapFile"}}{snow sublimation [mm] cumulated over the output interval. Interval keyword: \code{OutputSnowMaps}.}
#'   \item{\code{"GlacierMeltedMapFile"}}{glacier melt [mm] cumulated over the output interval. Interval keyword: \code{OutputGlacierMaps}.}
#'   \item{\code{"GlacierSublimatedMapFile"}}{glacier sublimation [mm] cumulated over the output interval. Interval keyword: \code{OutputGlacierMaps}.}
#'   \item{\code{"AirTempMapFile"}}{air temperature [degC], averaged over the output interval. Interval keyword: \code{OutputMeteoMaps}.}
#'   \item{\code{"WindSpeedMapFile"}}{wind speed [m s-1], averaged over the output interval. Interval keyword: \code{OutputMeteoMaps}.}
#'   \item{\code{"WindDirMapFile"}}{wind direction [deg], averaged over the output interval. Interval keyword: \code{OutputMeteoMaps}.}
#'   \item{\code{"RelHumMapFile"}}{relative humidity, averaged over the output interval. Interval keyword: \code{OutputMeteoMaps}.}
#'   \item{\code{"SWEMapFile"}}{snow water equivalent [mm] at the output time (a snow density map is written with the suffix \code{"DENSITY"}). Interval keyword: \code{OutputSnowMaps}.}
#'   \item{\code{"GlacierWaterEqMapFile"}}{glacier water equivalent [mm] at the output time. Interval keyword: \code{OutputGlacierMaps}.}
#'   \item{\code{"SnowDurationMapFile"}}{time with snow cover during the output interval [days]. Interval keyword: \code{OutputSnowMaps}.}
#'   \item{\code{"ThawedSoilDepthMapFile"}}{thawed soil (active layer) depth [mm], found scanning the soil column from the bottom upwards; it equals the whole soil depth when the deepest layer is not frozen. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"ThawedSoilDepthFromAboveMapFile"}}{depth of the frozen soil near the surface [mm], found scanning the soil column from the surface downwards; 0 when the first layer is not frozen. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"WaterTableDepthMapFile"}}{water table depth [mm] (depth where the total pressure head is 0), found scanning upwards from the bottom of the thawed soil. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"WaterTableDepthFromAboveMapFile"}}{depth of the first water table from the surface [mm] (e.g. a perched water table), found scanning downwards from the third soil layer (the first one if there are 3 layers or fewer). Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"NetPrecipitationMapFile"}}{net precipitation reaching the soil surface [mm], cumulated over the output interval. Interval keyword: \code{OutputSoilMaps}.}
#'   \item{\code{"EvapotranspirationFromSoilMapFile"}}{evapotranspiration from the soil (sum over the soil layers) [mm], cumulated over the output interval. Interval keyword: \code{OutputSoilMaps}.}
#' }
#' 
#' The descriptions refer to GEOtop 3.0 (\url{https://github.com/geotopmodel/geotop}, branch \code{v3.0}, files \code{src/geotop/keywords.h}, \code{src/geotop/output.cc} and \code{src/geotop/tables.cc}); other GEOtop versions may use different keyword names (e.g. \code{ThawedDepthMapFile} or \code{IceLiqContentTensorFile} in the GEOtop user manual, \url{https://geotopmodel.github.io/geotop/materials/geotop_manuale.pdf}).
#' 
#' @seealso \code{\link{get.geotop.inpts.keyword.value}},\code{\link{brick.decimal.formatter}}
#'
#' @export
#' 
#' @examples 
#' 
#' library(geotopbricks)
#' \donttest{
#' # Example data (for educational use only) are read from the web:
#' # the example runs only if an internet connection is available.
#' if (requireNamespace("curl", quietly = TRUE) && curl::has_internet()) {
#'   wpath <- 'https://raw.githubusercontent.com/ecor/geotopbricks_doc/master/simulations/idroclim_test1'
#'   ## URL path (RAW VERSION) of 
#'   ## https://github.com/ecor/geotopbricks_doc/tree/master/simulations/idroclim_test1
#'   x <- "SoilLiqContentTensorFile"
#'   tz <-  "Etc/GMT-1"
#'   when <- as.POSIXct("2002-03-22",tz=tz)
#' 
#'   # a 3D soil variable (one raster layer per soil layer)
#'   b <- brickFromOutputSoil3DTensor(x,when=when,wpath=wpath,tz=tz,use.read.raster.from.url=TRUE)
#' 
#'   # a 2D map
#'   x_e <- "SnowDepthMapFile"
#'   m <- rasterFromOutput2DMap(x_e,when=when,wpath=wpath,timestep="OutputSnowMaps",
#'                              tz=tz,use.read.raster.from.url=TRUE)
#'   ## NOTE: set use.read.raster.from.url=FALSE (default) 
#'   # if the "wpath" directory is in the local file system.
#'   plot(m)
#' }
#' }







brickFromOutputSoil3DTensor <- function(x,when,layers="SoilLayerThicknesses",one.layer=FALSE,suffix="L%04dN%04d.asc",time_formatter="N%04d",suffix_one.layer="N%04d.asc",wpath=NULL,tz="A",start_date_key="InitDateDDMMYYYYhhmm",end_date_key="EndDateDDMMYYYYhhmm",timestep=geotop_output_mapfile_timestep_keyword(x),use.read.raster.from.url=FALSE,crs=NULL,projfile="geotop.proj",start.from.zero=FALSE,secondary.suffix=NULL,only.map.filename=FALSE,add_suffix_dir=NULL,...) {
	
	out <- NULL

	
	if (is.null(crs)) { 
		
		cond <- (!is.null(wpath)) | is.null(projfile) | is.na(projfile)
		if (cond) { 
			projfile <- paste(wpath,projfile,sep="/")
			
			
			cond <- file.exists(projfile) ###| use.read.raster.from.url
			crs <- getProjection(projfile,cond=cond)
		#	if (cond) {
		#	#	crs <- readLines(projfile,warn=FALSE)
		#		crs <- scan(projfile,what="list",sep="\n",n=1)
		#		
		#	}
		}
	}
	
	
	
	
	start_s <- geotopbricks::get.geotop.inpts.keyword.value(start_date_key,date=TRUE,wpath=wpath,tz=tz,add_suffix_dir=NULL,...) ###wpath=wpath,tz="A")
	end_s <- geotopbricks::get.geotop.inpts.keyword.value(end_date_key,date=TRUE,wpath=wpath,tz=tz,add_suffix_dir=NULL,...) ###wpath=wpath,tz="A")
	
	
	if (!is.numeric(timestep)) timestep <- geotopbricks::get.geotop.inpts.keyword.value(timestep,wpath=wpath,numeric=TRUE,add_suffix_dir=NULL,...)*3600 
	
	time <- seq(from=start_s,to=end_s,by=timestep)
	
	
	
	if (is.numeric(layers)) {
	
		if ((length(layers)==1) & (layers[1]>1)) layers <- 1:layers 
		if ((length(layers)==1) & (layers[1]=1)) one.layer <- TRUE
	
	} else {
		
		if (layers=="SoilLayerThicknesses") {
		
			###get.geotop.inpts.keyword.value("SoilLayerThicknesses",numeric=TRUE,wpath=wpath,...)
			layers <- geotopbricks::get.geotop.inpts.keyword.value("SoilLayerThicknesses",numeric=TRUE,wpath=wpath,add_suffix_dir=NULL,...) ####wpath=wpath)
			###print(layers)
			if (is.null(layers)) {
				layers <-  "SoilParFile"
			} else {
				
		#		layers <- 1:length(layers)
			}	
				
		} 
		
		if (layers[1]=="SoilParFile") {
			
			
			headerDz <- geotopbricks::get.geotop.inpts.keyword.value("HeaderSoilDz",wpath=wpath,add_suffix_dir=NULL,...)[1]
			if (is.null(headerDz)) headerDz <- "Dz"
			layers <- geotopbricks::get.geotop.inpts.keyword.value("SoilParFile",wpath=wpath,add_wpath=TRUE,data.frame=TRUE,level=1,date_field=NULL,add_suffix_dir=NULL,...)[,headerDz]
			
		
			

		} 
		
		
		if (!is.numeric(layers) | (length(layers)==1)) {
		
		### SoilLayerNumber
			
			nl <- geotopbricks::get.geotop.inpts.keyword.value("SoilLayerNumber",numeric=TRUE,wpath=wpath,add_suffix_dir=NULL,...)[1]
			if (!is.null(nl)) layers <- 1:nl
		
		} 
		
		
		if (!is.numeric(layers)) {
			
			warning("Layers Not Numeric 1:2 by Defalut!")
			layers <- 1:2
			
		}
		
		
	}
	
	map.prefix <- geotopbricks::get.geotop.inpts.keyword.value(x,numeric=FALSE,date=FALSE,wpath=wpath,add_wpath=TRUE,add_suffix_dir=add_suffix_dir,...)
	
	
	if (!is.null(secondary.suffix)) {
			
		map.prefix <- paste(map.prefix,secondary.suffix,sep="")
		
	}
	
	
	
	
	
	print(paste("Maps to import:",length(when),"from",as.character(when[1]),"to",as.character(when[length(when)]),sep=" "))
	message("Important bug solved from 1.3.7.3, previous versions (<= 1.3.7.2) could return slightly different results!")
	time <- time[-1]
	out <- lapply(X=when,FUN=function(whenx,map.prefix,suffix,crs,layers,start.from.zero,one.layer,time,timestep) {
		
		message(paste("Importing",as.character(whenx),sep=" "))
		
		t_index <- abs(as.numeric((whenx-time),units="secs"))<timestep
	
		
		index <- 1
		n <- which(t_index)[index]
				
		if (length(n)>0) {
					
				n <- n[1]
					
		} 		
				
				
		if (!is.na(n)) {
		
			##
			##  
			##
			##
			#suffix <- str_split(suffix,"N")[[1]]
			#suffix[2] <- sprintf(suffix[2],n)
			time_formatter_n <- sprintf(time_formatter,n)
			
			if (one.layer) {
		
				suffix <- str_replace(suffix_one.layer,time_formatter,time_formatter_n)
			## rc 20151218
			
			#####	suffix <- paste("N",suffix[2],sep="")
			
			
			} else {	
				
				suffix <- str_replace(suffix,time_formatter,time_formatter_n)
			#######	suffix <- str_replace(suffix,time_formatter,time_formatter_n)
				
				####suffix <- paste(suffix,collapse="N")
			}	
		
			map.filename <- paste(map.prefix,suffix,sep="")
			message(paste("As ",as.character(time[n]),sep=" "))
		
			if (only.map.filename==TRUE) {
			
				out <- map.filename
			
			} else if (one.layer) {
			
				if (use.read.raster.from.url) {				
					out <- read.raster.from.url(x=map.filename)
				} else {
					out <- raster(map.filename)
				}
			
				if (!is.null(crs)) {
					projection(out) <- crs
				}
			
			
			} else {
				
				message(map.filename)
				out <- brick.decimal.formatter(map.filename,nlayers=length(layers),use.read.raster.from.url=use.read.raster.from.url,start.from.zero=start.from.zero,crs=crs)
		
				if (start.from.zero) {
			
					names(out) <- paste("L",0:length(layers),sep="")
				} else {
					names(out) <- paste("L",1:length(layers),sep="")
			
				}
		
				names(out)[1:length(layers)] <- paste(names(out)[1:length(layers)],layers,sep="_")
			} 

		
		} else {
		
		out <- NULL
		}
	
		return(out)
	},map.prefix=map.prefix,suffix=suffix,crs=crs,layers=layers,start.from.zero=start.from.zero,one.layer=one.layer,time=time,timestep=timestep)
	
	
	
	names(out) <- strftime(when,tz=tz,format="DATE-TIME %Y-%m-%d %H:%M")
	
	
	
	if (length(out)==1) out <- out[[1]]
	
	return(out)
	
	
}

NULL 
#'
#' 
#' @rdname brickFromOutputSoil3DTensor
#' @export 

rasterFromOutput2DMap <- function(x,when,...) {
	
	
	out <- geotopbricks::brickFromOutputSoil3DTensor(x=x,when=when,layers=1,one.layer=TRUE,...)
	return(out)
	
}


