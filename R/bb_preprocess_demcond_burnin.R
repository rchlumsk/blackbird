#' @title Preprocess step to burn the existing channel into the conditioned DEM layer
#'
#' @description
#' Adjusts the demcond layer with the existing rivershp
#'
#' @param rivershp river shapefile as sf object
#' @param bbopt blackbird options object
#' @param overwrite if \code{TRUE}, will overwrite any written files
#' @param return_raster whether to return raster (default \code{TRUE})
#'
#' @return \item{demcond}{returns the updated flow accumulation raster, or \code{TRUE} if \code{return_raster == FALSE}}
#
#' @details
#' Important step when the DEM does not cover the entire watershed, therefore upstream areas of the
#' watershed can get missed from the general flow accumulation. Here, the initial demcond is
#' augmented with the existing channel burned in.
#'
#' @examples
#'
#' @importFrom sf st_zm st_write st_length st_sf st_sfc st_crs st_write
#' @importFrom exactextractr exact_extract
#' @importFrom terra rast writeRaster
#' @importFrom sfnetworks as_sfnetwork activate
#' @importFrom tidygraph as_tibble
#' @importFrom dplyr mutate filter arrange select rename left_join pull row_number distinct
#' @importFrom purrr map_int map2_dbl
#' @importFrom igraph as.igraph bfs activate
#' @export bb_preprocess_demcond_burnin
bb_preprocess_demcond_burnin <- function(rivershp=NULL,
                               bbopt=NULL,
                               burndepth=0.5,
                               rerun_flowaccdir=TRUE,
                               overwrite=TRUE,
                               return_raster=TRUE) {
  # dem=NULL
  # flowdir=NULL
  # rivershp=NULL
  # removesinks_method="breach_leastcost"
  # overwrite=TRUE
  # return_raster=TRUE

  if (!return_raster & !overwrite) {
    stop("Must select return_raster and/or overwrite, cannot set both to FALSE")
  }

  if (is.null(bbopt) | "bb_options" %notin% class(bbopt)) {
    stop("bb_options class object bbopt is required")
  }

  if (bbopt$sample_linepoints_dist < 0) {
    stop("bbopt$sample_linepoints_dist must be > 0")
  }
  demres <- bb_get_demres(bbopt)
  if (bbopt$sample_linepoints_dist > demres*1.05) {
     warning("highly recommended to set the bbopt$sample_linepoints_dist to the demres for this function")
  }
  # if (bbopt$removesinks_dist < 0) {
  #   stop("bbopt$removesinks_dist must be > 0")
  # }
  # if (bbopt$pourpoint_snap_dist < 0) {
  #   stop("bbopt$pourpoint_snap_dist must be > 0")
  # }
  if (is.null(bbopt$workingfolder) | bbopt$workingfolder=="") {
    stop("bbopt$workingfolder must not be empty!")
  }

  workingfolder <- bbopt$workingfolder

  ## watershed delineation ----
  # dem_raster_file <- tempfile(pattern="dem_", tmpdir=workingfolder, fileext=".tif")
  dem_file <- bb_get_demraster(workingfolder = workingfolder, returnobject = FALSE) # file.path(workingfolder, "bb_dem.tif")

  if (!file.exists(dem_file)) {
    stop("need to pre-process dem prior to hand calculations")
  }

  if (!bbopt$use_euclidean) {
    demcond_file <- bb_get_demcondraster(workingfolder = workingfolder, returnobject = FALSE)
    # flow_acc_file <- bb_get_flowaccraster(workingfolder = workingfolder, returnobject = FALSE)
  } else {
    demcond_file <- bb_get_euclideandistcondraster(workingfolder = workingfolder, returnobject = FALSE)
    # flow_acc_file <- bb_get_euclideandistflowaccraster(workingfolder = workingfolder, returnobject = FALSE)
  }
  if (!file.exists(demcond_file)) {
    stop("demcond file does not exist and is required")
  }
  # if (!file.exists(flow_acc_file)) {
  #   stop("flowacc file does not exist and is required")
  # }

  # get pour points and write acc to points
  if (is.null(rivershp) ) {
    rivershp <- bb_get_rivershp(workingfolder)
  }
  # snapped_pourpoint_file <- bb_get_snappedpourpointshand(workingfolder = workingfolder, returnobject = FALSE)
  # pourpoint_file <- bb_get_pourpointshand(workingfolder = workingfolder, returnobject = FALSE)
  pourpoints <- bb_sample_linepoints_multiple(lineshp = rivershp, pointdist = bbopt$sample_linepoints_dist,
                                              firstpoint = TRUE, lastpoint = TRUE,
                                              min_end_offset = demres,
                                              add_info_cols = c("reachID","downID")) # keep reachID for interp in postproc
  pourpoints <- dplyr::distinct(pourpoints)
  pourpoints$pointid <- seq(1,nrow(pourpoints))
  colnames(pourpoints) <- gsub("downID","rchdwnID", colnames(pourpoints)) # replace this downID with the reachdwnID

  ## burn each point in by provided value
  pourpoints$burndepth <- burndepth

  ## burn into demcond
  demcond <- rast(demcond_file)
  cells <- cellFromXY(demcond, st_coordinates(pourpoints))
  demcond_updated <- demcond

  values(demcond_updated)[cells] <-
    values(demcond_updated)[cells] -
    pourpoints$burndepth

  # breach again to remove single cell depressions
  ## can get cells that drain nowhere after the channel burn in, this helps it connect to the new channel
  tf <- tempfile(fileext=".tif")
  writeRaster(demcond_updated,tf)
  tf2 <- tempfile(fileext=".tif")
  bb_wbt_removesinks(tf,out_dem=tf2, method = "breach_leastcost", dist = bbopt$removesinks_dist)
  demcond_updated <- rast(tf2)

  ## overwrite and return
  if (overwrite) {
    writeRaster(demcond_updated, demcond_file, overwrite=overwrite)
  } else {
    demcond_file <- tempfile(fileext =".tif")
    writeRaster(demcond_updated, demcond_file)
  }

  ## re-run flowacc and flowdir
  if (rerun_flowaccdir) {
    flow_acc_file <- bb_get_flowaccraster(workingfolder = workingfolder, returnobject = FALSE)
    bb_wbt_flow_accumulation(demcond_file, flow_acc_file, return_raster = FALSE)
    flow_dir_file <- bb_get_flowdirraster(workingfolder = workingfolder, returnobject = FALSE)
    bb_wbt_flow_direction(demcond_file, flow_dir_file, return_raster = FALSE)
  }

  if (return_raster) {
    return(demcond_updated)
  } else {
    return(TRUE)
  }
}
