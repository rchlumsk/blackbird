#' @title Preprocess step to burn the existing channel into the flow accumulation layer
#'
#' @description
#' Adjusts the flow accumulation layer with the existing rivershp
#'
#' @param rivershp river shapefile as sf object
#' @param bbopt blackbird options object
#' @param overwrite if \code{TRUE}, will overwrite any written files
#' @param return_raster whether to return raster (default \code{TRUE})
#'
#' @return \item{flowacc}{returns the updated flow accumulation raster, or \code{TRUE} if \code{return_raster == FALSE}}
#
#' @details
#' Important step when the DEM does not cover the entire watershed, therefore upstream areas of the
#' watershed can get missed from the general flow accumulation. Here, the initial flow accumulation is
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
#' @export bb_preprocess_flowacc_burnin
bb_preprocess_flowacc_burnin <- function(rivershp=NULL,
                               bbopt=NULL,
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
    flow_acc_file <- bb_get_flowaccraster(workingfolder = workingfolder, returnobject = FALSE)
  } else {
    demcond_file <- bb_get_euclideandistcondraster(workingfolder = workingfolder, returnobject = FALSE)
    flow_acc_file <- bb_get_euclideandistflowaccraster(workingfolder = workingfolder, returnobject = FALSE)
  }
  if (!file.exists(demcond_file)) {
    stop("demcond file does not exist and is required")
  }
  if (!file.exists(flow_acc_file)) {
    stop("flowacc file does not exist and is required")
  }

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

  # if using interp hand, compute downid
  # if (grep("interp", bbopt$interpolation_postproc_method)==1) {
  #   pourpoints <- bb_network_calcdownid(pourpoints,rivershp)
  # } else {
  #   warning("Since bbopt$interpolation_postproc_method does not contain an interp method, downid on HAND pourpoints not computed")
  # }

  pourpoints <- bb_network_calcdownid(pourpoints,rivershp)
  colnames(pourpoints) <- gsub("downid","downID",colnames(pourpoints)) # for matching later attributes


  # get max flowacc from raster
  flowacc <- terra::rast(flow_acc_file)
  maxacc <- max(flowacc[!is.na(flowacc)])

  # calc flowacc addition in each point
  # graph from downID relationships
  g <- graph_from_data_frame(
    data.frame(
      from = pourpoints$pointid,
      to = pourpoints$downID
    ),
    directed = TRUE
  )

  # identify sources (no incoming edges)
  sources <- V(g)[degree(g, mode = "in") == 0]

  # initialize
  pourpoints$value <- NA_real_
  pourpoints$value[match(names(sources), pourpoints$pointid)] <- maxacc

  # process upstream -> downstream
  ord <- as_ids(topo_sort(g, mode = "out"))

  for (v in ord) {

    # skip headwaters already seeded
    if (!is.na(pourpoints$value[match(v, pourpoints$pointid)]))
      next

    # immediate upstream nodes
    ups <- neighbors(g, v, mode = "in")
    up_ids <- as_ids(ups)

    # sum upstream values and add 1 for the downstream step
    pourpoints$value[match(v, pourpoints$pointid)] <-
      sum(pourpoints$value[match(up_ids, pourpoints$pointid)]) + 1
  }

  ## burn into flowacc
  cells <- cellFromXY(flowacc, st_coordinates(pourpoints))

  flowacc_updated <- flowacc

  values(flowacc_updated)[cells] <-
    values(flowacc_updated)[cells] +
    pourpoints$value

  ## overwrite and return
  if (overwrite) {
    writeRaster(flowacc_updated, flow_acc_file, overwrite=overwrite)
  }

  if (return_raster) {
    return(flowacc_updated)
  } else {
    return(TRUE)
  }
}
