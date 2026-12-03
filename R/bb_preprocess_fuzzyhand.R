#' @title Updates the HAND raster based on fuzzy dinf downslope tracing
#'
#' @description
#' Updates the existing HAND raster by taking the minimum HAND value of cells that each
#' cell is connected to through downslope dinf tracing.
#'
#' @param bbopt blackbird options object
#' @param handfunction method used to compute the updated HAND values (options 'weightedmean','min')
#' @return {\code{TRUE} if processed properly}
#
#' @examples
#' # IOU examples
#'
#' @importFrom terra rast writeRaster crs res
#' @importFrom raster raster extract rasterize
#' @export bb_preprocess_fuzzyhand
bb_preprocess_fuzzyhand <- function(bbopt=NULL,
                                    handfunction="weightedmean") {

  if (is.null(bbopt)) {
    stop("bbopt is required")
  }

  workingfolder <- bbopt$workingfolder

  dem <- bb_get_demraster(workingfolder)
  dem <- as.vector(dem)
  hand <- bb_get_handraster(workingfolder)
  hand <- as.vector(hand)

  rpp <- as.vector(unlist(bb_get_rppvec(workingfolder,returnobject=TRUE)))
  allids <- bb_get_allids(workingfolder,returnobject=TRUE)
  allrww <- bb_get_allrww(workingfolder,returnobject=TRUE)
  validcells <- as.vector(unlist(bb_get_validcells(workingfolder,returnobject=TRUE)))

  # get all cells with multiple IDs (can maybe skip rpp, since single cell ones will already be rpp)
  mmid <- which(allids[,2]!=-1)

  # indexing!
  # mmid refers to place in validcells
  # allids same length as validcells
  # value in validcells refers to full dimension of dem/hand raster
  # value in allids refers to pourpoint ID

  # rebuild HAND raster
  for (i in mmid) {

    ids <- allids[i,]
    wts <- allrww[i,]
    keep <- !is.na(ids) &
        !is.na(wts) &
        ids > 0 &
        wts > 0

    ids <- ids[keep]
    wts <- wts[keep]

    elev <- dem[validcells[i]]

    pp_cells <- sapply(ids, function(x) which(rpp == x)[1])
    pp_elev <- dem[pp_cells]

    handvals <- elev - pp_elev

    # filter out negative hand values
    handkeep <- which(handvals>0)

    # update hand value if any left to evaluate
    if (length(handkeep)>0) {
      if (handfunction == "min") {
        hand[validcells[i]] <- min(handvals[handkeep])
      } else {
        hand[validcells[i]] <- stats::weighted.mean(handvals[handkeep], w=wts[handkeep])
      }
    }
  }

  # save as fuzzy hand raster
  hr <- bb_get_handraster(bbopt$workingfolder)
  values(hr) <- hand

  writeRaster(hr,
              bb_get_fuzzyhandraster(workingfolder,returnobject=FALSE),
              overwrite=TRUE)

  return(TRUE)
}
