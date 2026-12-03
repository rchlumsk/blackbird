#' @title Computes downstream pourpoint IDs using DInf Downslope Tracing
#'
#' @description
#' Performs the d-infinity downslope tracing to determine plausible downstream cells.
#' This is used to support fuzzy HAND calculations.
#'
#' @param bbopt blackbird options object
#' @param maxhand max value to filter cells to evaluate from the HAND raster
#' @param maxiter maximum iterations per cell (as percentage of DEM length)
#' @param maxcol maximum number of pourpoint elements to store for each raster cell
#' @param wwthreshold minimum threshold to store points for fuzzy HAND [0..1]
#'
#' @return {\code{TRUE} if processed properly}
#
#' @details
#'
#'
#' @examples
#'
#' # IOU examples
#'
#' @importFrom terra rast writeRaster crs res
#' @importFrom raster raster extract rasterize
#' @export bb_preprocess_downslope_trace
bb_preprocess_downslope_trace <- function(bbopt=NULL,
                          maxhand=20,maxiterpercent=0.3,
                          maxcol=30, wwthreshold=0.001) {

  # maxhand=20
  # maxiterpercent=0.3
  # maxcol=30
  # wwthreshold=0.005

  if (is.null(bbopt)) {
    stop("bbopt is required")
  }

  workingfolder <- bbopt$workingfolder

  if (!bbopt$use_euclidean) {
    dem <- bb_get_demcondraster(workingfolder,returnobject = TRUE)
  } else {
    dem <- bb_get_euclideandistcondraster(workingfolder)
  }
  dinf <- bb_get_flowdirdinfraster(workingfolder,returnobject = TRUE)   # "MadRiverProject/bb_DInf_pointer.tif"
  hand <- bb_get_handraster(workingfolder)

  # define pourpoint ID raster, with just pour point IDs
  pourpoints <- bb_get_snappedpourpointshand(workingfolder)
  rpp <- terra::rasterize(pourpoints,y=dem, field="pointid")
  rpp <- as.vector(rpp)
  rpp[is.na(rpp)] <- -1 # set NA to-1 for easier processing
  rpp <- as.integer(rpp)

  # sample elev at pourpoints
  pourpoints$elev <- terra::extract(dem,pourpoints)

  dem <- as.vector(dem)
  dem[is.na(dem)] <- -1

  hand <- as.vector(hand)
  hand[is.na(hand)] <- -1

  if (length(dem) != length(hand)) {
    stop("dem and hand not the same length, must be the same size raster.")
  }

  # update hand values to -1 where dem is -1. then remove dem
  hand[which(dem==-1)] <- -1
  rm(dem)

  dinf <- as.vector(dinf)
  dinf[is.na(dinf)] <- -1 # already -1 as NA

  # scale maxiter to percentage of hand length
  maxiter <- ceiling(maxiterpercent*length(hand))

  ## compute the ds data frame in full first ----

  # get all downslope values
  validcells <- which(dinf!=-1 & hand != -1 & hand<maxhand )
  length(validcells)

  allds <- matrix(as.numeric(t(sapply(dinf[validcells], FUN=downslope_dinf))),ncol=2)
  alldsind <- matrix(as.integer(t(sapply(dinf[validcells], FUN=downslope_dinf_ind))),ncol=2)

  # compute all directions
  rr <- bb_get_flowdirdinfraster(workingfolder,returnobject = TRUE)
  nc <- ncol(rr)

  left_edge  <- colFromCell(rr, seq_len(ncell(rr))) == 1L
  right_edge <- colFromCell(rr, seq_len(ncell(rr))) == nc

  ngb_offsets <- c(-nc-1L, -nc, -nc+1L,
                   -1L,          1L,
                   +nc-1L, +nc, +nc+1L)

  # get values of all adjacent cells
  # alldirs <- t(sapply(validcells, adj, rr=terra(dinf_path), globalsearch=FALSE))
  alldirs <- t(sapply(validcells, adj, left_edge, right_edge,
                ngb_offsets, globalsearch=FALSE))

  colnames(alldirs) <- c("NW", "N", "NE", "W", "E", "SW", "S", "SE")
  # resort to ccdirs
  ccdirs <-  c("N", "NE", "E", "SE","S","SW","W","NW")
  alldirs <- alldirs[,ccdirs]
  alldirs <- matrix(as.integer(alldirs),ncol=8)

  allcells2eval <- validcells
  allids <- matrix(NA,nrow=length(allcells2eval),ncol=maxcol) # store max of 50 pointIDs
  allrww <- matrix(NA,nrow=length(allcells2eval),ncol=maxcol) # store weights for testing

  # querying for later - moved outside of loop
  ind3 <- which(rpp!=-1)

  ## start calculations ----
  emptydem <- hand
  emptydem[emptydem>0] <- 0

  cell2valid <- rep.int(NA_integer_, ncell(rr))
  cell2valid[validcells] <- seq_along(validcells)

  rm(rr)

  ## note on indices
  # ii tracking from 1... length(allcells2eval)
  # cells tracking from 1...length(dinf), (and all other rasters)

  printthres <- floor(length(allcells2eval)/20)

  print(sprintf("starting on %i cells (0 percent of iterations)",length(allcells2eval)))

  for (ii in 1:length(allcells2eval)) {

    if (ii %% printthres == 0) {
      print(sprintf("on ii=%i out of %i (%.2f percent of iterations)",ii, length(allcells2eval), ii/length(allcells2eval)))
    }

    cells <- allcells2eval[ii]        # tracking on length dinf
    ind <- cell2valid[cells] # tracking row in alldir, etc

    if (rpp[cells]==-1) { # not a pour point cell already, run calcs

      ## reset reval and rww
      reval <- emptydem # dem*0      # binary, has raster cell been evaluated this iteration
      rww <- emptydem # dem*0        # weight raster
      rww[rww<0] <- 0 # just zero or >0 in rww

      ## first cell calculation ----
      rww[cells] <- 1 # update weights in first cell
      reval[cells] <- 1
      ds <- allds[ind,] # leave as 1 from allds
      ad <- alldirs[ind,]
      updatecells <- ad[alldsind[ind,]] # filter ad to columns in ds calc using indices
      rww[updatecells] <- ds # update weights in those cells

      if (!is.finite(rww[cells])) {
        stop(sprintf("stop1: rww is %s",rww[cells]))
      }

      ## iterate for other cells ----
      i <- 2

      ## filter update cells that are not rpp
      evalcells <- as.numeric(updatecells)

      while (i < maxiter) {

        if (i >= maxiter) {
          # print("Iteration counter hitting maxiter")
          break
        }

        if (length(evalcells)>0) {
          for (jj in 1:length(evalcells)) {

            if (rww[evalcells[jj]] != 0 & reval[evalcells[jj]] != 1 & rpp[evalcells[jj]]==-1 & dinf[evalcells[jj]] != -1 & (!is.na(cell2valid[evalcells[jj]]))) {
              cells <- evalcells[jj]
              break
            } else if (jj==length(evalcells)) {
              # nothing viable found in eval list
              # print("nothing viable found in eval list, break")
              i <- maxiter+1
              break
            }
          }

          # purge list
          evalcells <- evalcells[-(1:jj)]

          if (i < maxiter) {
            # trackcells[i] <- cells # just for debugging, can comment out for operations

            reval[cells] <- 1

            # update index
            ind <- cell2valid[cells]
            ds <- allds[ind,]*rww[cells]
            ad <- alldirs[ind,]
            updatecells <- ad[alldsind[ind,]] # filter ad to columns in ds calc
            rww[updatecells] <- ds + rww[updatecells] # update weights in those cells, adding any existing weights
            # update the evalcells
            evalcells <- c(evalcells, updatecells)
          }

        } else {
          i <- maxiter+1
          break
        }

        i <- i+1
      }

      ## collect all ppIDs at cells with rww > 0
      ind1 <- which(rww!=0)
      ind2 <- which(rww!=-1)
      indgrab <- ind3[rww[ind3] > 0]

      # grab and sort by weights
      rppind <- rpp[indgrab]
      ww <- rww[indgrab]
      rppind <- rppind[order(ww, decreasing=TRUE)]
      ww <- ww[order(ww,decreasing = TRUE)]

      # if using threshold to cutoff
      ww <- ww/sum(ww) # force weights to sum to 1
      indgrab <- which(ww>wwthreshold)
      rppind <- rppind[indgrab]
      ww <- ww[indgrab]

      allids[ii,] <- truncate_pad(rppind,ncol(allids))
      allrww[ii,] <- truncate_pad(ww,ncol(allrww))

    } else { # cell is already a pourpoint, assign its own value
      allids[ii,] <- truncate_pad(rpp[cells],ncol(allids))
      allrww[ii,] <- truncate_pad(1,ncol(allrww))
    }
  }

  write.csv(allids,
            bb_get_allids(workingfolder,returnobject=FALSE),
            quote=F,row.names=F)

  write.csv(allrww,
            bb_get_allrww(workingfolder,returnobject=FALSE),
            quote=F,row.names=F)

  write.csv(validcells,
            bb_get_validcells(workingfolder,returnobject=FALSE),
            quote=F,row.names=F)

  write.csv(rpp,
            bb_get_rppvec(workingfolder,returnobject=FALSE),
            quote=F,row.names=F)

  return(TRUE)
}


