#' @title Plot the river cells downslope of a selected cell
#'
#' @description
#' Using the dinf downslope tracing algorithm results (\code{\link{bb_preprocess_downslope_trace}}),
#' plot the drainage (river) cells that are downslope of a sampled point
#'
#' @param bbopt blackbird options object
#' @param minpoints function will sample a point from the available calculations with the min number of downstream points
#' @param plotinset boolean whether to draw the inset map and zoomed in plot
#' @return {generates a plot in the R plot window}
#'
#' @details
#' The default is to draw an inset plot of the map to show things more zoomed in, while the full map includes the full extent. If
#' the plotinset is \code{FALSE}, then only the main map is drawn.
#
#' @examples
#' # IOU examples
#'
#' @importFrom terra rast writeRaster crs res
#' @export bb_plot_downslope_drainagepoints
bb_plot_downslope_drainagepoints <- function(bbopt=NULL, minpoints=1, plotinset=TRUE) {

  # plot the flow acc raster underneath
  if (bbopt$use_euclidean) {
    rr <- bb_get_euclideandistflowaccraster(workingfolder)
  } else {
    rr <- bb_get_flowaccraster(workingfolder)
  }

  dem <- bb_get_demraster(workingfolder)
  rpp <- bb_get_rppvec(workingfolder,returnobject=TRUE)
  allids <- bb_get_allids(workingfolder,returnobject=TRUE)
  allrww <- bb_get_allrww(workingfolder,returnobject=TRUE)
  validcells <- as.vector(unlist(bb_get_validcells(workingfolder,returnobject=TRUE)))

  # validcells <- as.vector(unlist(bb_get_validcells(workingfolder,returnobject=TRUE)))

  # if (is.null(plotcell)) {
  ## rows with >1 downstream pour point
  npp <- rowSums(!is.na(allids) & allids > 0)

  cand <- which(npp > minpoints)

  if(length(cand) == 0) {
    stop("No rows found with multiple downstream pour points")
  }

  ## select random example
  ii <- which(cand==sample(cand, 1))

  ## show parts of this sample
  allids[cand[ii],]

  ## source raster cell
  src_cell <- validcells[cand[ii]] # xxx to fix here

  ## downstream point IDs and weights
  ids <- as.numeric(allids[cand[ii], ])
  wts <- as.numeric(allrww[cand[ii], ])

  keep <- !is.na(ids) &
          !is.na(wts) &
          ids > 0 &
          wts > 0

  ids <- ids[keep]
  wts <- wts[keep]

  ## locate raster cells containing each pour-point ID
  pp_cells <- sapply(ids, function(x) which(rpp == x)[1])

  ## coordinates
  xy_src <- terra::xyFromCell(rr, src_cell)
  xy_pp  <- terra::xyFromCell(rr, pp_cells)

  ## plot coordinates
  allx <- c(xy_src[1], xy_pp[,1])
  ally <- c(xy_src[2], xy_pp[,2])

  bufx <- max(
    diff(range(allx)) * 2,
    terra::res(rr)[1] * 20
  )

  bufy <- max(
    diff(range(ally)) * 2,
    terra::res(rr)[2] * 20
  )

  xlim_main <- range(allx) + c(-bufx, bufx)
  ylim_main <- range(ally) + c(-bufy, bufy)

  xfrac <- (xy_src[1] - xlim_main[1]) / diff(xlim_main)
  yfrac <- (xy_src[2] - ylim_main[1]) / diff(ylim_main)

  if (yfrac > 0.5) {
    ## source is in upper half, put inset bottom-left
    figpos <- c(0.00, 0.55, 0.05, 0.55)
  } else {
    ## source is in lower half, put inset top-left
    figpos <- c(0.00, 0.55, 0.45, 0.95)
  }

  ## plot
  plot(
    rr,
    col = gray.colors(100),
    main = sprintf(
      "Cell %i -> %i downstream pour points",
      src_cell,
      length(ids)
    )
  )

  ## add rivershp
  rivershp <- bb_get_rivershp(workingfolder = bbopt$workingfolder)
  plot(rivershp$geometry, add = TRUE, col = "blue")

  ## source cell
  points(
    xy_src[1],
    xy_src[2],
    pch = 8,
    cex = 2,
    col = "blue",
    lwd = 2
  )

  cols <- scales::col_numeric(
    palette = c("yellow", "orange", "red"),
    domain = range(sqrt(wts))
  )(sqrt(wts))

  points(
    xy_pp,
    pch = 21,
    bg = cols,
    col = "black",
    cex = 1
  )

  ## legend
  leg_wts <- seq(min(wts), max(wts), length.out = 5)

  leg_cols <- scales::col_numeric(
    palette = c("yellow", "orange", "red"),
    domain = range(wts)
  )(leg_wts)

  legend(
    x = "topright",
    inset = c(0.1, 0.02),  # move inward
    title = "Legend",
    legend = c(
      "Source Cell",
      sprintf("%.3f", leg_wts)
    ),
    pch = c(8, rep(21, length(leg_wts))),
    col = c("blue", rep("black", length(leg_wts))),
    pt.bg = c(NA, leg_cols),
    pt.cex = c(1.2, rep(1.2, length(leg_wts))),
    bg = "white",
    # box.col = "black",
    y.intersp = 1.2,
    cex=0.8
  )

  ##### inset plot

  if (plotinset) {

    ## inset plot in lower-left corner
    par(
      fig = figpos,  # ~half width and half height
      new = TRUE,
      mar = c(2, 2, 3, 2)
    )

    ## fixed zoom window in cells
    zoom_cells <- 40

    dx_zoom <- terra::res(rr)[1] * zoom_cells
    dy_zoom <- terra::res(rr)[2] * zoom_cells

    plot(
      rr,
      col = gray.colors(100),
      xlim = c(xy_src[1] - dx_zoom,
               xy_src[1] + dx_zoom),
      ylim = c(xy_src[2] - dy_zoom,
               xy_src[2] + dy_zoom),
      axes = FALSE,
      # box = TRUE,
      legend = FALSE
    )

    ## rivers
    plot(rivershp$geometry, add = TRUE, col = "blue")

    ## downstream points
    points(
      xy_pp,
      pch = 21,
      bg = cols,
      col = "black",
      cex = 1
    )

    ## source point
    points(
      xy_src[1],
      xy_src[2],
      pch = 8,
      cex = 2,
      col = "blue",
      lwd = 2
    )

    ## restore full-plot settings if needed
    par(fig = c(0, 1, 0, 1), new = FALSE)
    par(mar = c(5.1, 4.1, 4.1, 2.1))  # reset to default
  }

  message(
    "\nSource cell:", src_cell,
    "\nPour point IDs:", ids,
    "\nWeights:", round(wts, 4),
    "\n"
  )

  return(TRUE)
}
