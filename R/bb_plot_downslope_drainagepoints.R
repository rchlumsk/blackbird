#' @title Plot the river cells downslope of a selected cell
#'
#' @description
#' Using the dinf downslope tracing algorithm results (\code{\link{bb_preprocess_downslope_trace}}),
#' plot the drainage (river) cells that are downslope of a sampled point
#'
#' @param bbopt blackbird options object
#' @return {generates a plot}
#
#' @examples
#' # IOU examples
#'
#' @importFrom terra rast writeRaster crs res
#' @export bb_plot_downslope_drainagepoints
bb_plot_downslope_drainagepoints <- function(bbopt=NULL) {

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
  validcells <- bb_get_validcells(workingfolder,returnobject=TRUE)

  # validcells <- as.vector(unlist(bb_get_validcells(workingfolder,returnobject=TRUE)))

  # if (is.null(plotcell)) {
  ## rows with >1 downstream pour point
  npp <- rowSums(!is.na(allids) & allids > 0)

  cand <- which(npp > 1)

  if(length(cand) == 0) {
    stop("No rows found with multiple downstream pour points")
  }

  ## select random example
  ii <- which(cand==sample(cand, 1))


  #   plotcell <- which()
  #
  # } else {
  #
  # }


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

  ## remove any missing matches
  # keep <- !is.na(pp_cells)
  #
  # ids      <- ids[keep]
  # wts      <- wts[keep]
  # pp_cells <- pp_cells[keep]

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

  ## colours by weight
  # cols <- scales::col_numeric(
  #   palette = c("yellow", "orange", "red"),
  #   domain = range(wts)
  # )(wts)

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
  #
  # points(xy_src[1], xy_src[2], pch = 16, col = "red", cex = 3)
  #
  # text(xy_src[1], xy_src[2], labels = "TEST", pos = 3)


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
    inset = c(0.02, 0.075),  # move inward
    title = "Symbols",
    legend = c(
      "Source Cell",
      sprintf("%.3f", leg_wts)
    ),
    pch = c(8, rep(21, length(leg_wts))),
    col = c("blue", rep("black", length(leg_wts))),
    pt.bg = c(NA, leg_cols),
    pt.cex = c(2, rep(1.5, length(leg_wts))),
    bg = "white",
    box.col = "black",
    y.intersp = 1.2
  )

  ##### inset plot

  ## inset plot in lower-left corner
  par(
    fig = figpos,  # ~half width and half height
    new = TRUE,
    mar = c(2, 2, 3, 2)
  )

  # plot(
  #   rr,
  #   col = gray.colors(100),
  # xlim = range(allx) + c(-bufx, bufx),
  # ylim = range(ally) + c(-bufy, bufy),
  #   axes = FALSE,
  #   box = TRUE,
  #   legend=FALSE
  #   # main = "Zoom"
  # )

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
    box = TRUE,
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

  cat(
    "\nSource cell:", src_cell,
    "\nPour point IDs:", ids,
    "\nWeights:", round(wts, 4),
    "\n"
  )
}
