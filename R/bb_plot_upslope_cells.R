#' @title Plot the river cells upslope of a selected river cell
#'
#' @description
#' Using the dinf downslope tracing algorithm results (\code{\link{bb_preprocess_downslope_trace}}),
#' plot the cells that are upslope of a selected drainage (river) cell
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
#' @export bb_plot_upslope_cells
bb_plot_upslope_cells <- function(
    bbopt = NULL,
    pointid = NULL,
    plotinset = TRUE
) {

    ## load data
    if (bbopt$use_euclidean) {
        rr <- bb_get_euclideandistflowaccraster(bbopt$workingfolder)
    } else {
        rr <- bb_get_flowaccraster(bbopt$workingfolder)
    }

    rpp <- bb_get_rppvec(
        bbopt$workingfolder,
        returnobject = TRUE
    )

    allids <- bb_get_allids(
        bbopt$workingfolder,
        returnobject = TRUE
    )

    validcells <- as.vector(
        unlist(
            bb_get_validcells(
                bbopt$workingfolder,
                returnobject = TRUE
            )
        )
    )

    rivershp <- bb_get_rivershp(
        workingfolder = bbopt$workingfolder
    )

    ## select pour point if not provided
    if (is.null(pointid)) {

        ids_available <- sort(
            unique(
                as.numeric(
                    rpp[
                        !is.na(rpp) &
                        rpp > 0
                    ]
                )
            )
        )

        pointid <- sample(ids_available, 1)
    }

    ## rows whose downstream IDs contain this point
    hits <- which(
        rowSums(
            allids == pointid,
            na.rm = TRUE
        ) > 0
    )

    if (length(hits) == 0) {
        stop(
            sprintf(
                "No source cells drain to point ID %i",
                pointid
            )
        )
    }

    ## source raster cells
    src_cells <- validcells[hits]

    ## locate pour point
    pp_cell <- which(rpp == pointid)[1]

    if (is.na(pp_cell)) {
        stop(
            sprintf(
                "Point ID %i not found in rpp",
                pointid
            )
        )
    }

    ## coordinates
    xy_src <- terra::xyFromCell(
        rr,
        src_cells
    )

    xy_pp <- terra::xyFromCell(
        rr,
        pp_cell
    )

    ## determine inset location
    ext <- terra::ext(rr)

    yfrac <- (xy_pp[2] - ext[3]) /
             (ext[4] - ext[3])

    if (yfrac > 0.5) {

        ## pour point in upper half
        figpos <- c(
            0.00, 0.55,
            0.05, 0.55
        )

    } else {

        ## pour point in lower half
        figpos <- c(
            0.00, 0.55,
            0.45, 0.95
        )

    }

    #################################################
    ## main plot
    #################################################

    plot(
        rr,
        col = gray.colors(100),
        main = sprintf(
            "Pour Point %i\n%i Upstream Source Cells",
            pointid,
            length(src_cells)
        )
    )

    plot(
        rivershp$geometry,
        add = TRUE,
        col = "blue"
    )

    ## source cells
    points(
        xy_src,
        pch = 21,
        bg = "red",
        col = "black",
        cex = 1
    )

    ## selected pour point
    points(
        xy_pp[1],
        xy_pp[2],
        pch = 8,
        cex = 2,
        col = "blue",
        lwd = 2
    )

    legend(
        x = "topright",
        inset = c(0.025, 0.075),
        title = "Legend",
        legend = c(
            "Selected Pour Point",
            "Contributing Source Cells"
        ),
        pch = c(8, 21),
        pt.bg = c(NA, "red"),
        col = c("blue", "black"),
        pt.cex = c(1.2, 1.2),
        bg = "white",
        box.col = "black",
        cex = 0.8
    )

    #################################################
    ## inset plot
    #################################################

    if (plotinset) {

        allx <- c(
            xy_pp[1],
            xy_src[, 1]
        )

        ally <- c(
            xy_pp[2],
            xy_src[, 2]
        )

        bufx <- max(
            diff(range(allx)) * 0.25,
            terra::res(rr)[1] * 20
        )

        bufy <- max(
            diff(range(ally)) * 0.25,
            terra::res(rr)[2] * 20
        )

        par(
            fig = figpos,
            new = TRUE,
            mar = c(2, 2, 3, 2)
        )

        plot(
            rr,
            col = gray.colors(100),
            xlim = range(allx) +
                c(-bufx, bufx),
            ylim = range(ally) +
                c(-bufy, bufy),
            axes = FALSE,
            box=TRUE,
            legend = FALSE
        )

        plot(
            rivershp$geometry,
            add = TRUE,
            col = "blue"
        )

        points(
            xy_src,
            pch = 21,
            bg = "red",
            col = "black",
            cex = 1
        )

        points(
            xy_pp[1],
            xy_pp[2],
            pch = 8,
            cex = 2,
            col = "blue",
            lwd = 2
        )

        # box()

        par(
            fig = c(0, 1, 0, 1),
            new = FALSE
        )

        par(
            mar = c(
                5.1,
                4.1,
                4.1,
                2.1
            )
        )
    }

    #################################################
    ## console output
    #################################################

    message(
        "\nPour Point ID: ",
        pointid,
        "\nUpstream Source Cells: ",
        length(src_cells),
        "\n"
    )

    invisible(
        list(
            pointid = pointid,
            source_cells = src_cells,
            rows = hits
        )
    )
}
