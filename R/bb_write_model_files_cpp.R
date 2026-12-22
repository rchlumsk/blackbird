#' @title Write Blackbird model input files
#'
#' @description
#' Writes model input files to Blackbird ascii forma, setup for cpp program
#'
#' @details
#' Model components that are not required for running the model and postprocessing are removed
#' (e.g. options related to preprocessing).
#'
#' @param workingfolder workingfolder
#' @param modelname prefix for model file names
#' @param bbmodel blackbird model object to write
#' @param snconndf dataframe of connections between streamnodes with minimum hand values defined
#' @param explicit_flows boolean whether to write in explicit flows
#' @param include_optional_raster boolean whether to include the optional GIS files, such as the DEM (required for WSL raster writing)
#'
#' @return {returns \code{TRUE} if run successfully}
#
#' @examples
#' # to do
#'
#'
#' @importFrom raster raster writeRaster crs
#' @export bb_write_model_files_cpp
bb_write_model_files_cpp <- function(modelname="modelname",
                                 bbmodel=NULL, snconndf=NULL, explicit_flows=FALSE, include_optional_raster=TRUE) {

  if (is.null(bbmodel)) {stop("bbmodel is required")}

  geometry <- bbmodel$bbgeo
  bbopt <- bbmodel$bbopt
  flows <- bbmodel$bbfp
  bcc <- bbmodel$bbbc
  workingfolder <- bbmodel$bbopt$workingfolder

  if (is.null(geometry)) {stop("geometry is required")}
  if (is.null(bbopt)) {stop("bbopt is required")}
  if (is.null(flows)) {stop("flows is required")}
  if (is.null(bcc)) {stop("bcc is required")}

  ## write out full geometry info ----
  outputfile <- file.path(workingfolder,"model",sprintf("%s.bbg",modelname))
  # xxx replace this path with one that comes from the bb_get_object function
  if (!dir.exists(file.path(workingfolder,"model"))) {
    dir.create(file.path(workingfolder,"model"))
  }
  fc <- file(outputfile,open='w+')
  sdf <- geometry$get_streamnodeList_as_dataframe()

  # replace sdf$nodetype here for writing
  if (any(sdf$nodetype == "catchment")) {
    sdf[sdf$nodetype == "catchment",]$nodetype <- "REACH"
  }
  if (any(sdf$nodetype == "xsection")) {
    sdf[sdf$nodetype == "xsection",]$nodetype <- "XSECTION"
  }

  writeLines("## Blackbird Geometry File (.bbg)",fc)
  writeLines("# \n",fc)

  # streamnodes information
  writeLines("\n:Streamnodes", fc)
  # write header information with specific fixed widths
  col_widths <- sapply(seq_along(sdf), function(i) {
    col <- sdf[[i]]
    max(nchar(names(sdf)[i]),
      max(nchar(
        if (is.character(col)) {
          col
        } else {
          sprintf("%.3f", as.numeric(col))
        }),na.rm = TRUE)  ) + 2
  })
  names(col_widths) <- colnames(sdf)
  header <- mapply(
    function(name, width) sprintf(paste0("%-", width, "s"), name),
    colnames(sdf),    col_widths,     SIMPLIFY = TRUE
  )
  writeLines(paste0("    :Attributes  ", paste(header, collapse = "")),fc)

  for (i in 1:nrow(sdf)) {
       vals <- mapply(
        function(x, width) {
          if (is.character(x)) {
            sprintf(paste0("%-", width, "s"), x)
          } else if (is.finite(x) && x == floor(x)) {
            sprintf(paste0("%-", width, "d"), as.integer(x))
          } else {
            sprintf(paste0("%-", width, ".3f"), as.numeric(x))
          }
        },
        sdf[i, ],col_widths,SIMPLIFY = TRUE)
    writeLines(paste0("                 ", paste(vals, collapse = "")),fc)
  }
  writeLines(":EndStreamnodes", fc)

  # xsection info
  if (suppressWarnings(any(lapply(geometry$streamnodeList,
           FUN=function(x)(if(x$nodetype=="xsection"){return(TRUE)} else {return(FALSE)}))))) {

    for (i in 1:geometry$get_streamnodelist_length()) { # TODO: change cross section writing

      writeLines(sprintf("\n:StreamnodeCrossSection %i", geometry$streamnodeList[[i]]$nodeID), fc)
      if (geometry$streamnodeList[[i]]$Manning_LOB != -1) {
        writeLines(sprintf("  :Manning_LOB %.4f", geometry$streamnodeList[[i]]$Manning_LOB), fc)
      }
      if (geometry$streamnodeList[[i]]$Manning_Main != -1) {
        writeLines(sprintf("  :Manning_Main %.4f", geometry$streamnodeList[[i]]$Manning_Main), fc)
      }
      if (geometry$streamnodeList[[i]]$Manning_ROB != -1) {
        writeLines(sprintf("  :Manning_ROB %.4f", geometry$streamnodeList[[i]]$Manning_ROB), fc)
      }
      if (geometry$streamnodeList[[i]]$xsectionshp != "") {
        writeLines(sprintf("  :xsectionshp %s", geometry$streamnodeList[[i]]$xsectionshp), fc)
      }

      if (length(geometry$streamnodeList[[i]]$xx)>1) {
        writeLines(paste(c("  :Attributes",c("xx","zz","Manning")),collapse="  "),fc)
        for (j in 1:length(geometry$streamnodeList[[i]]$xx)) {
          writeLines(sprintf("    %.4f %.4f %.4f",
                             geometry$streamnodeList[[i]]$xx[j],
                             geometry$streamnodeList[[i]]$zz[j],
                             geometry$streamnodeList[[i]]$Manning[j]),fc)
        }
      }
      writeLines(":EndStreamnodeCrossSection", fc)
    }
  }

  ## check for constricted streamnodes
  if (bbopt$use_preproc) {
    bb_check_constrictions(geometry)
  }

  ## write out preprocessed tables ----
  geometry$write_preprocessed_depthdf(bbopt = bbopt, modelname = paste0(modelname, "_reaches"))

  # add in the redirect
  writeLines(sprintf("\n:RedirectToFile %s_reaches.bbg",modelname), fc)

  # check if snconndf provided
  if (!is.null(snconndf)) {
    writeLines(sprintf("\n:RedirectToFile %s_streamnodeconnections.bbg",modelname), fc)
  }

  close(fc)

  # write snconndf if not null
  if (!is.null(snconndf)) {
      outputfile <- file.path(workingfolder,"model",sprintf("%s_streamnodeconnections.bbg",modelname))
      bb_write_snconndf(snconndf, outputfile)
  }

  ## write boundary conditions and flows ----
  outputfile <- file.path(workingfolder,"model",sprintf("%s.bbb",modelname))
  fc <- file(outputfile,open='w+')

  writeLines("## Blackbird Boundary Conditions File (.bbb)",fc)
  writeLines("# \n",fc)

  for(bc in bcc$bclist) {
    writeLines("\n:BoundaryCondition", fc)
    writeLines(sprintf("  :nodeID %s",bc$nodeID), fc)
    writeLines(sprintf("  :BCType %s",bc$bctype), fc)
    writeLines(sprintf("  :BCValue %s",bc$bcvalue), fc)
    writeLines(sprintf("  :InitialWSL %s",bc$init_WSL), fc)
    writeLines(":EndBoundaryCondition", fc)
  }

  if (!explicit_flows) {

    writeLines("\n:SteadyFlows", fc)
    writeLines(paste(c("  :Attributes",colnames(flows$flowdf)),collapse="  "),fc)

    # subset headwater nodes
    ind <- which(sdf$upnodeID1 == -1)

    for (jj in ind) {
      writeLines(paste(c("    ",flows$flowdf[jj,]), collapse="  "),fc)
    }
    writeLines(":EndSteadyFlows", fc)

    ## write sources and sinks
    writeLines("\n:StreamnodeSourcesSinks", fc)
    writeLines(paste(c("  :Attributes","nodeID",rep(c("source","sink"), ncol(flows$flowdf)-1)  ),collapse="  "),fc)

    ## for all the source and sink terms that are not zero ....
    warning("script not configured to write sources and sinks, writing template that will need to be filled in manually")
    writeLines(paste(c("    ",sdf$nodeID[1],rep(c(0,0), ncol(flows$flowdf)-1)  ),collapse="  "),fc)

    writeLines(":EndStreamnodeSourcesSinks\n", fc)

  } else {

    writeLines("\n:ExplicitSteadyFlows", fc)

    ## xxx update to write flow profiels appropriately
    numprofiles <- length(bbmodel$bbfp)
    i=1
    if (numprofiles==1)  {
        fp <- bbmodel$bbfp$flowdf
      } else {
        fp <- bbmodel$bbfp[[i]]$flowdf
      }

    writeLines(paste(c("  :Attributes",colnames(fp)),collapse="  "),fc)

    for (i in 1:numprofiles) {

      if (numprofiles==1)  {
        fp <- bbmodel$bbfp$flowdf
      } else {
        fp <- bbmodel$bbfp[[i]]$flowdf
      }

      for (j in 1:nrow(fp)) {
        writeLines(paste(c("    ",fp$nodeID[j], round(fp$flowprofile1[j],3) ),collapse="  "),fc)
      }
    }
    writeLines(":EndExplicitSteadyFlows", fc)
    writeLines("", fc)
  }

  writeLines("# GlobalFlowMultiplier can be used to easily nudge flows in the model by the same multiplier", fc)
  writeLines(":GlobalFlowMultiplier   1.0", fc)

  close(fc)

  ## write main input options file ----

  outputfile <- file.path(workingfolder,"model",sprintf("%s.bbi",modelname))
  fc <- file(outputfile,open='w+')

  writeLines("## Blackbird Model Input File (.bbi)",fc)
  writeLines("# \n",fc)

  # writeLines(sprintf(":ModelName %s",modelname), fc)

  writeLines("### General Model Setup Options ----", fc)
  writeLines(sprintf(":ModelType %s",toupper(gsub("-","_",bbopt$modeltype))), fc)
  writeLines(sprintf(":RegimeType %s",toupper(bbopt$regimetype)), fc)
  # writeLines(sprintf(":gravity %s",bbopt$g), fc)
  # writeLines(paste(c(":Hseq", bbopt$Hseq), collapse=" "), fc)
  writeLines(sprintf(":Tolerance %s",bbopt$tolerance_cp), fc)
  writeLines(sprintf(":IterationLimit %s",bbopt$iteration_limit_cp), fc)
  writeLines(sprintf(":ToleranceNormalDepth %s",bbopt$tolerance_nd), fc)
  writeLines(sprintf(":IterationLimitNormalDepth %s",bbopt$iteration_limit_nd), fc)

  writeLines(sprintf(":WSLSplitNormalDepth %s",bbopt$next_WSL_split_nd), fc)
  writeLines(sprintf(":MaxRHRatio %s",bbopt$max_RHSQ_ratio), fc)
  writeLines(sprintf(":MinRHRatio %s",bbopt$min_RHSQ_ratio), fc)
  # writeLines(sprintf(":ExtrapolationMethod %s",bbopt$interp_extraplotion_method), fc)
  if (bbopt$interp_extraplotion_method == "stoponerror") {
    writeLines(":ExtrapolateDepthTable  FALSE", fc)
  } else {
    writeLines(":ExtrapolateDepthTable  TRUE", fc)
  }
  writeLines(sprintf(":NumExtrapolationPoints %s",bbopt$num_extrapolation_points), fc)
  # writeLines(sprintf(":DynamicHAND %s",bbopt$use_dhand), fc)
  writeLines(sprintf(":FrictionSlopeMethod %s",toupper(bbopt$friction_slope_method)), fc)
  writeLines(sprintf(":EnforceDeltaLeff %s",bbopt$enforce_delta_Leff), fc)
  writeLines(sprintf(":ReachLengthDelta %s",bbopt$delta_reachlength), fc)
  writeLines(sprintf(":ManningCompositeMethod %s",toupper(bbopt$Manning_composite_method)), fc)
  writeLines(sprintf(":SilentRun %s",bbopt$silent_cp), fc)  # update to merge silent_cp, silent_nd
  writeLines(sprintf(":FroudeThreshold %.4f",bbopt$Froude_threshold), fc)
  writeLines("# :SkipHeadwaterNodes ", fc)
  # writeLines("",fc)

  writeLines("\n### Calibration parameter ----", fc)
  writeLines(sprintf(":RoughnessMultiplier %s",bbopt$roughness_multiplier), fc)
  # writeLines("",fc)

  writeLines("\n### XSection Specific Options ----", fc)
  writeLines(sprintf(":XSectionDX %s",bbopt$dx), fc)
  # writeLines(sprintf(":UseOverbankCalcs %s",bbopt$xs_use_obcalcs), fc)
  writeLines(sprintf(":XSectionConveyanceMethod %s",toupper(bbopt$xsection_conveyance_method)), fc)
  writeLines(sprintf(":ManningEnforceValues %s",bbopt$Manning_enforce_values), fc)
  # writeLines("",fc)

  writeLines("\n### Reach Specific Options ----", fc)
  # writeLines(sprintf(":ReachConveyanceMethod %s",toupper(bbopt$catchment_conveyance_method)), fc)
  writeLines(sprintf(":ReachIntegrationMethod %s",toupper(bbopt$catchment_integration_method)), fc)
  # writeLines("",fc)

  writeLines("\n### Run Options ----", fc)
  writeLines(":GISPath GIS_files", fc)
  writeLines("# :SilentRun", fc)
  writeLines("# :DebugRun # also turns on NoisyRun", fc)
  writeLines("# :NoisyRun", fc)
  # writeLines("",fc)

  writeLines("\n### Spill Flow Options ----", fc)
  if (is.null(snconndf)) {
    writeLines("#  :EnableSpillFlow", fc)
  } else {
     writeLines(":EnableSpillFlow", fc)
  }
  writeLines("# :SpillFlowIterationLimit  5  # max number of times to re-run model with spill flow calcs", fc)
  writeLines("# :SpillFlowToleranceDepth 0.01  # threshold in metres below which to stop", fc)
  writeLines("# :SpillFlowCoefficient 0.1 #m2/s  # K transfer parameter", fc)
  writeLines("# :SpillFlowDeltaThreshold 0.01 # threshold for change in max spill depth before stopping", fc)
  writeLines("# :SpillFlowDeltaThresholdMinVal 0.1  # min value of spill depth before the deltathreshold kicks in", fc)
  # writeLines("",fc)

  writeLines("\n### PostProcessing Options ----", fc)
  writeLines(sprintf(":PostprocessingInterpolationMethod %s",gsub("-","_",toupper(bbopt$interpolation_postproc_method))), fc)
  writeLines("# :PostprocessingInterpolationMethod NONE ", fc)
  writeLines("# :PostprocessingInterpolationMethod CATCHMENT_HAND ", fc)
  writeLines("# :PostprocessingInterpolationMethod INTERP_HAND ", fc)
  writeLines("# :WriteWSLRaster", fc)
  writeLines("# :DontWriteDepthRaster", fc)
  writeLines("# :PostprocessingSubsetNodes 227-255, 256, 257", fc)
  writeLines("# :WritePngFormat", fc)
  writeLines("",fc)

  close(fc)

  # create a GIS files folder and copy relevant pieces over
  if (!dir.exists(file.path(workingfolder,"model","GIS_files"))) {
    dir.create(file.path(workingfolder,"model","GIS_files"))
  }

  # snapped_pourpoints_hand # xxx may be able to remove
  spp <- bb_get_snappedpourpointshand(bbopt$workingfolder)
  colnames(spp) <- c("hpointid",colnames(spp)[-1]) # rename pointid to hpointid
  spp %>%
    write_sf(file.path(workingfolder,"model",bb_get_snappedpourpointshand(workingfolder="GIS_files", returnobject=FALSE)))
  # catchments_streamnodes shp
  bb_get_catchmentsfromstreamnodesshp(bbopt$workingfolder) %>%
    write_sf(file.path(workingfolder,"model",bb_get_catchmentsfromstreamnodesshp(workingfolder="GIS_files", returnobject=FALSE)))
  # catchments_streamnodes tif
  file.copy(bb_get_catchmentsfromstreamnodesraster(bbopt$workingfolder, returnobject = FALSE),
             file.path(workingfolder,"model",bb_get_catchmentsfromstreamnodesraster(workingfolder="GIS_files", returnobject=FALSE)))
  # bb_hand
  file.copy(bb_get_handraster(bbopt$workingfolder, returnobject = FALSE),
            file.path(workingfolder,"model",bb_get_handraster(workingfolder="GIS_files", returnobject=FALSE)))
  # bb_hand_pourpoint_id  # xxx may be able to remove
  file.copy(bb_get_handpourpointIDraster(bbopt$workingfolder, returnobject = FALSE),
            file.path(workingfolder,"model",bb_get_handpourpointIDraster(workingfolder="GIS_files", returnobject=FALSE)))
  # bb_interp
  if (file.exists(bb_get_interpraster(bbopt$workingfolder, returnobject = FALSE))) {
    file.copy(bb_get_interpraster(bbopt$workingfolder, returnobject = FALSE),
            file.path(workingfolder,"model",bb_get_interpraster(workingfolder="GIS_files", returnobject=FALSE)))
  } else {
    warning("bb_interp.tif is not found. Interpolation for depths may not be supported.")
  }

  # bb_dem
  if (include_optional_raster){
      file.copy(bb_get_demraster(bbopt$workingfolder, returnobject = FALSE),
            file.path(workingfolder,"model",bb_get_demraster(workingfolder="GIS_files", returnobject=FALSE)))
  }

  if (bbopt$use_dhand) {
    # bb_dhand layers
    # bb_dhand_id layers
    warning("DHAND used but layers not copied to GIS_files, please do this manually")
  }

  ## write geojson files
  bb_write_rivershp_geojson(bbopt)
  bb_write_snappedstreamnodes_geojson(bbopt)
  if (!is.null(bb_get_xsectionsfromstreamnodesshp(bbopt$workingfolder))) {bb_write_xsections_geojson(bbopt)}
  bb_write_catchmentstreamnodes_geojson(bbopt,include_results = FALSE)

  return(TRUE)
}
