# pneumo feature extraction
# 4-28-2016
# Raymond Nelson



{
  
  # source a script for the pneumoMeasurementFn function
  source(file.path(RPath, 'pneumoMeasurement.R'), echo=FALSE)
  
  # source(paste0(RPath, "checkPneumoArtifacts.R"), echo=FALSE)
  
}


pneumoExtractFn <- function(segmentDF=segmentDF, 
                            extract.params=extract.params, 
                            tRate="normal", 
                            aRate="normal") {
  # R function for respiration feature extraction
  # modified 2026Nov20
  # Raymond Nelson
  ####
  # called from the feature extraction function
  # x input is a data frame for a stimulus segment
  # other parameters are obtained from the parent and global environment
  # output is the segmentDF 
  # after extracting the features 
  # and adding the extraction data to the extraction and measurement columns 
  ###
  
  {
    # View(segmentDF)
    
    examName <- segmentDF$examName[301]
    seriesName <- segmentDF$seriesName[301]
    chartName <- segmentDF$chartName[301]
    eventLabel <- segmentDF$eventLabel[301]
  }
  
  {
    if(!exists("tRate")) tRate <- "normal"
    if(!exists("aRate")) aRate <- "normal"
    
    UPMeasurement <- tRate
    LPMeasurement <- aRate
    
    # needed only to manually steps through this function
    # UPMeasurement <- "normal"
    # LPMeasurement <- "normal"
    
    UPMeasurementRatio <- NULL
    LPMeasurementRatio <- NULL
  }
  
  {
    stimOnsetRow <- extract.params$onset
    stimOffsetRow <- extract.params$offset
    answerRow <- extract.params$answer
    segEndRow <- extract.params$end
    segmentName <- extract.params$segName
    chartName <- extract.params$chart
    seriesName <- extract.params$series
    examName <- extract.params$exam
  }
  
  #### stop for inspection ####
  
  {
    assign("extract.params", extract.params, pos=1)
    # assign("extractList", extractList, pos=1)
    assign("chartDF", chartDF, envir=.GlobalEnv)
    assign("segmentName", segmentName, pos=1)
    assign("sensorName", sensorName, pos=1)
    
    assign("segmentDF", segmentDF, envir=.GlobalEnv)
    assign("stimOnsetRow", stimOnsetRow, envir=.GlobalEnv)
    assign("stimOffsetRow", stimOffsetRow, envir=.GlobalEnv)
    assign("answerRow", answerRow, envir=.GlobalEnv)
    assign("segEndRow", segEndRow, envir=.GlobalEnv)
    assign("segmentName", segmentName, envir=.GlobalEnv)
    assign("chartName", chartName, envir=.GlobalEnv)
    assign("seriesName", seriesName, envir=.GlobalEnv)
    assign("examName", examName, envir=.GlobalEnv)
    
    assign("tRate", tRate, envir=.GlobalEnv)
    assign("aRate", aRate, envir=.GlobalEnv)
    assign("UPMeasurement", UPMeasurement, envir=.GlobalEnv)
    assign("LPMeasurement", LPMeasurement, envir=.GlobalEnv)
    
    assign("UPMeasurementRatio", UPMeasurementRatio, envir=.GlobalEnv)
    assign("LPMeasurementRatio", LPMeasurementRatio, envir=.GlobalEnv)
    
    # stop()
  }
  
  #### stop for inspection ####
  
  if(all(examName=="X001",
         chartName=="02A",
         seriesName=="1",
         segmentName=="C3")) {
    # stop()
  }
  
  #### reset the extracted values ####
  
  {
    segmentDF$UPneumoExtract <- ""
    segmentDF$LPneumoExtract <- ""
    
    segmentDF$UPneumoMeasure <- 0
    segmentDF$LPneumoMeasure <- 0
    
    # 2026Nov do not reset these when artifact extraction is called before feature extraction
    # segmentDF$UPneumo_a <- "0"
    # segmentDF$LPneumo_a <- "0"
    # segmentDF$Artifacts_a <- "0"
  }
  
  #### get the stimulus indices ####
  
  {
    # get the prestim segment indices
    prestimOnset <- stimOnsetRow - (7.5*cps)
    if(prestimOnset < 1) prestimOnset <- 1
    prestimOffset <- stimOnsetRow - 1
    if(prestimOffset < 1) prestimOffset <- 1
    
    # get the rows for the measured segment
    measuredSegmentRows <- c(stimOnsetRow:segEndRow)

    # include the prestimulus
    prestimRows <- c((stimOnsetRow-round(3.75*cps, 0)):(stimOnsetRow-1))

    checkRows <- sort(unique((c(prestimRows, measuredSegmentRows))))
    
    # get the responseOnsetRow and responseEndRow
    responseOnsetRow <- stimOnsetRow + 1 
    responseEndRow <- segEndRow + 1
    # correct for end row after the end of the segment 
    if(responseEndRow > nrow(segmentDF))  responseEndRow <- nrow(segmentDF) - 1
    
  }
  
  #### compute the answer buffer ####
  
  # if(excludePneumoAnswerBuffer) {
  {
    
    # excludePneumoAnswerBuffer is initialized in the NCCAASCII_init.R script
    # buffer around the verbal answer
    # this is done here for artifacts
    # the answer sub-segment is excluded by the pneumoMeasurementF() in another script
    # pneumoAnsBuff is intialized in the NCCAASCII_init.R script
    aBuffOn <- answerRow - (pneumoAnsBuff * cps)
    if(aBuffOn <= stimOnsetRow) aBuffOn <- stimOnsetRow + 2
    aBuffOff <- answerRow + (pneumoAnsBuff * cps) - 1
    if(aBuffOff >= nrow(segmentDF)) aBuffOff <- nrow(segmentDF)
    
    ansBuffRows <- c(aBuffOn:aBuffOff)
    
  }
  
  #### get the artifacts ####
  
  {
    
    # get the artifacts for this segment

    # segmentDF$UPneumo_a[which(outVcDF$outVcU != "0")] <- outVcDF$outVcU[which(outVcDF$outVcU != "0")]
    # segmentDF$LPneumo_a[which(outVcDF$outVcL != "0")] <- outVcDF$outVcL[which(outVcDF$outVcL != "0")]

    artifactRowsUP <- which(segmentDF$UPneumo_a != "0")
    artifactRowsLP <- which(segmentDF$LPneumo_a != "0")
    
    # restrict the artifact search to the actual stimulus
    artifactRowsUP <- artifactRowsUP[artifactRowsUP %in% checkRows]
    artifactRowsLP <- artifactRowsLP[artifactRowsLP %in% checkRows]

    # UPArtifacts <- artifactRowsUP[checkRows] != "0"
    # LPArtifacts <- artifactRowsLP[checkRows] != "0"

  }
  
  #### <> exit here if the both respiration sensors are artifacted 2026Nov27 ####
  
  if(length(artifactRowsUP) > 0 && length(artifactRowsLP) > 0) {
    segmentDF$UPneumoMeasure[stimOnsetRow:stimOffsetRow] <- NA
    segmentDF$LPneumoMeasure[stimOnsetRow:stimOffsetRow] <- NA
    # View(segmentDF)
    return(segmentDF)
  }
  
  #### get the respiration measurements ####
  
  {
    
    # source(paste0(RPath, 'R/NCCA_ASCII_Parse/pneumoMeasurement.R'), echo=FALSE)
    
    # assign("segmentDF", segmentDF, envir=.GlobalEnv)
    # assign("responseOnsetRow", responseOnsetRow, envir=.GlobalEnv)
    # assign("responseEndRow", responseEndRow, envir=.GlobalEnv)
    # assign("answerRow", answerRow, envir=.GlobalEnv)
    # stop()
    
    prestimRows <- c(prestimOnset:prestimOffset)
    measuredRows <- c(responseOnsetRow:responseEndRow)
    
    tsDataUp <- segmentDF$c_UPneumoSm
    tsDataLp <- segmentDF$c_LPneumoSm

    # compute the pneumo excursion measurement
    UPMeasurement <- pneumoMeasurementFn(dataVector=tsDataUp[measuredRows],
                                         verbalAnswer=answerRow,
                                         pnBufferLen=pneumoMeasurementBuffer )
    LPMeasurement <- pneumoMeasurementFn(dataVector=tsDataLp[measuredRows],
                                         verbalAnswer=answerRow,
                                         pnBufferLen=pneumoMeasurementBuffer )

    # Dec 8 2023, compute the respiration prestim measurements
    UPPrestimMeasurement <- pneumoMeasurementFn(tsDataUp[prestimRows],
                                                pnBufferLen=pneumoMeasurementBuffer )
    LPPrestimMeasurement <- pneumoMeasurementFn(tsDataLp[prestimRows],
                                                pnBufferLen=pneumoMeasurementBuffer )

    # abort the measurements if the respiration rate is not normal
    if(tRate != "normal" || aRate != "normal") {
      UPMeasurement <- "ONR"
      LPMeasurement <- "ONR"
      UPPrestimMeasurement<- "ONR"
      LPPrestimMeasurement <- "ONR"
    }
    
    if(length(artifactRowsUP) > 0) {
      # done after measurement, 
      # in case one of the respiration sensors is not artifacted
      UPMeasurement <- NA
      UPPrestimMeasurement <- NA
    }
    
    if(length(artifactRowsLP) > 0) {
      # done after measurement, 
      # in case one of the respiration sensors is not artifacted
      LPMeasurement <- NA
      LPPrestimMeasurement <- NA
    }
    
  }
  
  #### adjust the scale of the respiration measurements ####
  
  
  # <> need to separate this by upper and lower 2026Nov29
  
  if( !is.na(UPMeasurement) && !is.na(UPPrestimMeasurement) ) {

    if( UPMeasurement != "ONR" && UPPrestimMeasurement != "ONR" ) {

      # pneumoFEFactor is initialized in the NCCAASCII_init.R script

      UPMeasurement <- UPMeasurement * pneumoFEFactor

      UPPrestimMeasurement <- UPPrestimMeasurement * pneumoFEFactor

    }

  } else {

    # if the respiration data are outside the normal range

    UPMeasurement <- NA
    UPPrestimMeasurement <- NA

  }
  
  if( !is.na(LPMeasurement) && !is.na(LPPrestimMeasurement) ) {

    if( LPMeasurement != "ONR" && LPPrestimMeasurement != "ONR" ) {

      # pneumoFEFactor is initialized in the NCCAASCII_init.R script

      LPMeasurement <- LPMeasurement * pneumoFEFactor

      LPPrestimMeasurement <- LPPrestimMeasurement * pneumoFEFactor

    }

  } else {

    # if the respiration data are outside the normal range

    LPMeasurement <- NA
    LPPrestimMeasurement <- NA

  }
  
  
  #### <> ARTIFACTS Sep 4, 2023 check the respiration data for ARTIFACTS ####
    
  
  {
    # assign("extract.params", extract.params, pos=1)
    # # assign("extractList", extractList, pos=1)
    # assign("chartDF", chartDF, envir=.GlobalEnv)
    # assign("segmentDF", segmentDF, pos=1)
    # assign("segmentName", segmentName, pos=1)
    # assign("sensorName", sensorName, pos=1)
    # assign("tRate", UPMeasurement, pos=1)
    # assign("aRate", LPMeasurement, pos=1)
    
    assign("UPMeasurement", UPMeasurement, pos=1)
    assign("LPMeasurement", LPMeasurement, pos=1)
    assign("UPPrestimMeasurement", UPPrestimMeasurement, pos=1)
    assign("LPPrestimMeasurement", LPPrestimMeasurement, pos=1)
    
    # assign("tsDataUp", tsDataUp, pos=1)
    # assign("tsDataLp", tsDataLp, pos=1)
    # assign("responseOnsetRow", responseOnsetRow, pos=1)
    # assign("responseEndRow", responseEndRow, pos=1)
    # assign("answerRow", answerRow, pos=1)
    
    # 2026Nov27
    assign("artifactRowsUP", artifactRowsUP, pos=1)
    assign("artifactRowsLP", artifactRowsLP, pos=1)
    
    # stop()
  }
  
  # if(all(i == 1, seriesName == "X", chartName == "02A" && segmentName == "C5")) {
  # # if(all(examName=="X4GSTT6X0011AF13", seriesName=="X", chartName=="02A", segmentName=="C5")) {
  #   # View(segmentDF)
  #   # extractList
  #   # extract.params
  #   # segmentDF$AutoEDAMeasure[301]
  #   # segmentDF$AutoEDAPrestim[301]
  #   stop()
  # }
  
  # {
  #   View(segmentDF)
  #   extractList
  #   extract.params
  #   segmentDF$AutoEDAMeasure[301]
  #   segmentDF$AutoEDAPrestim[301]
  # }
  
  # if(all(examName=="X4GSTT6X0011AF13",
  #        chartName=="02A",
  #        seriesName=="1",
  #        segmentName=="C3")) {
  #   stop()
  # }
  
  
  # if( all(!is.na(c(UPMeasurement, LPMeasurement)), artifactPneumo, processArtifacts) ) {
  #   
  #   ## commented out 2026Nov10
  #   
  #   # processArtifacts is initialized in the NCCAASCII_init.R script
  #   # artifactPneumo is initialized in the NCCAASCII_init.R script
  #   
  #   # redundant
  #   # segmentDF$UPneumo_a <- "0"
  #   # segmentDF$LPneumo_a <- "0"
  #   # segmentDF$Artifacts_a <- "0"
  #   
  #   ## old function
  #   # call a function to check for artifacts  
  #   artifactResultDF <- checkPneumoArtifactsFn(DAT=segmentDF )
  #   # artifactResultDF is a data frame with 2 columns,
  #   # for artifacts in the thoracic and abdominal sensors
  #   
  #   # View(artifactResultDF)
  #   
  #   # exclude the first sample and last sample for both columns
  #   artifactResultDF[c(1,nrow(artifactResultDF)),] <- "0"
  #   
  #   # get the artifact indices for the upper and lower pneumo sensors
  #   artifactRowsUp <- which(artifactResultDF$outVcU != "0")
  #   artifactRowsLp <- which(artifactResultDF$outVcL != "0")
  #   
  #   # combine the artifacts for upper and lower
  #   artifactRows2 <- sort(unique(c(artifactRowsUp, artifactRowsLp)))
  #   
  #  
  #   {
  #     ### shared artifacts - shared with other sensors ###
  #     
  #     # select which artifacts to share with other sensors
  #     # shareArtifacts <- c("ArtifactDB", "ArtifactAP")
  #     shareArtifacts <- c("ArtifactBDB", "ArtifactAP")
  #     # not shared 
  #     # ArtifactDS - desynchronization
  #     # ArtifactTonicity - tonicity (midline)
  #     # ArtifactInst - instability (peak points)
  #     # ArtifactBU ArtifactBL - biting and other activity, upper and lower
  #     # ArtifactDBU ArtifactDBL - deep breaths, upper and lower (inner fence)
  #     # ArtifactBDB - big deep breaths (outer fence), combined upper and lower
  #     # ArtifactAP - apnea, combined upper and lower
  #     # ArtifactBLU ArtifactBLU - baseline artifact (answer), upper and lower
  #     
  #     # combine sharedartifacts from thoracic and abdominal sensors
  #     # retain only deep breath and apnea artifacts to share with other sensors
  #     artifactRowsUpS <- which(artifactResultDF$outVcU %in% shareArtifacts)
  #     artifactRowsLpS <- which(artifactResultDF$outVcL %in% shareArtifacts)
  #     # combine the shared artifacts
  #     artifactRowsS <- sort(unique(c(artifactRowsUpS, artifactRowsLpS)))
  #   }
  #   
  #   {
  #     ### answer distortion ###
  #     
  #     # exclude artifact marks during the normal answer distortion artifacts
  #     # before sharing the artifacts with other sensors
  #     
  #     # now occurs during artifact extraction
  #     
  #   }
  #   
  #   # submit the artifacts to the segment data frame - separately for upper and lower sensors
  #   if(length(length(artifactRowsUp) > 0)) {
  #     segmentDF$UPneumo_a[artifactRowsUp] <- "Artifact"
  #   } 
  #   if(length(length(artifactRowsLp) > 0)) {
  #     segmentDF$LPneumo_a[artifactRowsLp] <- "Artifact"
  #   } 
  #   
  # } # end pneumo artifact section
  # 
  # #### submit the response indices to the time series data ####
  # 
  # {
  #   
  #   # Dec 8, 2023
  #   # add the prestim onset to the 2 pneumo extract columns
  #   segmentDF$UPneumoExtract[prestimOnset] <- "prestimOnsetRow"
  #   segmentDF$LPneumoExtract[prestimOnset] <- "prestimOnsetRow"
  #   segmentDF$UPneumoExtract[prestimOffset] <- "prestimOffsetRow"
  #   segmentDF$LPneumoExtract[prestimOffset] <- "prestimOffsetRow"
  #   
  #   # add the stimulus and answer data to the 2 pneumo extract columns
  #   segmentDF$UPneumoExtract[stimOnsetRow] <- "onsetRow"
  #   segmentDF$LPneumoExtract[stimOnsetRow] <- "onsetRow"
  #   segmentDF$UPneumoExtract[stimOffsetRow] <- "offsetRow"
  #   segmentDF$LPneumoExtract[stimOffsetRow] <- "offsetRow"
  #   segmentDF$UPneumoExtract[answerRow] <- "answerRow"
  #   segmentDF$LPneumoExtract[answerRow] <- "answerRow"
  #   
  #   # add the response onset and response end data to the 2 pneumo extract columns
  #   segmentDF$UPneumoExtract[responseOnsetRow] <- "responseOnsetRow"
  #   segmentDF$LPneumoExtract[responseOnsetRow] <- "responseOnsetRow"
  #   segmentDF$UPneumoExtract[responseEndRow] <- "responseEndRow"
  #   segmentDF$LPneumoExtract[responseEndRow] <- "responseEndRow"
  #   
  #   # add the answer distortion buffer 
  #   segmentDF$UPneumoExtract[aBuffOn] <- "aBuffOn"
  #   segmentDF$UPneumoExtract[aBuffOff] <- "aBuffOff"
  #   segmentDF$LPneumoExtract[aBuffOn] <- "aBuffOn"
  #   segmentDF$LPneumoExtract[aBuffOff] <- "aBuffOff"  
  #   
  # }
  
  #### add the excursion values to the data frame ####
  
  {
    if(!is.null(UPMeasurement)) {
      segmentDF$UPneumoMeasure[stimOnsetRow:stimOffsetRow] <- UPMeasurement
    }
    if(!is.null(LPMeasurement)) {
      segmentDF$LPneumoMeasure[stimOnsetRow:stimOffsetRow] <- LPMeasurement
    }
    # View(segmentDF)
  }
  
  #### compute the pattern extraction for the upper and lower respiration ####

  {

    ## experimental pattern extraction is accomplished from a separate function,
    ## also called in the  featureExtractionFn() ##

  }
  
  #### output ####
  
  # print the results
  # print(paste("upper:", UPMeasurement))
  # print(paste("lower:", LPMeasurement))
  
  # check the result
  # segmentDF$UPneumoExtract[segmentDF$UPneumoExtract!=""]
  # segmentDF$LPneumoExtract[segmentDF$LPneumoExtract!=""]
  
  return(segmentDF)
  
} # end newPneumoExtractFn()



