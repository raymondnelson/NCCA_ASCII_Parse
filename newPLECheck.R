# R Functions to check for vasomotor artifacts 
# November 13, 2026
# Raymond Nelson 
####
# this function is sourced during artifact processing
####


# ppgTukeyFn is used to check for unusual pulse activity 




####




######## main function ########




newPLECheckFn <- function(chartDF=chartDF) { 
  # R Function to check for vasomotor artifacts during artifact processing
  # December 3, 2026
  # Raymond Nelson 
  ####
  # main function to check for artifacts in PLE data
  # input is the chartDF
  # output is the chartDF with artifacts labeled in the "PPPG1_a" vector
  ####
  # also calls other helper functions in this script
  #
  # this function makes use of of the scaled and offset c_PPG1 column
  # this method is robust against scale and offset values
  #
  # for reasons that are beyond control,
  # thevasomotor sensor has several names, including
  # PLE PPG PO2 VM
  # the NCCA ASCI specification uses "PPG1" 
  #
  # this function is called by the artifactProcFn() in the artifactProc.R script,
  #
  ####
  
  {
    # chart information
    examName <- chartDF$examName[1]
    seriesName <- chartDF$seriesName[1]
    chartName <- chartDF$chartName[1]
    sensorName <- "pneumo"
  }
  
  {
    # reset the artifact columns
    chartDF$PPG1_a <- "0"
  }
  
  {
    # get the respiration data
    tsData <- chartDF$c_PPG1
    
    # quantile lines
    q25U <- chartDF$c_PPG1_Q25
    q50U <- chartDF$c_PPG1_Q50
    q75U <- chartDF$c_PPG1_Q75
    
    # mid line
    tsMid <- chartDF$c_PPG1MA
    
    # upper and lower peak lines
    tsMaxPeak <- chartDF$c_PPG1Max
    tsMinPeak <- chartDF$c_PPG1Min
  }
  
  {
    ## save the values to the global envir for inspection
    assign("chartDF", chartDF, envir=.GlobalEnv)
    assign("chartName", chartName, envir=.GlobalEnv)
    assign("seriesName", seriesName, envir=.GlobalEnv)
    assign("examName", examName, envir=.GlobalEnv)
    assign("sensorName", sensorName, envir=.GlobalEnv)
    
    assign("tsData", tsData, envir=.GlobalEnv)
    assign("tsMid", tsMid, envir=.GlobalEnv)
    assign("tsMaxPeak", tsMaxPeak, envir=.GlobalEnv)
    assign("tsMinPeak", tsMinPeak, envir=.GlobalEnv)
  }
  
  #### stop for inspection ####
  
  {
    # stop()
    
    # if(all(examName=="",
    #        seriesName=="1",
    #        chartName=="06A",
    #        segmentName=="C2")) {
    #   stop()
    # }
  }
  
  #### initialize a vector to hold the artifact indices ####
  
  {
    outVc <- rep(0, times=length(tsData))
    
  }
  
  # assign("chartDF", chartDF, envir = .GlobalEnv)
  # stop()
  
  #### initialize a vector for the verbal answer buffer rows ####
  
  {
    ansBuffRows <- NULL
    if(!is.null(answerRows) && length(answerRows) != 0) {
      # a loop is necesary when using the chartDF, not for the segmentDF
      for(i in 1:length(answerRows)) {
        ansBuffOn <- answerRows[i] - round((pneumoAnsBuff * cps)) - 0
        ansBuffOff <- answerRows[i] + round((pneumoAnsBuff * cps)) + 0
        # make sure the answer buffer does not exceed the segment data frame
        if(ansBuffOn < 1) ansBuffOn <- 1
        if(ansBuffOff > nrow(chartDF)) ansBuffOff <- nrow(chartDF)
        # if(ansBuffOn[1] < 1) ansBuffOn[1] <- 1
        # if(ansBuffOff[length(ansBuffOff)] > nrow(chartDF)) ansBuffOff[length(ansBuffOff)] <- nrow(chartDF)
        # if(any(ansBuffOn < 1)) ansBuffOn[which(ansBuffOn < 1)] <- 1
        # if(any(ansBuffOff > nrow(chartDF))) ansBuffOff[which(ansBuffOff > nrow(chart))] <- nrow(chartDF)
        ansBuffRows <- c(ansBuffRows, c(ansBuffOn:ansBuffOff))
      }
    } 
  }
  
  #### 1. evaluate the desynchronization and distance between the respiration data ####
  
  {
    
    
    # plot.ts(diffVc)
    
    # artifacts are marked when the difference exceeds the Tukey fences
    
    artifactRowsDesync <- respDesyncFn(diffVc=diffVc, inF=1, outF=2, fences="outer", side="both")
    
    # if(length(artifactRowsDesync) > 0) {
    #   assign("chartDF", , envir=.GlobalEnv)
    #   stop()
    # }
    
    # remove desynchronization artifacts during the answer buffer segements
    # artifactRowsDesync <- artifactRowsDesync[!(artifactRowsDesync %in% ansBuffRows)]
    
    # desynchronization artifacts are marked at both abdominal and thoracic sensors
    outVcDF$outVcU[artifactRowsDesync] <- "ArtifactDesync"
    outVcDF$outVcL[artifactRowsDesync] <- "ArtifactDesync"
    
  }
  
  #### 2. evaluate the tonic stability of the respiration data using the mid line ####
  
  {
    
    # plot.ts(tsMidU)
    # plot.ts(tsMidL)
    
    # using the midline, computed during signal processing, along with upper and lower fences
    # artifacts are marked where the midline equals or exceeds the limits
    
    tonicInstabilityRowsUP <- respTonicInstabilityFn(mid=tsMidU, lf=q25U, uf=q75U)
    tonicInstabilityRowsLP <- respTonicInstabilityFn(mid=tsMidL, lf=q25L, uf=q75L)
    
    # combine the upper and lower artifact vectors
    tonicInstabilityRowsUL <- sort(unique(c(tonicInstabilityRowsUP, tonicInstabilityRowsLP)))
    
    # do not remove tonic instability artifacts from the answer buffer
    # tonicInstabilityRowsUL <- tonicInstabilityRowsUL[!(tonicInstabilityRowsUL %in% ansBuffRows)]
    
    # submit the instability artifacts to the output vectors
    outVcDF$outVcU[as.numeric(tonicInstabilityRowsUP)] <- "ArtifactTonicity"
    outVcDF$outVcL[as.numeric(tonicInstabilityRowsLP)] <- "ArtifactTonicity"
    
  }
  
  #### 3. evaluate respiration instability using the inhalation and exhalation lines ####
  
  {
    
    # plot.ts(tsInhU)
    # plot.ts(tsExhU)
    # plot.ts(tsInhL)
    # plot.ts(tsExhL)
    
    # artifacts are marked when the inhalation line is less than the 25th quantile
    # or when the exhalation line is greater than the 75th quantile
    
    peakInstabilityRowsUP <- respInstabilityFn(uf=q90U, lf=q10U, Inh=tsInhU, Exh=tsExhU)
    peakInstabilityRowsLP <- respInstabilityFn(uf=q90L, lf=q10L, Inh=tsInhL, Exh=tsExhL)
    
    # combine the upper and lower artifact vectors
    peakInstabilityRowsUL <- sort(unique(c(peakInstabilityRowsUP, peakInstabilityRowsLP)))
    
    {
      # remove activity instability artifacts from the answer buffer
      peakInstabilityRowsUP <- peakInstabilityRowsUP[!(peakInstabilityRowsUP %in% ansBuffRows)]
      peakInstabilityRowsLP <- peakInstabilityRowsLP[!(peakInstabilityRowsLP %in% ansBuffRows)]
      
      # remove tonic instability artifacts from the answer buffer
      peakInstabilityRowsUL <- peakInstabilityRowsUL[!(peakInstabilityRowsUL %in% ansBuffRows)]
    }
    
    # submit the instability artifacts to the output vectors
    outVcDF$outVcU[as.numeric(peakInstabilityRowsUP)] <- "ArtifactInst"
    outVcDF$outVcL[as.numeric(peakInstabilityRowsLP)] <- "ArtifactInst"
    
  }
  
  #### 4. check for activity artifact - upper and lower peaks with unexpected values ####
  
  {
    
    ## biting, swallowing, tussis, other distortions ##
    
    # plot.ts(tsDataUp)
    # plot.ts(tsDataLp)
    
    # artifacts are marked where upper or lower peaks are on an unexpected side of the mid line
    
    # Call a function to separately compare the upper and lower peaks to a mid line
    activityArtifactRowsUp <- respPeakInstabilityFn(tsData=tsDataUp, med=q50U)
    activityArtifactRowsLp <- respPeakInstabilityFn(tsData=tsDataLp, med=q50L)
    
    # exclude artifacts around the verbal answer
    activityArtifactRowsUp <- activityArtifactRowsUp[!(activityArtifactRowsUp %in% ansBuffRows)]
    activityArtifactRowsLp <- activityArtifactRowsLp[!(activityArtifactRowsLp %in% ansBuffRows)]
    
    # combine the upper and lower artifact vectors
    # activityArtifactRowsUL <- sort(unique(c(activityArtifactRowsUp, activityArtifactRowsLp)))
    
    # submit the activity artifacts to the output vectors
    outVcDF$outVcU[activityArtifactRowsUp] <- "ActivityArtifact"
    outVcDF$outVcL[activityArtifactRowsLp] <- "ActivityArtifact"
  } 
  
  #### 5. evaluate the data for deep breaths ####
  
  {
    
    # deep breaths are evaluated at the inner Tukey fence
    
    # plot.ts(tsDataUp)
    # plot.ts(tsDataLp)
    
    deepBreathArtifactsUp <- respTukeyFn(tsData=tsDataUp, inF=1.5, outF=3, peaks="inhalation", fences="inner", side="upper")
    deepBreathArtifactsLp <- respTukeyFn(tsData=tsDataLp, inF=1.5, outF=3, peaks="inhalation", fences="inner", side="upper")
    # this function will return the row index where deep breath peaks are located
    
    # exclude deep breath artifacts surrounding the verbal answer
    deepBreathArtifactsUp <- deepBreathArtifactsUp[!(deepBreathArtifactsUp %in% ansBuffRows)]
    deepBreathArtifactsLp <- deepBreathArtifactsLp[!(deepBreathArtifactsLp %in% ansBuffRows)]
    
    # deepBreathArtifactsUL <- sort(unique(c(deepBreathArtifactsUp, deepBreathArtifactsLp)))
    
    # keep the thoracic and abdominal separate to avoid excess data loss 
    outVcDF$outVcU[deepBreathArtifactsUp] <- "ArtifactDB"
    outVcDF$outVcL[deepBreathArtifactsLp] <- "ArtifactDB"
    
  } 
  
  #### 6. evaluate the data for apnea ####
  
  {
    
    # apena activity is subject to a threashold value of 1% of the y-axis range
    
    # plot.ts(tsDataUp)
    # plot.ts(tsDataLp)
    
    apneaArtifactUp <- respApneaFn(x=tsDataUp)
    apneaArtifactLp <- respApneaFn(x=tsDataLp)
    # artifacts are indicated when the segmented excursion length for a 3.75 second moving window, 
    # equal to one respiration cycle at the median rate of 16 cpm
    
    
    # do not exclude artifacts surrounding the verbal answer
    # apneaArtifactUp <- apneaArtifactUp[!(apneaArtifactUp %in% ansBuffRows)]
    # apneaArtifactLp <- apneaArtifactLp[!(apneaArtifactLp %in% ansBuffRows)]
    
    # combine both respiration sensors
    apneaArtifactsUL <- sort(unique(c(apneaArtifactUp, apneaArtifactLp)))
    
    # is not apnea if respiration activity is extant in one of the sensors
    # apnea (cessation of breathing) occurs in both sensors
    apneaArtifactsUL <- apneaArtifactsUL[which(apneaArtifactsUL %in% apneaArtifactUp & apneaArtifactsUL %in% apneaArtifactLp)]
    
    # submit apnea artifacts to both upper and lower sensors
    outVcDF$outVcU[apneaArtifactsUL] <- "ArtifactAP"
    outVcDF$outVcL[apneaArtifactsUL] <- "ArtifactAP"
    
  }
  
  #### 7. evaluate the baseline for artifacts ####
  
  {
    
    ## baseline artifacts are unexpected downward activity,
    # during a single respiration cycle
    # possibly due to physical movement or covert muscle activity,
    # often occuring at or near the point of verbal answer
    
    # baseline artifacts are evaluated at inner Tukey fence
    
    # plot.ts(tsDataUp)
    # plot.ts(tsDataLp)
    
    # call a function to locate baseline instability artifacts artifacts
    baselineArtifactsUp <- respTukeyFn(tsData=tsDataUp, inF=1, outF=2, fences="inner", side="lower")
    baselineArtifactsLp <- respTukeyFn(tsData=tsDataLp, inF=1, outF=2, fences="inner", side="lower")
    
    # exclude artifacts surrounding the verbal answer
    baselineArtifactsUp <- baselineArtifactsUp[!(baselineArtifactsUp %in% ansBuffRows)]
    baselineArtifactsLp <- baselineArtifactsLp[!(baselineArtifactsLp %in% ansBuffRows)]
    
    # do no compbine the baseline artifacts for the thoracic and abdominal sensors
    # baselineArtifactsUL <- sort(unique(c(baselineArtifactsUp, baselineArtifactsLp)))
    
    # keep the thoracic and abdominal separate to avoid excess data loss 
    outVcDF$outVcU[baselineArtifactsUp] <- "ArtifactBLU"
    outVcDF$outVcL[baselineArtifactsLp] <- "ArtifactBLL"
    
  }
  
  #### 8. evaluate the data for BIG deep breaths ####
  
  {
    # BIG deep breaths exceed the outer Tukey fence,
    # and are not removed from the answering buffer
    
    # plot.ts(tsDataUp)
    # plot.ts(tsDataLp)
    
    bigDeepBreathArtifactsUp <- respTukeyFn(tsData=tsDataUp, inF=1, outF=2, peaks="inhalation", fences="outer", side="upper")
    bigDeepBreathArtifactsLp <- respTukeyFn(tsData=tsDataLp, inF=1, outF=2, peaks="inhalation", fences="outer", side="upper")
    # this function will return the row index where deep breath peaks are located
    
    # do not exclude artifacts surrounding the verbal answer for BIG deep breaths
    # bigDeepBreathArtifactsUp <- bigDeepBreathArtifactsUp[!(bigDeepBreathArtifactsUp %in% ansBuffRows)]
    # bigDeepBreathArtifactsLp <- bigDeepBreathArtifactsLp[!(bigDeepBreathArtifactsLp %in% ansBuffRows)]
    
    deepBreathArtifactsUL <- sort(unique(c(bigDeepBreathArtifactsUp, bigDeepBreathArtifactsLp)))
    
    # compbingeartifacts for upper and lower sensors for BIG deep breaths
    outVcDF$outVcU[deepBreathArtifactsUL] <- "ArtifactBDB"
    outVcDF$outVcL[deepBreathArtifactsUL] <- "ArtifactBDB"
  } 
  
  #### 9. evaluate the baseline for BIG artifacts ####
  
  {
    
    # plot.ts(tsDataUp)
    # plot.ts(tsDataLp)
    
    # BIG baseline artifacts are evaluated at outer Tukey fence 
    # these are not excluded from the answering distortion 
    
    # call a function to locate baseline instability artifacts artifacts
    bigBaselineArtifactsUp <- respTukeyFn(tsData=tsDataUp, inF=1, outF=2, fences="outer", side="lower")
    bigBaselineArtifactsLp <- respTukeyFn(tsData=tsDataLp, inF=1, outF=2, fences="outer", side="lower")
    
    # do not exclude artifacts surrounding the verbal answer
    # bigBaselineArtifactsUp <- bigBaselineArtifactsUp[!(bigBaselineArtifactsUp %in% ansBuffRows)]
    # bigBaselineArtifactsLp <- bigBaselineArtifactsLp[!(bigBaselineArtifactsLp %in% ansBuffRows)]
    
    # compbine the baseline artifacts for the thoracic and abdominal sensors
    bigBaselineArtifactsUL <- sort(unique(c(bigBaselineArtifactsUp, bigBaselineArtifactsLp)))
    
    # propagate artifacts for upper and lower sensors
    outVcDF$outVcU[bigBaselineArtifactsUL] <- "ArtifactBBL"
    outVcDF$outVcL[bigBaselineArtifactsUL] <- "ArtifactBBL"
    
  }
  
  #### remove artifact marks from the first and last 1 sec ###
  
  {
    outVcDF$outVcU[c(1:(1*cps))] <- "0"
    outVcDF$outVcU[c((nrow(outVcDF)-(1*cps)+1):nrow(outVcDF))] <- "0"
    outVcDF$outVcL[c(1:(1*cps))] <- "0"
    outVcDF$outVcL[c((nrow(outVcDF)-(1*cps)+1):nrow(outVcDF))] <- "0"
  }
  
  #### submit the artifacts to the input data frame and output the chartDF ####
  
  {
    
    {
      # select which artifacts to share with other sensors
      # shareArtifacts <- c("ArtifactDB", "ArtifactAP")
      shareArtifacts <- c("ArtifactDB", "ArtifactAP", "ArtifactsDBD", "ArtifactBBL")
      
      artifactRowsUpS <- which(outVcDF$outVcU %in% shareArtifacts)
      artifactRowsLpS <- which(outVcDF$outVcL %in% shareArtifacts)
      
      # combine sharedartifacts from thoracic and abdominal sensors
      artifactRowsS <- sort(unique(c(artifactRowsUpS, artifactRowsLpS)))
    }
    
    {
      # View(outVcDF)
      
      chartDF$UPneumo_a[which(outVcDF$outVcU != "0")] <- outVcDF$outVcU[which(outVcDF$outVcU != "0")]
      chartDF$LPneumo_a[which(outVcDF$outVcL != "0")] <- outVcDF$outVcL[which(outVcDF$outVcL != "0")]
      
      # propagated artifacts
      chartDF$Artifacts_a[artifactRowsS] <- "Artifact"
    }
    
  }
  
  #### output ####
  
  return(chartDF)
  
  # end newPneumoCheckFn()
} 




