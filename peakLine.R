# R function to interpolate between peak segments of time series input data
# November 20, 2026
# Raymond Nelson
####



peakLineFn <- function(tsData, peaks="upper", w=25) {
  # R function to interpolate between peak segments of time series input data
  # November 20, 2026
  # Raymond Nelson
  ####
  # tsData is a vector of time series data (respiration, cardio, vasomotor, or EDA)
  # peaks can be "upper" or "lower"
  # w is the number of samples in the buffer used to search for upper or lower peaks
  # w=15 for cardio and vasomotor, w=38 for respiration, w=360 for EDA, w=25 for seat activity
  # output is a time-series vector interpolated values for upper or lower 
  ####
  if(!exists("peaks")) peaks <- "upper"
  if(!exists("w")) w <- 25
  # compute the peaks
  peakIdcs <- c(1, length(tsData))
  search_buffer <- tsData[1:(2*w+1)]
  if(peaks=="lower") {
    for (i in 2:(length(tsData)-(2*w))) {
      # check to see if the middle value of the buffer is the max
      if(search_buffer[(w+1)] != min(search_buffer)) {
        # advance the search buffer without saving the index
        search_buffer <- c(search_buffer[c(2:length(search_buffer))], tsData[c(i+(2*w)+1)])
        next()
      }
      # advance the search buffer 1 sample after saving the index
      peakIdcs <- c(peakIdcs, (w+i))
      search_buffer <- c(search_buffer[c(2:length(search_buffer))], tsData[c(i+(2*w)+1)])
    } 
  } else if(peaks == "upper") {
    for (i in 2:(length(tsData)-(2*w))) {
      # check to see if the middle value of the buffer is the max
      if(search_buffer[(w+1)] != max(search_buffer)) {
        # advance the search buffer without saving the index
        search_buffer <- c(search_buffer[c(2:length(search_buffer))], tsData[c(i+(2*w)+1)])
        next()
      }
      # advance the search buffer 1 sample after saving the index
      peakIdcs <- c(peakIdcs, (w+i))
      search_buffer <- c(search_buffer[c(2:length(search_buffer))], tsData[c(i+(2*w)+1)])
    } 
  } else {
    stop("peaks must be 'upper' or 'lower'")
  }
  peakIdcs <- sort(peakIdcs)
  # get the peak values
  peakVals <- tsData[peakIdcs]
  # compute the differences
  peakDistDiff <- diff(peakIdcs)
  peakValDiff <- diff(peakVals)
  # make sure the difference vectors are equal length
  if (length(peakDistDiff) < length(peakValDiff)) {
    stop("peaks and value must be the same length")
  }
  # calculate the vector of difference values for all peak samples
  peakValDiff2 <- peakValDiff / peakDistDiff
  # calculate a filled vector by repeating each difference value according to the difference between peaks
  peakFill <- rep(peakValDiff2, times=peakDistDiff)
  # compute the cummulative sum 
  peakFill2 <- cumsum(c(tsData[1], peakFill))
  # output
  return(peakFill2)
} # end peakLineFn()


# respInh <- peakLineFn(tsData=tsData)
# plot.ts(respInh)  
#   
#   
# chartDF$c_Move1Max <- peakLineFn(tsData=tsData,  peaks="upper", w=25)
# 
# chartDF$c_Move1Min <- peakLineFn(tsData=tsData,  peaks="lower", w=25)



