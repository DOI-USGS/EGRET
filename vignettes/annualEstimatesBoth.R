annualEstimatesBoth <- function(eList, splitDate) {
  # eList just needs INFO, Daily, and Sample (no model needed)
  # splitDate  is in date form like "2016-10-01", this is the "wall"
  # the splitDate is the first date after the wall
  # there are two models, the piecewise estimated (the wall)
  # the static model uses the first part of the piecewise and then uses the static model after
  split <- decimal_date(as.Date(splitDate))
  splitJulian <- julian.Date(as.Date(splitDate), origin = as.Date("1850-01-01"))
  splitJulian <- as.numeric(splitJulian)
  Daily <- getDaily(eList)
  Sample <- getSample(eList)
  INFO <- getInfo(eList)
  firstJulian <- Daily$Julian[1]
  nDays <- length(Daily$Julian)
  lastJulian <- Daily$Julian[nDays]
  endJulianBeforeWall <- splitJulian - 1
  # computing indexes for split
  start1 <- 1
  end1 <- endJulianBeforeWall - firstJulian + 1
  start2 <- end1 + 1
  end2 <- nDays
  Sam1 <- subset(Sample, Julian <= endJulianBeforeWall)
  DecLow <- Sam1$DecYear[1] - 0.01
  nObs1 <- length(Sam1$Date)
  DecHigh <- Sam1$DecYear[nObs1] + 0.01
  minNumObs1 <- min(0.75 * nObs1, 100)
  minNumUncen1 <- 0.5 * minNumObs1
  # now we will compute the estimates for the first segment of Daily
  # need to add on columns for ConcDay and FluxDay
  ConcDay <- rep(NA, nDays)
  FluxDay <- rep(NA, nDays)
  Daily <- data.frame(Daily, ConcDay, FluxDay)
  DailyW <- Daily # this forms the basis of the Wall model
  DailyS <- Daily # this forms the basis of the Static model
  # now we will use the wall to estimate DailyW
  # first part (note that Static and Wall are identical for the first part)
  DecYear <- DailyW$DecYear[start1:end1]
  LQ <- DailyW$LogQ[start1:end1]
  result <- runSurvReg(
    DecYear,
    LQ,
    DecLow,
    DecHigh,
    Sam1,
    minNumObs = minNumObs1,
    minNumUncen = minNumUncen1,
    verbose = FALSE
  )
  DailyW$ConcDay[start1:end1] <- result[, 3]
  DailyW$FluxDay[start1:end1] <- DailyW$ConcDay[start1:end1] *
    DailyW$Q[start1:end1] *
    86.4
  DailyS <- DailyW # remember that up through the split DailyS and DailyW are the same
  # now the second part of the record, past the wall
  # first the wall version
  Sam2 <- subset(Sample, Julian >= splitJulian)
  nObs2 <- length(Sam2$Date)
  DecLow2 <- Sam2$DecYear[1] - 0.01
  DecHigh2 <- Sam2$DecYear[nObs2] + 0.01
  minNumObs2 <- min(0.75 * nObs2, 100)
  minNumUncen2 <- 0.5 * minNumObs2
  DecYear <- DailyW$DecYear[start2:end2]
  LQ <- DailyW$LogQ[start2:end2]
  result <- runSurvReg(
    DecYear,
    LQ,
    DecLow2,
    DecHigh2,
    Sam2,
    minNumObs = minNumObs2,
    minNumUncen = minNumUncen2,
    verbose = FALSE
  )
  DailyW$ConcDay[start2:end2] <- result[, 3]
  DailyW$FluxDay[start2:end2] <- result[, 3] * DailyW$Q[start2:end2] * 86.4
  # now the static model
  DecYear <- makeFakeYear(DecYear, split)
  result <- runSurvReg(
    DecYear,
    LQ,
    DecLow,
    DecHigh,
    Sam1,
    minNumObs = minNumObs1,
    minNumUncen = minNumUncen1,
    verbose = FALSE
  )
  DailyS$ConcDay[start2:end2] <- result[, 3]
  DailyS$FluxDay[start2:end2] <- result[, 3] * DailyS$Q[start2:end2] * 86.4
  # now summarize by annual means and bring the two sets of results together
  arW <- setupYears(DailyW)
  arS <- setupYears(DailyS)
  nYears <- length(arW$DecYear)
  tOut <- array(dim = c(nYears, 6))
  tOut[, 1] <- arW[, 1]
  tOut[, 2] <- arW[, 2]
  tOut[, 3] <- arS[, 3]
  tOut[, 4] <- arS[, 4]
  tOut[, 5] <- arW[, 3]
  tOut[, 6] <- arW[, 4]
  names(tOut) <- c("Year", "Discharge", "sConc", "sFlux", "wConc", "wFlux")
  return(tOut)
}
