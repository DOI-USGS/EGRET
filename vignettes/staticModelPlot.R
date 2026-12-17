staticModelPlot <- function(eList, splitDate, startPlot, endPlot) {
  # eList just needs INFO, Daily, and Sample (no model needed)
  # splitDate  is in date form like "2016-10-01", this is the "wall"
  # startPlot is the starting date for the plot should be at least a year before split
  # but for more resolution it could even be after splitDate
  #
  # special case for pH, the data in the Sample data frame are exp(pH#
  split <- decimal_date(as.Date(splitDate))
  start <- decimal_date(as.Date(startPlot))
  end <- decimal_date(as.Date(endPlot))
  Sample <- getSample(eList)
  INFO <- getInfo(eList)
  Sam1 <- subset(Sample, DecYear < split)
  DecLow <- Sam1$DecYear[1] - 0.01
  DecHigh <- split + 0.01
  # setting up
  Dec <- Sample$DecYear
  LQ <- Sample$LogQ
  fakeDec <- makeFakeYear(Dec, split)
  yobs <- log(Sample$ConcAve)
  n <- length(LQ)
  # shortening the number of cases we have to solve for, based on the limits of the graph
  z <- data.frame(Dec, LQ, fakeDec, yobs)
  z <- subset(z, Dec >= start & Dec <= end)
  # here we use a direct estimate of yHat and SE using survival regression
  # rather than using a computed surface
  result <- runSurvReg(z$fakeDec, z$LQ, DecLow, DecHigh, Sam1, verbose = FALSE)
  yHat <- result[, 1]
  y05 <- result[, 1] + qnorm(0.05) * result[, 2]
  y25 <- result[, 1] + qnorm(0.25) * result[, 2]
  y75 <- result[, 1] + qnorm(0.75) * result[, 2]
  y95 <- result[, 1] + qnorm(0.95) * result[, 2]
  par(
    las = 1,
    tck = 0.03,
    xaxs = "i",
    yaxs = "i",
    mar = c(5, 5, 5, 5) + 0.1,
    mgp = c(3, 0.5, 0)
  )
  # computing scaling for horizontal lines
  difDec <- Sample$DecYear[2:n] - Sample$DecYear[1:n - 1]
  h <- 0.2 * median(difDec)
  xlim <- c(start, end)
  # finding min and max within the data
  z <- data.frame(z, y05, y25, yHat, y75, y95)
  ymin <- min(z$yobs, z$y05)
  ymax <- max(z$yobs, z$y95)
  ylim <- c(0.97 * ymin, 1.03 * ymax)
  title <- paste(
    INFO$shortName,
    INFO$paramShortName,
    "split at",
    splitDate,
    "\nDots are observed, Horizontal red lines are median estimates\nWide vertical bars are 50% prediction intervals, Narrow vertical bars are 90% prediction intervals"
  )
  ylab <- paste("natural log of", INFO$param.units)
  plot(
    z$Dec,
    z$yobs,
    pch = 19,
    cex = 0.65,
    col = "black",
    xlab = "Time, in Years",
    ylab = ylab,
    xlim = xlim,
    ylim = ylim,
    cex.main = 0.9,
    main = title,
    axes = FALSE
  )
  axis(1, at = NULL)
  axis(2, at = NULL)
  axis(3, at = NULL, labels = FALSE)
  for (i in 1:n) {
    lines(
      x = c(z$Dec[i] - h, z$Dec[i] + h),
      y = rep(z$yHat[i], 2),
      col = "red",
      lwd = 2.2
    )
    lines(
      x = rep(z$Dec[i], 2),
      y = c(z$y25[i], z$y75[i]),
      col = "red",
      lwd = 1.7
    )
    lines(
      x = rep(z$Dec[i], 2),
      y = c(z$y05[i], z$y95[i]),
      col = "red",
      lwd = 0.7
    )
  }
  abline(v = split, col = "blue", lwd = 2)

  box()
}
