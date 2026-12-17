boxStdResid <- function(eList) {
  # this function computes the standardized residuals from a fitted WRTDS model
  # and plots the standardized residuals by year
  INFO <- getInfo(eList)
  note <- if (INFO$wall == TRUE) "Modeled with Wall" else "Standard WRTDS model"
  Sample <- getSample(eList)

  Sample$StdResid <- (log(Sample$ConcAve) - Sample$yHat) / Sample$SE
  title <- paste(INFO$station_nm, INFO$paramShortName, "\n", note)
  boxplot(Sample$StdResid ~ Sample$waterYear, main = title)
  abline(h = 0, col = "red")
  box()
}
