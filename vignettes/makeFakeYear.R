makeFakeYear <- function(Dec, split) {
  # Dec is a vector of decimal dates
  # split is the wall
  decimalPart <- Dec - trunc(Dec)
  fractBreak <- split - trunc(split)
  wholeBreak <- trunc(split)
  fakeDec <- ifelse(
    decimalPart >= fractBreak,
    wholeBreak + decimalPart,
    wholeBreak + 1 + decimalPart
  )
  fakeDec <- ifelse(Dec >= split, fakeDec, Dec)
  return(fakeDec)
}
