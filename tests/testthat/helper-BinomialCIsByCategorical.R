#
#  Generate input for testing BinomialCIsByCategorical.R
#
BuildCIinput <- function(){
  catVar <- c(rep("a", 100), rep("b", 100), rep("c", 100))
  binVar <- c(rep(0, 80), rep(1, 20),
              rep(0, 50), rep(1, 50),
              rep(0, 20), rep(1, 80))
  DF <- data.frame(catVar = catVar, binVar = binVar)
  return(DF)
}
