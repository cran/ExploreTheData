#
#  Create input data frame for testing CompareCategoricalLevels.R
#

BuildCatDiffInput <- function(){
  #
  catVar <- c(rep("a", 100), rep("b", 100), rep("c", 100))
  auxVar <- c(rep("Set1", 30), rep("Set2", 70),
              rep("Set1", 50), rep("Set2", 50),
              rep("Set1", 90), rep("Set2", 10))
  DF <- data.frame(catVar = catVar, auxVar = auxVar)
  #
  return(DF)
}
