library(rpact)
source("functions.R")

design <- getDesignGroupSequential(typeOfDesign="P", alpha=.025, sided=1, kMax = 2)
compute_conditional_power(design, 4, 100)


compute_conditional_power_threestages <- function(design, t, n){
  meandiff <- t*sqrt(1/n)
  print(meandiff)
  data <- getDataset(n1=c(n/4,n/4),
                     n2=c(n/4, n/4),
                     means1=c(0, 0),
                     means2=c(meandiff, meandiff),
                     stDevs1=c(1, 1),
                     stDevs2=c(1, 1))
  print(data)
  stageResults <- getStageResults(design, dataInput=data, stage=1)
  print(stageResults)
  print(getConditionalPower(stageResults, nPlanned = n, thetaH1=.2, allocationRatioPlanned = 1))
}


design <- getDesignGroupSequential(typeOfDesign="P", alpha=.025, sided=1, kMax = 3)
compute_conditional_power_threestages(design, -1, 100)
