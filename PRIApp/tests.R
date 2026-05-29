library(rpact)



twos_design <- getDesignGroupSequential(typeOfDesign="P", alpha=.05, sided=2, kMax = 2)
ones_design <- getDesignGroupSequential(typeOfDesign="P", alpha=.025, sided=1, kMax = 2)

design <- getDesignGroupSequential(typeOfDesign="asOF", alpha=.05, sided=2, kMax = 2, beta=.2,
                                   typeBetaSpending = "bsOF")

getSampleSizeMeans(design, alternative = .2)


design <- getDesignGroupSequential(typeOfDesign="asOF", alpha=.05, sided=1, kMax = 2, beta=.2)
# This function gives you the sample size you need to achieve the desired level of power.
getSampleSizeMeans(design, alternative = c(.2))


design <- getDesignGroupSequential(typeOfDesign="asOF", alpha=.05, sided=1, kMax = 2, beta=.2, typeBetaSpending="bsOF")
# This function gives you, for a fixed N, the amount of power you'll have to detect the effect.
getPowerAndAverageSampleNumber(design, theta =c(0, .1, .2, .3), nMax = 200)


design <- getDesignGroupSequential(typeOfDesign="asOF", alpha=.05, sided=1, kMax = 2, beta=.2)
# This function gives you the sample size you need to achieve the desired level of power.
getPowerAndAverageSampleNumber(design, theta =c(0, .1, .2, .3), nMax = 200)

getPowerMeans()


base_design <- getDesignGroupSequential(typeOfDesign="OF", alpha=.025, sided=1, kMax = 1, beta=.2)
design <- getDesignGroupSequential(futilityBounds =c(0), typeOfDesign="OF", alpha=.025, sided=1, kMax = 2, beta=.2, informationRates = c(.2, 1))
getPowerMeans(design, maxNumberOfSubjects = 400, alternative = c(.1, .2, .3))
getPowerAndAverageSampleNumber(design, theta=c(0, .1, .2, .3))
getPowerAndAverageSampleNumber(base_design, theta=c(0, .1, .2, .3))
