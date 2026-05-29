library(pwr)
library(doFuture)
library(doRNG)
library(parallel)
library(tidyverse)
library(glue)
library(rpact)
library(ggsci)
source("PRIApp/functions.R")

compute_power_and_N <- function(target_power = NA, theta = NA, n = NA, correction = "P", stages = 4) {
  # Compute, for a given PRIAD, the N required to achieve a desired level 
  # of power, or the power achieved by a given N
  if (is.na(n)) {
    n <- pwr.t.test(d = theta, power = target_power, sig.level = .025, alternative = "greater")$n * 2
  } else if (is.na(target_power)) {
    target_power <- pwr.t.test(d = theta, n = n / 2, sig.level = .025, alternative = "greater")$power
  }
  correction <- as.character(correction)
  design <- getDesignGroupSequential(typeOfDesign = correction, alpha = 0.025, kMax = stages)
  outcomes <- getPowerMeans(
    design = design,
    groups = 2,
    alternative = theta,
    stDev = 1,
    allocationRatioPlanned = 1,
    maxNumberOfSubjects = n,
    normalApproximation = FALSE
  )
  achieved_power <- outcomes$overallReject
  achieved_N <- outcomes$expectedNumberOfSubjects
  list(
    Theta = theta, Target_Power = target_power, Power_PRIAD = achieved_power, N_FIXED = n, N_PRIAD = achieved_N,
    N_Stages = stages, Correction = correction
  )
}

# Effect size (doesn't matter for the simulation, but this one plays
# well with a range of sample sizes)
THETA <- .3
# Sample sizes
NS <- seq(20, 900, 1)
# Four types of PRIADs: Pocock vs. O'Brien-Fleming, and 2 vs 4 stages
CORRECTIONS <- c("P", "OF")
N_STAGES <- c(2, 4)
# All combinations of sample size, 
combinations <- expand.grid(N=NS, Correction=CORRECTIONS, N_Stages=N_STAGES)

# Parallel simulation to speed things up:
registerDoFuture()
numCores <- detectCores()
plan(multisession, workers = numCores)
registerDoRNG(20230811)
simulated_results <-
  foreach(
    s = 1:nrow(combinations),
    .combine = rbind
  ) %dopar% {
    # Function from the PRIApp that computes the power and expected sample size
    # of a PRIAD
    compute_power_and_N(
      theta=THETA,
      n = combinations[s, "N"],
      target_power = NA,
      correction = combinations[s, "Correction"],
      stages = combinations[s, "N_Stages"]
    )
  }

results <- simulated_results %>%
  as.data.frame() %>%
  mutate_at(c("Theta", "N_FIXED", "Power_PRIAD", "N_PRIAD", "N_Stages"), as.numeric) %>%
  mutate_at(c("Correction"), as.character) %>%
  mutate(
    Power_Fixed = pwr.t.test(n = N_PRIAD / 2, d = Theta, sig.level = .025, alternative = "greater")$power,
    Power_Ratio = (Power_PRIAD - Power_Fixed) / Power_Fixed,
    N_Stages = glue("{N_Stages} Stages")
  ) %>%
  rowwise() %>%
  # Calculating the Fixed N power equivalent to the sample size collected by the PRIAD.
  mutate(N_Equal_Power = {
    objective <- function(x) {
      (pwr.t.test(n = x[1] / 2, d = Theta)$power - Power_PRIAD)
    }
    x <- finding_root_bisect(objective, 10, 10000000)
    x
  })

# Preparing the results for plot
results_for_plot <- results %>%
  ungroup() %>%
  mutate(
    N_Ratio = N_Equal_Power / N_PRIAD ,
    Correction = as.factor(
      case_when(
        Correction == "OF" ~ "O'Brien-Fleming",
        Correction == "P" ~ "Pocock"
      )
    )
  ) %>% mutate(Design = factor(glue("{N_Stages} {Correction}"),
                               levels=c("2 Stages O'Brien-Fleming", "4 Stages O'Brien-Fleming",
                                        "2 Stages Pocock", "4 Stages Pocock")))

# Plotting the Results
results_plot <- results_for_plot %>%
  ggplot(aes(x = Power_PRIAD, y = N_Ratio, colour = Design, linetype=Design)) +
  geom_line(linewidth=.8) +
  scale_color_nejm() +
  geom_hline(yintercept = 1, linetype = "dashed") + scale_linetype_manual(values=c("solid", "dashed", "longdash", "dotted")) +
  theme_light(base_size = 13) + ylab("Efficiency Gains of PRIAD\n(Obs. Fixed N) / (Obs. PRIAD)") + 
  xlab("Power") + 
  scale_x_continuous(limits=c(.1, .99), breaks=c(.01, seq(.1, .90, .1), .99), expand=c(0, .01)) +
  scale_y_continuous(breaks=seq(.5, 2.5, .1), limits=c(.6, 2), expand=c(0, 0)) +
  theme(
    legend.position = c(0.5, .85),
    legend.title=element_blank()
  ) 
ggsave(plot=results_plot, filename="Figures/Figure4.png", width=10, height=6.38, dpi=400)

