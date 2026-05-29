library(MASS)
library(pwr)
library(doFuture)
library(doRNG)
library(doParallel)
library(tidyverse)
library(rpact)
library(effsize)
source("PRIApp/functions.R")

# Critical values of different kinds of PRIADs
PCRITS <- list(
  "P" = list(
    "2" = c(.0294, .0294),
    "4" = c(0.0182, 0.0182, 0.0182, 0.0182)
  ),
  "OF" = list(
    "2" = c(0.0052, 0.048),
    "4" = c(1e-04, 0.0042, 0.0194, 0.0429)
  )
)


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

run_PRIAD <- function(data, n_stages, correction) {   # Function to run a PRIAD
  pcrits <- PCRITS[[correction]][[as.character(n_stages)]] # Critical value
  N <- nrow(data) # Sample size at different stages
  fraction_collected <- seq(1 / n_stages, 1, 1 / n_stages)
  ns <- floor(N * fraction_collected)
  for (i in 1:n_stages) {
    # At each stage...
    n <- ns[i]
    pcrit <- pcrits[[i]]
    p <- t.test(data[1:n, 1], data[1:n, 2])$p.value
    # Check if the data is significant at the critical level
    if (p < pcrit) {
      # If so, return the p-value and Cohen's d
      d <- cohen.d(data[1:n, 1], data[1:n, 2])$estimate
      return(list(pval = p, d = d, sig = TRUE, fraction_collected = fraction_collected[i], n = n))
    }
  }
  # Else, return the final p-value and Cohen's d
  p <- t.test(data[, 1], data[, 2])$p.value
  d <- cohen.d(data[, 1], data[, 2])$estimate
  return(list(pval = p, d = d, sig = FALSE, fraction_collected = 1, n = n))
}

# Simulate one experiment, with PRIAD and Fixed N
simulate_experiment <- function(N_Fixed, N_PRIAD, theta, power, n_stages = 2, correction = "P") {
  # Setup for data: Multivariate normal with effect size of theta
  corr <- 0
  sigma <- matrix(c(
    1, 0,
    0, 1
  ), ncol = 2)
  mu <- c(0, theta)
  # Data for Fixed N
  data_fixed <- MASS::mvrnorm(n = N_Fixed, mu, sigma)
  # p-value and Cohen's d of Fixed N
  pval_fixed <- t.test(data_fixed[, 1], data_fixed[, 2])$p.value
  d_fixed <- cohen.d(data_fixed[, 1], data_fixed[, 2])$estimate
  
  # Data for PRIAD
  data_PRIAD <- MASS::mvrnorm(n = N_PRIAD, mu, sigma)
  results_PRIAD <- run_PRIAD(data_PRIAD, n_stages, correction)
  
  # Return results into a list
  list(
    theta = theta,
    n_stages = n_stages, correction = correction, power = power,
    pval_fixed = pval_fixed, d_fixed = d_fixed, 
    sig_fixed = pval_fixed < .05, fractioncollected_fixed = 1, n_fixed = N_Fixed,
    pval_PRIAD = results_PRIAD$pval, d_PRIAD = results_PRIAD$d, sig_PRIAD = results_PRIAD$sig,
    fractioncollected_PRIAD = results_PRIAD$fraction_collected, n_PRIAD = results_PRIAD$n
  )
}

# Putting it all together: Running the simulation

# Effect size (doesn't matter for the simulation, the important variable is power)
THETA <- .3
# Target Power Levels
TARGET_POWER <- seq(.25, .975, .025)
# Four types of PRIADs: Pocock vs. O'Brien-Fleming, and 2 vs 4 stages
CORRECTIONS <- c("P", "OF")
N_STAGES <- c(2, 4)
# All combinations of sample size,
combinations <- expand.grid(
  Correction = CORRECTIONS,
  N_Stages = N_STAGES,
  Target_Power = TARGET_POWER
)

# Calculating the N required to give equal power to PRIAD and to Fixed N 
# designs, using parallel simulation to speed things up:
registerDoFuture()
numCores <- detectCores()
plan(multisession, workers = numCores)
registerDoRNG(20230811)
N_for_power <-
  foreach(
    s = 1:nrow(combinations),
    .combine = rbind
  ) %dopar%
  {
    # Function from the PRIApp that computes the power and expected sample size
    # of a PRIAD
    compute_power_and_N(
      theta = THETA,
      n = NA,
      target_power = combinations[s, "Target_Power"],
      correction = combinations[s, "Correction"],
      stages = combinations[s, "N_Stages"]
    )
  } %>%
  # Returning the data in a data frame
  as.data.frame() %>%
  mutate_at(c("Theta", "N_FIXED", "Power_PRIAD", "N_PRIAD", "N_Stages", "Target_Power"), as.numeric) %>%
  mutate_at(c("Correction"), as.character) %>%
  rowwise() %>%
  # Calculating the Fixed N power equivalent to the sample size collected by the PRIAD.
  mutate(N_Fixed = round({
    objective <- function(x) {
      (pwr.t.test(n = x[1] / 2, d = Theta)$power - Power_PRIAD)
    }
    x <- finding_root_bisect(objective, 10, 10000000)
    x
  } / 2), N_PRIAD = round(N_FIXED / 2)) %>%
  select(Theta, Target_Power, N_PRIAD, N_Fixed, N_Stages, Correction) %>%
  as.data.frame()

# Now that we have the sample sizes for PRIAD and Fixed N, run the experiments

# Number of scenarios: Power levels x Type of PRIAD
n_scenarios <- nrow(N_for_power)

# 10,000 experiments for each scenario
n_experiments <- 10000

# Random numbers for reproducible output
rng <- RNGseq(n_scenarios * n_experiments, 1234)

# Firing up the parallel processing
numCores <- detectCores()
cl <- makeCluster(numCores)
registerDoParallel(cl)

# Running all the experiments!
experiments <-
  foreach(
    i = 1:n_scenarios,
    .combine = rbind,
    .packages = c("effsize", "tidyverse")
  ) %:% foreach(
    j = 1:n_experiments,
    r = rng[(i - 1) * n_experiments + 1:n_experiments],
    .combine = rbind
  ) %dopar% {
    rngtools::setRNG(r)
    row <- N_for_power %>% slice(i)
    simulate_experiment(
      row$N_Fixed, row$N_PRIAD, row$Theta, row$Target_Power,
      row$N_Stages, row$Correction
    )
  }

# Wrangling the results of the experiments
experiments_long <- experiments %>%
  as_tibble() %>% 
  unnest(everything()) %>% 
  group_by(theta, n_stages, correction, power) %>%
  mutate(exp_number = row_number()) %>%
  ungroup() %>%
  pivot_longer(c(
    d_fixed, d_PRIAD, pval_fixed, pval_PRIAD, sig_fixed, sig_PRIAD,
    fractioncollected_fixed, fractioncollected_PRIAD, n_fixed, n_PRIAD
  )) %>%
  mutate(Method = str_remove(name, ".*_"), Stat = str_remove(name, "_.*")) %>%
  select(!name) %>%
  pivot_wider(names_from = Stat, values_from = value) %>% 
  mutate(
    d = -d,
    Partial = fractioncollected < 1,
    Inflation = d / .3,
    Status = case_when(
      Partial == T ~ "Sig. At Interim", sig == T ~ "Sig. At Final",
      sig == F ~ "Non Sig."
    )
  )

# Saving the results of the experiments
experiments_long %>% write_csv("WebAppendix_SimulatedExperiments.csv")