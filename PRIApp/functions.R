library(rpact)
library(pwr)
library(tidyverse)
library(glue)

# 1. Utility Functions

finding_root_bisect <- function(f, a, b, num = 10, eps = 1e-05)
# Adapted from function BFfzero in library NLRoot: Finds the root of a function using the 
# bissect method.
{
  h <- abs(b - a) / num
  i <- 0
  j <- 0
  a1 <- b1 <- 0
  while (i <= num) {
    a1 <- a + i * h
    b1 <- a1 + h
    if (f(a1) == 0) {
      return(a1)
    } else if (f(b1) == 0) {
      return(b1)
    } else if (f(a1) * f(b1) < 0) {
      repeat {
        if (abs(b1 - a1) < eps) {
          break
        }
        x <- (a1 + b1) / 2
        if (f(a1) * f(x) < 0) {
          b1 <- x
        } else {
          a1 <- x
        }
      }
      return((a1 + b1) / 2)
    }
    i <- i + 1
  }
}


build_df_es <- function(lbound_es, ubound_es, dist_es) {
  # Generate a dataframe of expected effect sizes
  ## lbound_es: The lower bound of the effect size distribution
  ## ubound_es: The upper bound of the effect size distribution
  ## dist_es: The type of distribution (normal or uniform)
  if (lbound_es != ubound_es) {
    if (dist_es == "normal") {
      m_es <- (ubound_es + lbound_es) / 2 # Mean
      sd_es <- ((ubound_es - lbound_es) / qnorm(.975)) / 2 # SD
      range_es_raw <- seq(m_es - sd_es * 6, m_es + sd_es * 6, .01)
      # Probability of being in between two effect sizes in vector
      prob_es <- diff(pnorm(range_es_raw, mean = m_es, sd = sd_es))
    } else {
      # Vector of effect sizes
      range_es_raw <- seq(lbound_es, ubound_es, .01)
      # Probability of being in between two effect sizes in vector
      prob_es <- diff(punif(range_es_raw, lbound_es, ubound_es))
    }
    # Midpoint of vector of effect sizes
    range_es <-
      range_es_raw[-length(range_es_raw)] + diff(range_es_raw) / 2
    # Matching each effect size to its probability
    df_es <- data.frame(prob = prob_es, d = range_es)
  } else {
    df_es <- data.frame(prob = c(1), d = lbound_es)
  }
  df_es
}

compute_power_and_n_PRIAD <- function(design, maxN, df_es, scaling_factor = 1) {
  # Computes the expected power and N of a PRIAD
  ## design: An RPACT instance of GroupSequentialDesign
  ## maxN: The maximum N of the design.
  ## df_es: A dataframe of expected effect size probabilities with two columns: 'd' and 'prob'
  ## scaling_factor: A scaling factor for the sample size.

  range_es <- df_es$d # Vector of expected effect sizes
  # RPACT function to get the expected power and N, conditional on MaxN and ES
  powerMeans_PRIAD <-
    getPowerMeans(design,
      maxNumberOfSubjects = maxN * (1 / scaling_factor),
      alternative = range_es
    )
  expected_N_PRIAD <- powerMeans_PRIAD$expectedNumberOfSubjects # Vector of expected N
  expected_power_PRIAD <- powerMeans_PRIAD$overallReject # Vector of expected power

  df_PRIAD <- (
    # Dataset matching expected ES, expected N, expected power
    data.frame(d = range_es, Power = expected_power_PRIAD, N = expected_N_PRIAD * scaling_factor) %>%
      rename(Power_PRIAD = Power, N_PRIAD = N) %>%
      left_join(df_es, by = join_by(d)) %>%
      pivot_longer(
        -c("d", "prob"),
        names_to = c(".value", "Design"),
        names_pattern = "(.+)_(.+$)"
      ) %>%
      # Weighting by probability of each effect size
      mutate(
        Weighted_N = N * prob,
        Weighted_Power =
          Power * prob
      ))
  df_PRIAD
}


compute_power_and_n_fixed <- function(maxN, df_es, scaling_factor = 1) {
  # Computes the expected power and N of a fixed N design
  ## maxN: The maximum N of the design.
  ## df_es: A dataframe of expected effect size probabilities with two columns: 'd' and 'prob'
  ## scaling_factor: A scaling factor for the sample size.

  range_N <- seq(round(maxN / 4), maxN + 10, 10) # Range of sample size
  range_es <- df_es$d # Range of effect sizes
  df_fixed <-
    (
      # All combinations of (sample size, effect size)
      data.frame(expand.grid(range_es, range_N)) %>%
        rename(d = Var1, N = Var2) %>%
        left_join(df_es) %>%
        mutate(
          # Expected power for each combination
          Power =
            pwr.t.test(
              d = d,
              n = (N * (1 / scaling_factor)) / 2, # N per cell
              alternative = "greater",
              sig.level = .025 # One-sided test
            )$power
        ) %>%
        mutate(
          # Weighting by probability of effect sizes
          Weighted_N = N * prob,
          Weighted_Power = Power * prob
        ) %>%
        group_by(N) # Grouping by N
        %>%
        summarise(
          # Summing over effect sizes to get expected power.
          mean_Power = sum(Weighted_Power),
          .groups = "drop") %>%
        mutate(Design = "Fixed") %>%
        rename(mean_N = N)
    )
  return(df_fixed)
}

compute_stopping_prob <- function(design, maxN, df_es,scaling_factor = 1) {
  thresholds <- design$stageLevels * 2
  powerMeans_PRIAD <-
    getPowerMeans(design,
      maxNumberOfSubjects = maxN * (1 / scaling_factor),
      alternative = df_es$d
    )

  futility_prob <- data.frame(t(powerMeans_PRIAD$futilityPerStage)) * df_es$prob
  futility_prob <- futility_prob %>%
    summarise(across(everything(), ~ sum(., na.rm = TRUE))) %>%
    unlist()
  futility_prob <- c(futility_prob, 0, 0)

  reject_prob <- data.frame(t(powerMeans_PRIAD$rejectPerStage)) * df_es$prob
  reject_prob <- reject_prob %>%
    summarise(across(everything(), ~ sum(., na.rm = TRUE))) %>%
    unlist()
  reject_prob <- c(reject_prob, 1 - sum(reject_prob) - sum(futility_prob))
  overall_prob <- c(reject_prob, futility_prob)
  df_stopping_prob <- data.frame(
    "N" = rep(c(round(design$informationRates * maxN), maxN), 2),
    "Thresholds" = rep(c(thresholds, thresholds[length((thresholds))]), 2),
    "Probability" = overall_prob,
    "Outcome" = c(rep("Reject H0", length(reject_prob) - 1), "Not Reject H0", rep("Futility Stop", length(reject_prob)))
  )
  df_stopping_prob
}

compute_design_summary <- function(df_PRIAD, df_fixed, df_es, df_stopping_prob, scaling_factor=1) {
  df_PRIAD_agg <- df_PRIAD %>%
    group_by(Design) %>%
    summarise(
      mean_N = sum(Weighted_N),
      mean_Power = sum(Weighted_Power),
      .groups = "drop"
    )
  mean_n_PRIAD <- df_PRIAD_agg$mean_N
  expected_power_PRIAD <- df_PRIAD_agg$mean_Power
  expected_power_fixed <- sum(pwr.t.test(n = (mean_n_PRIAD / 2) / scaling_factor, d = df_es$d)$power * df_es$prob)
  objective <- function(x) {
    (sum(pwr.t.test(n = x[1] / 2 / scaling_factor, d = df_es$d)$power * df_es$prob) - expected_power_PRIAD)
  }
  mean_n_fixed <- finding_root_bisect(objective, 30, 1000000)
  power_n_summary_table <- data.frame(list("N Collected" = c(mean_n_PRIAD, mean_n_PRIAD, mean_n_fixed), "Power Achieved" = c(expected_power_PRIAD, expected_power_fixed, expected_power_PRIAD)), check.names = FALSE)
  row.names(power_n_summary_table) <- c("PRIAD", "Fixed (Equiv. N)", "Fixed (Equiv. Power)")
  comparison <- if (expected_power_fixed > expected_power_PRIAD) {
    c("lower", "larger", "This typically happens when the PRIAD has low statistical power overall, and low power to detect the effect at interim analysis. We recommend increasing the Max N, using a spending function that is more conservative at the interim stages, and/or decreasing the number of peeks")
  } else {
    c("greater", "smaller", "Under these assumptions, we recommend using this PRIAD")
  }
  stopping_prob_summary_table <- df_stopping_prob %>%
    distinct() %>%
    mutate(Probability = glue("{round(Probability*100, 1)}%")) %>%
    pivot_wider(names_from = Outcome, values_from = Probability, values_fill = "0%") %>%
    mutate(Stage = row_number()) %>%
    mutate(Label = glue("Stage {Stage}<br>N = {N}<br>α = {round(Thresholds, 5)}")) %>%
    select(c(Label, `Futility Stop`, `Reject H0`, `Not Reject H0`)) %>%
    column_to_rownames(var = "Label")

  list(
    "power_n_summary_table" = power_n_summary_table,
    "summary_outro" = glue(
      "This plot and table show that, compared to Fixed N designs, the PRIAD \\
           achieves a {comparison[1]} level of power for the same number of \\
           observations collected (equivalently, collects a {comparison[2]} \\
           number of observations to achieve the same level of power). {comparison[3]}.<br/><br/> \\
           Click the other tabs to see: <ul>
        <li>A histogram of the average expected outcomes of this PRIAD at each stage.
        <li>The text to pre-register this PRIAD.
        <ul/>"
    ),
    "stopping_prob_summary_table" = stopping_prob_summary_table
  )
}


build_plots <- function(df_PRIAD, df_fixed, df_stopping_prob) {
  # Build the plots for the web app.
  df_PRIAD_agg <- df_PRIAD %>%
    group_by(Design) %>%
    summarise(
      mean_N = sum(Weighted_N),
      mean_Power = sum(Weighted_Power),
      .groups = "drop"
    )

  df_agg <- rbind(df_PRIAD_agg, df_fixed)

  min_power <- min(df_agg$mean_Power)
  max_power <- max(df_agg$mean_Power)
  min_N <- min(df_agg$mean_N)
  max_N <- max(df_agg$mean_N)
  range_x <- (max_N - min_N)
  range_y <- (max_power - min_power)
  hist_total_Ns <- (
    df_PRIAD %>%
      ggplot(aes(
        x = N,
        y = after_stat(density),
        weight = prob,
        fill = Design
      )) +
      geom_histogram(
        alpha = .6,
        position = "identity",
        binwidth = 20,
        fill = "darkblue"
      ) +
      labs(fill = "Design") +
      scale_y_continuous(
        breaks = NULL,
        minor_breaks = NULL
      ) +
      theme_light() +
      xlim(c(min_N - 10, max_N) + 10) +
      theme(legend.position = "none")
  )

  stages_df <- df_stopping_prob %>%
    distinct(N, Thresholds) %>%
    mutate(Stage = row_number()) %>%
    mutate(Label = glue("Stage {Stage}\nN = {N}\np_crit = {round(Thresholds, 5)}"))

  breaks <- stages_df$N
  labels <- stages_df$Label

  expected_outcomes <- (
    ggplot(df_stopping_prob, aes(
      x = N,
      y = Probability,
      fill = Outcome
    )) +
      geom_col(width = 20) +
      theme_light(base_size = 13) +
      theme(axis.text.x = element_text(size = 14)) +
      scale_x_continuous(breaks = breaks, labels = labels) +
      xlab("")

  )

  power_n_comparisons <- (
    df_agg %>%
      ggplot(aes(x = mean_N, y = mean_Power, color = Design, linetype = Design, shape = Design)) +
      geom_line(data = . %>% filter(Design == "Fixed")) +
      geom_point(data = . %>% filter(Design == "PRIAD"), size = 3) +
      scale_color_manual(name = "Design", values = c("PRIAD" = "darkblue", "Fixed" = "darkgrey")) +
      scale_linetype_manual(values = c("solid", NA)) +
      scale_shape_manual(values = c(NA, 16)) +
      xlim(c(min_N - 10, max_N + 10)) +
      ylim(min_power, max_power) +
      annotate("text",
        x = min_N + range_x * .6 + 10, y = min_power + range_y * .4,
        size = 4, color = "darkred", label = "Worse Performance\nThan Fixed N"
      ) +
      annotate("text",
        x = min_N + range_x * .2 + 10, y = min_power + range_y * .85,
        size = 4, color = "darkgreen", label = "Better Performance\nThan Fixed N"
      ) +
      xlab("Avg. N Collected") +
      ylab("Avg. Power Achieved") +
      theme_light(base_size = 13) +
      theme(
        legend.position = c(0.5, .1),
        legend.direction =
          "horizontal"
      ))
  list(
    "power_n_comparisons" = power_n_comparisons,
    "expected_outcomes" = expected_outcomes
  )
}
