library(tidyverse)
library(glue)
library(rlang)
library(ggplot2)

###
# This file analyzes the already-reproduced JCR results.
# To re-create the data from scratch, run the R file "Reproducing_JCR_Results.R" first;
### 

# Loading the simulated results
simulated_results <- read_csv("JCR_Results_Reproduced_N1000_20240409.csv") %>% mutate(is_sig_orig = pval_orig <= .05) %>% mutate(N=N/Obs_Per_Participant)

# Processing the results of the simulations

# Maximum number of stages
N_STAGES <- 4
# Corrections and their significance thresholds
CORRECTIONS <- c("Pocock", "OF")
SIG_THRESHOLDS <-
  list(
    "Pocock" = list(
      `1` = c(0.05),
      `2` = c(0.0294, 0.0294),
      `3` = c(0.0220, 0.0220, 0.0220),
      `4` = c(0.0182, 0.0182, 0.0182, 0.0182)
    ),
    "OF" = list(
      `1` = c(0.05),
      `2` = c(0.0052, 0.048),
      `3` = c(5e-04, 0.0137, 0.0452),
      `4` = c(1e-04, 0.0042, 0.0194, 0.0429)
    )
  )

# Cost penalty imposed on failed studies.
# A penalty of 1 considers that each failed study that was originally significant
# would be re-run with equal sample size, of 2 with double the sample size, etc.
PENALTY_FAILED_STUDY <- 2

# Number of papers.
papers_stats <- simulated_results %>% distinct(Paper_ID, .keep_all = T)
papers_stats %>% count()

# Number of studies reanalyzed.
study_stats <- simulated_results %>% distinct(Paper_ID, Study_ID, .keep_all = T)
study_stats %>% count()

# Number of studies per paper:
study_stats %>%
  group_by(Paper_ID) %>%
  count() %>%
  pull(n) %>%
  summary()

# Percentage of studies significant:
simulated_results %>% summarise(Percent_Sig = mean(is_sig_orig))

# Generating the counterfactual outcomes for the "four stages" PRIADS
simulated_results_fourstages <- rbind(simulated_results)
# For each of the corrections...
for (correction in CORRECTIONS) {
  p_crits <- SIG_THRESHOLDS[[correction]]
  p_crit_four <- p_crits[[4]]
  # ... Check if each study would have returned a significant result at each peek.
  for (i in 1:4) {
    simulated_results_fourstages[, glue("is_sig_{i}_{correction}")] <-
      simulated_results_fourstages[, glue("pval_chunk_{i}")] <= p_crit_four[i]
  }
  simulated_results_fourstages <- (
    simulated_results_fourstages %>%
      mutate(
        # Compute the N achieved by the study, depending at which stage it first becomes significant.
        "Achieved_N_{correction}" := case_when(
          !!!parse_exprs(
            glue("(is_sig_{1:4}_{correction} == TRUE) ~ N*{c(.25, .50, .75, 1)}")
          ),
          .default =
            N * (1 + PENALTY_FAILED_STUDY)
        ),
        N_Stages = 4
      )
  )
}

# Now we repeat the same operation for the two stages
simulated_results_twostages <- rbind(simulated_results)
for (correction in CORRECTIONS) {
  p_crits <- SIG_THRESHOLDS[[correction]]
  p_crit_two <- p_crits[[2]]
  simulated_results_twostages[, glue("is_sig_1_{correction}")] <- FALSE
  for (i in c(2, 4)) {
    simulated_results_twostages[, glue("is_sig_{i}_{correction}")] <-
      simulated_results_twostages[, glue("pval_chunk_{i}")] <= p_crit_two[i/2]
  }
  simulated_results_twostages[, glue("is_sig_3_{correction}")] <-
    simulated_results_twostages[, glue("is_sig_2_{correction}")]
  simulated_results_twostages <- (
    simulated_results_twostages %>%
      mutate(
        "Achieved_N_{correction}" := case_when(
          !!!parse_exprs(
            glue("(is_sig_{1:4}_{correction} == TRUE) ~ N*{c(.25, .50, .75, 1)}")
          ),
          .default =
            N * PENALTY_FAILED_STUDY
        ),
        N_Stages = 2
      )
  )
}

# Now we bind all this together.
simulated_results_all <-
  rbind(simulated_results_twostages, simulated_results_fourstages)


# Result 1: Expected outcomes

# The outcome columns: All combinations of the four stages and the types of corrections.
outcome_columns_PRIAD <-
  expand.grid(stage = 1:4, correction = CORRECTIONS)

# Pulling these columns into a dataframe
outcomes <-
  simulated_results_all %>%
  group_by(Sim_ID, N_Stages) %>%
  summarise_at(c(
    glue(
      "is_sig_{outcome_columns_PRIAD$stage}_{outcome_columns_PRIAD$correction}"
    ),
    "is_sig_orig"
  ), mean) %>%
  mutate(across(
    all_of(glue(
      "is_sig_4_{CORRECTIONS}"
    )),
    ~1,
    .names = "is_sig_5_{str_extract(.col, '([^_]+)$')}"
  )) %>%
  # Adding columns for the Fixed N design: It only result in a significant
  # result at the ultimate stage
  mutate(
    is_sig_1_Fixed = 0,
    is_sig_2_Fixed = 0,
    is_sig_3_Fixed = 0,
    is_sig_4_Fixed = is_sig_orig,
    is_sig_5_Fixed = 1
  )

# Now converting these data in long form:
outcomes_columns_w_fixedn <-
  expand.grid(
    stage = 1:(N_STAGES + 1),
    correction = c(CORRECTIONS, "Fixed")
  )

# Recoding the columns before plotting
outcomes_long <-
  outcomes %>%
  # Pivoting the data in long form
  pivot_longer(
    glue(
      "is_sig_{outcomes_columns_w_fixedn$stage}_{outcomes_columns_w_fixedn$correction}"
    )
  ) %>%
  mutate(
    Peek = str_extract(name, "[1-5]"),
    Correction = str_extract(name, "([^_]+)$")
  ) %>%
  mutate(
    Outcome = factor(
      case_when(
        Peek == "5" ~ "Not sig. at 100%",
        Peek == "4" ~ "Sig. at 100%",
        Peek ==
          "3" ~ "Sig. at 75%",
        Peek == "2" ~ "Sig. at 50%",
        Peek ==
          "1" ~ "Sig. at 25%"
      ),
      levels = c(
        "Not sig. at 100%",
        "Sig. at 100%",
        "Sig. at 75%",
        "Sig. at 50%",
        "Sig. at 25%"
      )
    ),
    Correction = factor(
      case_when(
        Correction == "Fixed" ~ "Fixed N",
        Correction == "OF" ~ "O'Brien-Fleming",
        Correction == "Pocock" ~ "Pocock"
      ),
      levels = c(
        "Fixed N", "O'Brien-Fleming", "Pocock"
      )
    ),
    N_Stages =
      factor(
        case_when(
          N_Stages == "4" ~ "Four Stages",
          N_Stages == "2" ~ "Two Stages"
        ),
        levels = c("Two Stages", "Four Stages")
      )
  ) %>%
  ungroup() %>%
  group_by(N_Stages, Sim_ID, Correction) %>%
  mutate(
    CumSigAtStage = value * 100,
    SigAtStage = CumSigAtStage - lag(CumSigAtStage, default = 0)
  )

# Descriptive statistics:
descriptive_outcomes <- outcomes_long %>%
  group_by(N_Stages, `Correction`, Outcome) %>%
  summarise(CumSigAtStage = mean(CumSigAtStage)) %>%
  dplyr::select(N_Stages, Correction, Outcome, CumSigAtStage) %>%
  pivot_wider(names_from = c(Outcome), values_from = CumSigAtStage) %>%
  select(c(`Sig. at 25%`, `Sig. at 50%`, `Sig. at 75%`, `Sig. at 100%`))
descriptive_outcomes

# Power comparison to fixed N:
power_comparison <- outcomes_long %>%
  group_by(N_Stages, `Correction`, Peek, Outcome) %>%
  summarise(AchievedPower = mean(CumSigAtStage)) %>%
  filter(Outcome == "Sig. at 100%") %>%
  group_by(N_Stages) %>%
  mutate(
    `Power Relative to Fixed N` = AchievedPower / AchievedPower[Correction == "Fixed N"],
    PRIAD = glue("{N_Stages} {Correction}")
  ) %>%
  ungroup() %>% 
  filter(Correction != "Fixed N") %>%
  select(PRIAD, `Power Relative to Fixed N`)
power_comparison


# Plot:
outcomes_long %>%
  group_by(N_Stages, `Correction`, Peek, Outcome) %>%
  summarise(SigAtStage=mean(SigAtStage)) %>% 
  ggplot(aes(fill = Outcome, y = SigAtStage, x = `Correction`)) +
  geom_bar(
    stat = "identity", position =
      "stack"
  ) +
  facet_grid(N_Stages ~ .) +
  scale_fill_manual(
    values =
      rev(c(
        c("#06a8ff", "#a190c1", "#d07485", "#ec524a", "#444444")
      ))
  ) +
  ylab("Percentage of Studies") +
  xlab("") +
  theme_light(base_size = 13) +
  scale_y_continuous(breaks = seq(0, 100, 10), limits = c(0, 100), expand = c(0, 0)) +
  theme(panel.grid.major.x = element_blank(), panel.spacing = unit(1, "lines"))
ggsave(filename = "Figures/Figure5.png", scale = 1, height = 6.38, width = 10)


# Result 2: Expected Savings

savings_long <-
  simulated_results_all %>%
  mutate(Hypothesis=if_else(Hypothesis_Type == "Main Effect", "Main Effect", "Interaction")) %>% 
  group_by(Sim_ID, N_Stages) %>%
  # Only the studies that were significant with Fixed N.
  filter(pval_orig < .05) %>%
  # Compute the average N collected for each of the PRIAD
  summarise_at(c(
    "N",
    glue("Achieved_N_{CORRECTIONS}")
  ), sum, na.rm = TRUE) %>%
  # Divide by the N collected by the Fixed N
  mutate(across(
    all_of(c(
      glue("Achieved_N_{CORRECTIONS}")
    )),
    ~ (1 - . / N) * 100,
    .names = "Savings_{gsub('Achieved_N_', '', .col)}"
  ))  %>%
  # Pivoting the data in long form 
  pivot_longer(c(
    Savings_OF,
    Savings_Pocock
  )) %>%
  # Coding the properties of the PRIADs
  mutate(
    Correction = str_extract(name, "([^_]+)$"),
    Correction = factor(
      case_when(
        Correction == "OF" ~ "O'Brien-Fleming",
        Correction == "Pocock" ~ "Pocock"
      ),
      levels = c(
        "O'Brien-Fleming", "Pocock"
      )
    ),
    N_Stages =
      factor(
        case_when(
          N_Stages == "4" ~ "Four Stages",
          N_Stages == "2" ~ "Two Stages"
        ),
        levels = c("Two Stages", "Four Stages")
      ),
    `% Saved from Fixed N`=value
  )

# Descriptive statistics: N per study
study_stats %>% filter(is_sig_orig) %>% summarise(mean=mean(N), min=min(N), max=max(N), median=quantile(N, .5))

# Descriptive statistics: Savings comparison to Fixed N
descriptive_savings <- savings_long %>% 
  mutate(PRIAD = glue("{N_Stages} {Correction}")) %>% 
  group_by(PRIAD, N_Stages, Correction) %>%
  summarise(Mean = mean(`% Saved from Fixed N`), `25th Percentile`=quantile(`% Saved from Fixed N`, .25), `50th Percentile`=quantile(`% Saved from Fixed N`, .5),
            `75th Percentile`=quantile(`% Saved from Fixed N`, .75)) %>% ungroup()
descriptive_savings %>% select(N_Stages, Correction, Mean, `25th Percentile`, `50th Percentile`, `75th Percentile`)
