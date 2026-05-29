library(rpact)
library(tidyverse)
library(glue)
library(ggsci)
source("PRIApp/functions.R")

estimate_power_and_n <- function(design, maxN, range_es) {
  powerMeans_PRIAD <-
    getPowerMeans(design_PRIAD,
                  maxNumberOfSubjects = maxN,
                  alternative = range_es
    )
  expected_N_PRIAD <- powerMeans_PRIAD$expectedNumberOfSubjects
  expected_power_PRIAD <- powerMeans_PRIAD$overallReject
  data.frame(d = range_es, Power = expected_power_PRIAD, N = expected_N_PRIAD)
}

# Parameters of simulation
maxN <- 790
range_N <- seq(90, 800, 10)
# Range of effect sizes
range_es_raw <- seq(-.0025, .8025, .005)
range_es <- range_es_raw[-length(range_es_raw)] + diff(range_es_raw) / 2
# Probability of effect sizes for N(.4, , 0.102)
prob_es <- diff(pnorm(range_es_raw, .4, 0.1020427))
# Binding effect sizes and probability together into a dataframe
df_es <- data.frame(prob = prob_es, d = range_es)

# Power for Fixed N design on each possible effect size
df_fixed <-
  (
    data.frame(expand.grid(d=range_es, N=range_N)) %>% left_join(df_es) %>% mutate(
      Power =
        pwr.t.test(
          d = d,
          n = N / 2,
          alternative = "greater",
          sig.level = .025
        )$power
    ) %>% mutate(Weighted_N = N * prob, Weighted_Power = Power * prob)
  )

# Integrating over all effect sizes
df_fixed_avg <- df_fixed %>%
  group_by(N) %>%
  summarise(
    mean_Power = sum(Weighted_Power),
    .groups = "drop"
  ) %>%
  mutate(Design = "Fixed") %>%
  rename(
    mean_N =
      N
  )

# Power of 4-stage Pocock PRIAD
design_PRIAD <-
  getDesignGroupSequential(
    kMax = 4,
    typeOfDesign = "P",
    informationRates = c(.25, .5, .75, 1),
    sided = 1,
    alpha = .025
  )
df_PRIAD <-
  (
    estimate_power_and_n(design_PRIAD, maxN, range_es) %>% rename(
      Power_Pocock4 =
        Power, N_Pocock4 = N
    ) %>% left_join(df_es, by = join_by(d)))

# Power of 2-stage Pocock PRIAD
design_PRIAD <-
  getDesignGroupSequential(
    kMax = 2,
    typeOfDesign = "P",
    informationRates = c(.5, 1),
    sided = 1,
    alpha = .025
  )
df_PRIAD <-
  estimate_power_and_n(design_PRIAD, maxN, range_es) %>% rename(
    Power_Pocock2 =
      Power, N_Pocock2 = N
  ) %>% left_join(df_PRIAD)

# Power of 4-stage O'Brien-Fleming PRIAD
design_PRIAD <-
  getDesignGroupSequential(
    kMax = 4,
    typeOfDesign = "OF",
    informationRates = c(.25, .5, .75, 1),
    sided = 1,
    alpha = .025
  )
df_PRIAD <-
  estimate_power_and_n(design_PRIAD, maxN, range_es) %>% rename(
    Power_OF4 =
      Power, N_OF4 = N
  ) %>% left_join(df_PRIAD,
                  by =
                    join_by(d))

# Power of 2-stage O'Brien-Fleming PRIAD
design_PRIAD <-
  getDesignGroupSequential(
    kMax = 2,
    typeOfDesign = "OF",
    informationRates = c(.5, 1),
    sided = 1,
    alpha = .025
  )
df_PRIAD <-
  estimate_power_and_n(design_PRIAD, maxN, range_es) %>% rename(
    Power_OF2 =
      Power, N_OF2 = N
  )%>% left_join(df_PRIAD,
                 by =
                   join_by(d)
  )

# Pivoting the power of all these designs in long form
df_PRIAD_long <-
  df_PRIAD %>%
  pivot_longer(-c("d", "prob"),
               names_to = c(".value", "Design"),
               names_pattern = "(.+)_(.+$)"
  ) %>%
  mutate(
    Weighted_N = N * prob, Weighted_Power =
      Power * prob
  )

df_PRIAD_avg <- df_PRIAD_long %>%
  group_by(Design) %>%
  summarise(
    mean_N = sum(Weighted_N),
    mean_Power = sum(Weighted_Power),
    .groups = "drop"
  )


df_avg <- rbind(df_PRIAD_avg, df_fixed_avg) %>% mutate(Design=factor(case_match(
  Design,
  "OF2" ~ "2 Stages O'Brien-Fleming",
  "OF4" ~ "4 Stages O'Brien-Fleming",
  "Pocock2" ~ "2 Stages Pocock",
  "Pocock4" ~ "4 Stages Pocock",
  "Fixed" ~ "Fixed N"
), levels=c("2 Stages O'Brien-Fleming", "4 Stages O'Brien-Fleming", "2 Stages Pocock", "4 Stages Pocock", "Fixed N"))) %>% arrange(Design)

# Descriptive statistics: Observed Power and N of the different kinds of PRIADs,
# with comparison to a Fixed N with N = 300.

df_avg %>% filter(Design != "Fixed N" | mean_N == 300) 

# Plotting Figure 2:

min_power <- min(df_avg$mean_Power)
max_power <- max(df_avg$mean_Power)
min_N <- min(df_avg$mean_N)
max_N <- max(df_avg$mean_N)
range_x <- (max_N - min_N)
range_y <- (max_power - min_power)

power_n_comparisons <- (
  df_avg %>%
    ggplot(aes(x = mean_N, y = mean_Power, color = Design, linetype = Design, shape = Design)) +
    geom_line(data = . %>% filter(Design == "Fixed N"), linewidth=1) +
    geom_point(data = . %>% filter(Design != "Fixed N"), size = 3) +
    scale_color_manual(name = "", values=c("#999999", "#BC3C29FF", "#0072B5FF", "#E18727FF", "#20854EFF")) +
    scale_linetype_manual(name ="", values = c("solid", NA, NA, NA, NA)) +
    scale_shape_manual(name ="", values = c(NA, 15, 16, 17, 18)) +
    xlim(c(min_N - 10, max_N + 10)) +
    ylim(min_power, max_power) +
    annotate("text",
             x = min_N + range_x * .4 + 10, y = min_power + range_y * .6,
             size = 4, color = "darkred", label = "Worse Performance\nThan Fixed N"
    ) +
    annotate("text",
             x = min_N + range_x * .1 + 10, y = min_power + range_y * .85,
             size = 4, color = "darkgreen", label = "Better Performance\nThan Fixed N"
    ) +
    xlab("Avg. N Collected") +
    ylab("Avg. Power Achieved") +
    guides(color=guide_legend(nrow=3,byrow=TRUE),
           shape=guide_legend(nrow=3,byrow=TRUE),
           linetype=guide_legend(nrow=3,byrow=TRUE)) +
    theme_light(base_size = 13) +
    theme(
      legend.position = c(0.5, .15),
      legend.direction =
        "horizontal"
    ))
power_n_comparisons
ggsave(plot=power_n_comparisons, filename="Figures/Figure3.png", width=10, height=6.38, dpi=400)
