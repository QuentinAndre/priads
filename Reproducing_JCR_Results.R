library(MASS)
library(data.table)
library(tidyverse)
library(glue)
library(readxl)
library(haven)
library(tidymodels)
library(lme4)
library(rlang)
library(doFuture)
library(car)
library(doRNG)
library(parallel)
library(nlme)
library(lmerTest)
library(estimatr)
library(lmtest)
library(sandwich)

# Setting working directory
setwd(".~/JCR_Papers/")
# Reading the list of studies
studies_list <- read_excel("PaperList.xlsx", sheet = "Studies")

# Processing the list of candidate studies (i.e., studies for which there is data and a pre-reg)
candidate_studies <- studies_list %>%
  filter(
    (Data_Available == "Yes") &
    (PreReg_Available == "Yes") &
    (Confirmatory_Experiment == "Yes")
    ) %>%
  mutate(
    Data_Path = glue("{`Paper_ID`}\\\\{Data_Filename}"),
    Code_Path = glue("{`Paper_ID`}\\\\{Paper_ID}_{Study_ID}.R"),
    Data_Extension = str_split(Data_Filename, "\\.", simplify = T)[, 2]
  )

# Descriptive statistics on the number of studies for which we managed to 
# reproduce the results.

# Number of distinct papers
candidate_studies %>% distinct(Paper_ID) %>% count()

# Number of studies per paper
candidate_studies %>% group_by(Paper_ID) %>% summarise(n=n()) %>% ungroup() %>% summarise(min=min(n), max=max(n), mean=mean(n),
                                                                                          total=sum(n))

# Breakdown
candidate_studies %>% group_by(Could_Reproduce_Sig_Level) %>% count() 

# Type of hypothesis:
candidate_studies %>% group_by(Hypothesis_Type) %>% count()

# Valid studies: Studies for which we managed to reproduce the results
valid_studies <- candidate_studies %>% filter(Could_Reproduce_Sig_Level == "Yes")

# Function for chunking data
split_data <- function(data,
                       n_chunks = 2,
                       timestamp_colname = NA,
                       pid = NA) {
  # If the data doesn't have a timestamp, sort it in a random order
  if (is_na(timestamp_colname)) {
    data_shuffled <- data %>% sample_frac(1)
  } else {
    # Otherwise sort it by timestamp
    data_shuffled <- data %>% arrange(!!sym(timestamp_colname))
  }
  # If the data isn't in long form, create chunks by row
  if (is_na(pid)) {
    chunks <- data_shuffled %>%
      group_by((row_number() - 1) %/% (n() / n_chunks)) %>%
      nest() %>%
      pull()
  } else {
    # Otherwise create chunks by participant ID
    chunks <- data_shuffled %>%
      group_by(!!pid) %>% 
      mutate(uuiidchunk = (cur_group_id() - 1) %/% (n() / n_chunks)) %>% 
      ungroup() %>% 
      group_by(uuiidchunk) %>%
      nest() %>%
      pull()
  }
  
  # Generate and outputs the chunks
  data_chunks <- list()
  for (i in 1:(n_chunks - 1)) {
    data_chunks[[i]] <- bind_rows(chunks[1:i])
  }
  data_chunks
}

start_time <- Sys.time()

# Parallel loop to generate all the results of all the studies on all the chunks.
N_STAGES <- 4
registerDoFuture()
numCores <- detectCores()
plan(multisession, workers = numCores)
trials <- 1000 # Number of random simulations
registerDoRNG(20230811) # Seed: Date of the paper's R&R decision.

simulated_study_results <-
  foreach(
    s = 1:trials,
    .combine = rbind,
    .export = c("valid_studies"),
    .packages = c("MASS", "tidymodels", "lme4", "tidyverse", "readxl", "car", "data.table", 
                  "nlme", "sandwich", "lmtest", "estimatr", "pscl", "iatgen")
  ) %dopar% {
    for (i in 1:nrow(valid_studies)) {
      # Selecting the row corresponding to the study to reanalyze
      row <- valid_studies[i, ]
      
      # Reading the data in the appropriate format
      data_path <- row$Data_Path
      if ((row$Data_Extension == "xlsx") |
          (row$Data_Extension == "xls") | (row$Data_Extension == "xlsm")) {
        data <- read_excel(data_path, .name_repair = "unique_quiet")
      } else if (row$Data_Extension == "csv") {
        data <- read_csv(data_path, show_col_types = FALSE)
      } else if (row$Data_Extension == "sav") {
        data <- read_spss(data_path)
      }
      
      # Sourcing the code required to reproduce the analysis.
      source(row$Code_Path)
      
      # Number of observations in the data
      valid_studies[i, "N"] <- nrow(data)
      
      # Getting the original p-value
      valid_studies[i, "pval_orig"] <- get_p_value(data)
      
      # Chunking the data in stages
      data_chunks <-
        split_data(data,
                   n_chunks = N_STAGES,
                   timestamp_colname = row$Timestamp_Colname,
                   pid = row$Participant_ID
        )
      
      # Obtaining the p-value on each of the interim stages.
      for (c in 1:(N_STAGES-1)) {
        chunk <- data_chunks[[c]]
        valid_studies[i, glue("pval_chunk_{c}")] <- get_p_value(chunk)
      }
      
      # By definition, the p-value of the final stage is the original p-value.
      valid_studies[i, glue("pval_chunk_{N_STAGES}")] <- valid_studies[i, "pval_orig"]
    }
    
    # Storing the simulation ID
    valid_studies$Sim_ID <- s
    
    # Returning the simulation
    valid_studies
  }
end_time <- Sys.time()
print(end_time-start_time)
# Writing the list of simulations to a file.
simulated_study_results %>% write_csv("JCR_Results_Reproduced_N1000_20240409.csv")

