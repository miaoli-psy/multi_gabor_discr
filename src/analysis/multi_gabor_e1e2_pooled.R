# pooled analysis for multigabor exp1 and exp2
# compare models with and without Experiment as an additive fixed effect
library(tidyverse)
library(lme4)

# set working path
getwd()
setwd("d:/OneDrive/projects/multi_gabor_discr/src/analysis/")

# read data
data_exp1 <- readxl::read_excel("../../data/gbr_sc_threshold1.xlsx")
data_exp2 <- readxl::read_excel("../../data/gbr_sc_threshold2.xlsx")

# add experiment labels
data_exp1$experiment <- "exp1"
data_exp2$experiment <- "exp2"

# combine experiments
data <- bind_rows(data_exp1, data_exp2)

colnames(data)
str(data)

# variables
data$experiment <- factor(data$experiment, levels = c("exp1", "exp2"))

data$full_condition2 <- factor(
  data$full_condition2,
  levels = c(
    "ladder_radial",
    "snake_radial",
    "ladder_tangential",
    "snake_tangential",
    "setsize1_h_s1",
    "setsize1_v_s1"
  )
)

# participants in exp1 and exp2 are different people
# use an experiment-specific participant ID
data$participant_original <- data$participant
data$participant <- interaction(data$experiment, data$participant_original,
                                drop = TRUE)

# for now, later as continuous
data$setsize <- as.factor(data$trials.setsize)

# remove set size 1
data_exc_ss1 <- data %>%
  filter(full_condition2 %in% c("ladder_radial", "snake_radial",
                               "ladder_tangential", "snake_tangential"))

# use the same input rows as the current multi_gabor_e1e2.R analysis
# the Excel files contain retained reversal values; no averaging is done here

# drop unused factor levels
data_exc_ss1$full_condition2 <- droplevels(data_exc_ss1$full_condition2)
data_exc_ss1$setsize <- droplevels(data_exc_ss1$setsize)
data_exc_ss1$participant <- droplevels(data_exc_ss1$participant)

# here set size as continuous
data_exc_ss1$setsize <- as.numeric(
  as.character(data_exc_ss1$setsize)
)

# dummy coding; Experiment 1 is the reference
contrasts(data_exc_ss1$full_condition2) <- contr.treatment(4)
contrasts(data_exc_ss1$experiment) <- contr.treatment(2)

# check data
table(data_exc_ss1$experiment, data_exc_ss1$setsize)
levels(data_exc_ss1$full_condition2)

data_exc_ss1 %>%
  group_by(experiment) %>%
  summarise(n_participants = n_distinct(participant),
            n_observations = n(), .groups = "drop")

# ===============Model===================

# retain Set Size x Arrangement in both models, as in multi_gabor_e1e2.R
# Experiment is additive only: no interactions involving Experiment
# the comparison below tests only the addition of Experiment (1 df)
# use ML for comparing the fixed effects

model <- lme4::lmer(
  log(trials.intensity) ~ setsize * full_condition2 + experiment +
    (1 + setsize | participant),
  data = data_exc_ss1,
  REML = FALSE,
  control = lme4::lmerControl(optimizer = "bobyqa",
                             optCtrl = list(maxfun = 200000))
)

model2 <- lme4::lmer(
  log(trials.intensity) ~ setsize * full_condition2 +
    (1 + setsize | participant),
  data = data_exc_ss1,
  REML = FALSE,
  control = lme4::lmerControl(optimizer = "bobyqa",
                             optCtrl = list(maxfun = 200000))
)

# likelihood-ratio test for Experiment
anova(model2, model)

# experiment2 coefficient: Experiment 2 minus Experiment 1 on the log scale
summary(model)
summary(model2)
