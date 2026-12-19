# analysis and plots code for multigabor exp3
# two tasks:uniformaty judgement and innermost gabor orientation task

library(tidyverse)
library(ggplot2)
library(ggthemes)
library(svglite)
library(ggpubr)
library(reshape2)


# set working path
getwd()
setwd("d:/OneDrive/projects/multi_gabor_discr/src/analysis/")

# read data
data_exp3_threshold <- readxl::read_excel("../../data/gbr_sc_threshold3.xlsx")
alldata_exp3 <- read_csv("../../data/gabor_2tasks_exp3_alldata.csv")

# ==========Plot================

# plot orientation task
grouping_vars <- c(
  "setsize",
  "gabor_type",
  "gabor_type2"
)

grouping_vars_by_sub <- c(
  "setsize",
  "gabor_type",
  "gabor_type2",
  "participant"
)

data_preprocessed <- data_exp3_threshold
colnames(data_preprocessed)


data_by_subject <- data_preprocessed %>%
  group_by_at(grouping_vars_by_sub) %>%
  summarise(
    intensity_mean = mean(intensity),
    intensity_std = sd(intensity),
    n = n() 
  ) %>%
  mutate(
    threshold_SEM = intensity_std / sqrt(n),
    threshold_CI = threshold_SEM * qt((1 - 0.05) / 2 + .5, n - 1)
  )


data_across_subject <- data_by_subject %>%
  group_by_at(grouping_vars) %>%
  summarise(
    threshold_mean = mean(intensity_mean),
    threshold_std = sd(intensity_mean),
    n = n() 
  ) %>%
  mutate(
    threshold_SEM = threshold_std / sqrt(n),
    threshold_CI = threshold_SEM * qt((1 - 0.05) / 2 + .5, n - 1)
  )


my_plot <-  ggplot() +
  
  geom_point(
    data = data_across_subject,
    aes(
      x = setsize,
      y = threshold_mean,
      group = gabor_type,
      color = gabor_type
    ),
    
    size = 2.5,
    position = position_dodge(0.5),
    stat = "identity",
    alpha = 0.6
  ) +
  
  # geom_point(
  #   data = data_by_subject,
  #   aes(
  #     x = setsize,
  #     y = threshold_mean,
  #     group = s_l,
  #     color = s_l,
  #     size = 0.5
  #   ),
  #   alpha = 0.05,
  #   position = position_dodge(0.5)
  # ) +
  
  stat_smooth(
    data = data_across_subject,
    aes(
      x = setsize,
      y = threshold_mean,
      group = gabor_type,
      color = gabor_type
    ),
    method = "lm",
    linewidth = 0.5,
    se = FALSE,
    alpha = 0.5,
    geom = "line"
  )+
  
  
  geom_errorbar(
    data = data_across_subject,
    aes(
      x = setsize,
      y = threshold_mean,
      ymin = threshold_mean - threshold_SEM,
      ymax = threshold_mean + threshold_SEM,
      group = gabor_type,
      color = gabor_type
    ),
    linewidth = 0.8,
    width = .00,
    alpha = 0.8,
    position = position_dodge(0.5)
  ) +
  
  
  labs(y = "Threshold (°)", x = "Set size") +
  
  
  scale_color_manual(
    labels = c("ladder", "snake"),
    values = c("#F28522", "#674EA7"), 
    name = "gabor type"
  ) +
  
  
  scale_y_continuous(limits = c(1, 5)) +
  
  scale_x_continuous(breaks = c(1, 2, 3, 5), 
                     labels = c("1", "2", "3", "5"), limits = c(0.5, 5.5))+
  
  theme(
    axis.title.x = element_text(color = "black", size = 14, face = "bold"),
    axis.title.y = element_text(color = "black", size = 14, face = "bold"),
    panel.border = element_blank(),
    # remove panel grid lines
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    # remove panel background
    panel.background = element_blank(),
    # add axis line
    axis.line = element_line(colour = "grey"),
    # x,y axis tick labels
    axis.text.x = element_text(size = 12, face = "bold"),
    axis.text.y = element_text(size = 12, face = "bold"),
    # legend size
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 12),
    legend.key.size = unit(1, 'cm'),
    # facet wrap title
    strip.text.x = element_text(size = 12, face = "bold")
  ) 


my_plot

# ggsave(file = "exp3.svg", plot = my_plot,  width = 5, height = 4.6, units = "in")

# plot uniformity judgment

# exclude set size 1: uniformity judgments require multiple Gabors
data_exp3_uniformity <- alldata_exp3


# 1) Keep uniformity task rows
data_exp3_uniformity <- data_exp3_uniformity %>%
  filter(gabor_type2 %in% c("snake", "ladder")) %>%      # removes setsize 1 conditions in your file
  filter(ans_same %in% c("w", "x")) %>%
  mutate(
    participant = factor(participant),
    gabor_type = factor(gabor_type, levels = c("ladder", "snake")),
    gabor_type2 = factor(gabor_type2, levels = c("ladder", "snake")),
    setsize = as.numeric(setsize),
    resp_no = as.integer(ans_same == "x")
  )

# use every valid uniformity response, regardless of orientation correctness
# x = non-uniform (1); w = uniform (0)
# unchanged staircase intensity does not identify an incorrect response


# empirical percentage of non-uniform responses per participant
res_by_pp <- data_exp3_uniformity %>%
  group_by(participant, setsize, gabor_type) %>%
  summarise(
    total_n = n(),
    no_n = sum(ans_same == "x"),
    perc_no = 100 * no_n / total_n,
    .groups = "drop"
  )

res_across_pp <- res_by_pp %>%
  group_by(setsize, gabor_type) %>%
  summarise(
    perc_no_mean = mean(perc_no, na.rm = TRUE),
    perc_no_sd   = sd(perc_no, na.rm = TRUE),
    n_pp         = n(),
    .groups = "drop"
  ) %>%
  mutate(perc_no_sem = perc_no_sd / sqrt(n_pp))


# Figure 2d: combine all orientation responses in one panel

# plot percentage no
plt_percent_no <- ggplot() +
  geom_point(
    data = res_across_pp,
    aes(
      x = setsize,
      y = perc_no_mean,
      group = gabor_type,
      color = gabor_type
    ),
    size = 2.5,
    position = position_dodge(0.15),
    stat = "identity",
    alpha = 0.8,
    show.legend = FALSE) +
  
  geom_errorbar(
    data = res_across_pp,
    aes(
      x = setsize,
      y = perc_no_mean,
      ymin = perc_no_mean - perc_no_sem,
      ymax = perc_no_mean + perc_no_sem,
      group = gabor_type,
      color = gabor_type
    ),
    
    linewidth = 0.8,
    width = .00,
    alpha = 0.8,
    position = position_dodge(0.15)
  ) +
  
  # descriptive linear fits to mean percentages, as in the other panels
  geom_smooth(
    data = res_across_pp,
    aes(
      x = setsize,
      y = perc_no_mean,
      group = gabor_type,
      color = gabor_type
    ),
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    linewidth = 0.5,
    alpha = 0.7
  )+

  
  labs(y = "Non-uniform responses (%)", x = "Set size") +
  
  scale_y_continuous(breaks = seq(0, 100, 20)) +
  coord_cartesian(ylim = c(0, 100)) +
  
  scale_x_continuous(breaks = c(2, 3, 5),
                     labels = c("2", "3", "5"), limits = c(1.5, 5.5))+
  
  
  scale_color_manual(
    labels = c("ladder", "snake"),
    values = c("#F28522", "#674EA7"), 
    name = "gabor type"
  ) +
  
  theme(
    axis.title.x = element_text(
      color = "black",
      size = 14,
      face = "bold"
    ),
    axis.title.y = element_text(
      color = "black",
      size = 14,
      face = "bold"
    ),
    panel.border = element_blank(),
    # remove panel grid lines
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    # remove panel background
    panel.background = element_blank(),
    # add axis line
    axis.line = element_line(colour = "grey"),
    # x,y axis tick labels
    axis.text.x = element_text(size = 12, face = "bold"),
    axis.text.y = element_text(size = 12, face = "bold"),
    # legend size
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10),
    # facet wrap title
    strip.text.x = element_text(size = 12, face = "bold"),
    panel.spacing = unit(1.0, "lines")
  )

plt_percent_no

# ggsave("exp3_uni.svg", plot = plt_percent_no, width = 5, height = 4.6, units = "in")

# combine Figure 2c and 2d, with the same typography as Experiment 1
theme_exp1 <- theme(
  text = element_text(family = "sans"),
  axis.title.x = element_text(color = "black", size = 16, face = "bold"),
  axis.title.y = element_text(color = "black", size = 16, face = "bold"),
  axis.text.x = element_text(size = 14, face = "bold"),
  axis.text.y = element_text(size = 14, face = "bold"),
  panel.border = element_blank(),
  panel.grid.major = element_blank(),
  panel.grid.minor = element_blank(),
  panel.background = element_blank(),
  axis.line = element_line(colour = "grey"),
  legend.title = element_text(size = 16, face = "bold"),
  legend.text = element_text(size = 14),
  legend.key.size = unit(1.2, "lines"),
  strip.text.x = element_text(size = 16, face = "bold"),
  plot.tag = element_text(size = 16, face = "bold"),
  plot.margin = margin(6, 8, 6, 6)
)

# use the same legend for both panels
legend_exp3 <- guides(
  color = guide_legend(override.aes = list(alpha = 1, linewidth = 0.5)),
  size = "none"
)

plot_exp3_orientation <- my_plot +
  labs(y = "Threshold (\u00b0)") +
  theme_exp1 + legend_exp3 +
  facet_wrap(~ "Orientation", nrow = 1)

plot_exp3_uniformity <- plt_percent_no +
  theme_exp1 + guides(color = "none", size = "none") +
  facet_wrap(~ "Uniformity", nrow = 1)

plot_exp3_combined <- patchwork::wrap_plots(
  plot_exp3_orientation,
  plot_exp3_uniformity,
  nrow = 1,
  widths = c(1, 1),
  guides = "collect"
) +
  patchwork::plot_annotation(tag_levels = list(c("c", "d"))) &
  theme(legend.position = "right",
        plot.tag = element_text(size = 16, face = "bold", family = "sans"))

plot_exp3_combined

# same 8 x 4 inch canvas as the Experiment 1 export

ggsave("../../results/figures/experiment3_panels.svg",
       plot = plot_exp3_combined, device = grDevices::svg,
       width = 10, height = 4.6, units = "in", bg = "white")

# ===========model===============


# model orientation task

data_exp3_threshold <- readxl::read_excel("../../data/gbr_sc_threshold3.xlsx")

df_check_participants <- data_exp3_threshold %>% 
  group_by(participant, age, sex) %>% 
  tally()

# mean age == 20.83 years
mean(df_check_participants$age)

# variables
str(data_exp3_threshold)

table(data_exp3_threshold$setsize, data_exp3_threshold$gabor_type)

data_exp3_threshold$setsize <- as.numeric(data_exp3_threshold$setsize)

data_exp3_threshold$gabor_type <-as.factor(data_exp3_threshold$gabor_type)

# contrast coding
# contrasts(data_exp3_threshold$gabor_type) <- matrix(c(-0.5, 0.5), ncol = 1)

levels(data_exp3_threshold$gabor_type)

# check mean
tapply(data_exp3_threshold$intensity, data_exp3_threshold$gabor_type, mean)

model <- lme4::lmer(log(intensity) ~ setsize * gabor_type + (1+setsize|participant), data = data_exp3_threshold) # selected model
model2 <- lme4::lmer(log(intensity) ~  setsize + gabor_type + (1+setsize|participant), data = data_exp3_threshold)

table(data_exp3_threshold$setsize)

anova(model, model2)

summary(model)



# Exp3 orientation-discrimination task:
# Set Size slopes and direct slope comparison

emmeans::emm_options(lmer.df = "asymptotic")

# Estimate Set Size slope separately for Ladder and Snake
setsize_trends_exp3_orient <- emmeans::emtrends(
  model,
  ~ gabor_type,
  var = "setsize"
)

setsize_trends_exp3_orient

# Test each slope against zero
emmeans::test(
  setsize_trends_exp3_orient,
  null = 0,
  adjust = "holm"
)

# Direct comparison: Snake vs Ladder slope
emmeans::contrast(
  setsize_trends_exp3_orient,
  method = "pairwise",
  adjust = "holm"
)






sjPlot::tab_model(
  model,
  p.style = 'scientific_stars',
  show.se = T,
  show.stat = T,
  digits = 3
) 

emms3 <- emmeans::emmeans(
  model,
  list(pairwise ~ gabor_type),
  adjust = "tukey"
)

summary(emms3, infer = TRUE)


# # model predictions
# predictions <- merTools::predictInterval(
#   model,
#   newdata = data_exp3_threshold,
#   level = 0.95,  
#   n.sims = 1000, 
#   which = "full" # fixed effects
# )
# 
# data_exp3_threshold <- cbind(data_exp3_threshold, predictions)
# 
# 
# data_by_subject <- data_exp3_threshold %>%
#   group_by(participant,
#            setsize,
#            gabor_type) %>%
#   summarise(
#     trials.intensity.pre.mean = mean(fit),
#     ci_low = mean(lwr),
#     ci_high = mean(upr),
#     n = n()
#   )
# 
# 
# data_across_subject <- data_by_subject %>%
#   group_by(setsize,
#            gabor_type) %>%
#   summarise(
#     threshold.pre.mean = mean(trials.intensity.pre.mean),
#     threshold_pre.std = sd(trials.intensity.pre.mean),
#     n = n(),
#     ci_l = mean(ci_low),
#     ci_h = mean(ci_high)
#   ) %>%
#   mutate(
#     threshold_SEM = threshold_pre.std / sqrt(n),
#     threshold_CI = threshold_SEM * qt((1 - 0.05) / 2 + .5, n - 1)
#   )
# 
# 
# 
# 
# my_plot3 <-  ggplot() +
#   
#   geom_point(
#     data = data_across_subject,
#     aes(
#       x = as.numeric(setsize),
#       y = threshold.pre.mean,
#       group = gabor_type,
#       color = gabor_type,
#       size = 0.5
#     ),
#     
#     position = position_dodge(0.5),
#     stat = "identity",
#     alpha = 0.6
#   ) +
#   
#   # geom_point(
#   #   data = data_exc_ss1,
#   #   aes(
#   #     x = as.numeric(trials.setsize),
#   #     y = fit,
#   #     group = gabor_type,
#   #     color = gabor_type,
#   #     size = 0.4
#   #   ),
#   #   alpha = 0.1,
#   #   position = position_dodge(0.5)
#   # ) +
#   
#   geom_line(
#     data = data_across_subject,
#     aes(
#       x = as.numeric(setsize),
#       y = threshold.pre.mean,
#       group = gabor_type,
#       color = gabor_type,
#       size = 0.1)
#   )+
#   
#   # stat_smooth(
#   #   data = data_across_subject,
#   #   aes(
#   #     x = as.numeric(trials.setsize),
#   #     y = threshold.pre.mean,
#   #     group = gabor_type,
#   #     color = gabor_type
#   #   ),
#   #   method = "lm",
#   #   size = 1.5,
#   #   se = FALSE,
#   #   alpha = 0.5,
#   #   geom = "line",
#   #   show.legend = FALSE
#   # )+
#   
#   geom_errorbar(
#     data = data_across_subject,
#     aes(
#       x = as.numeric(setsize),
#       y = threshold.pre.mean,
#       ymin = threshold.pre.mean - threshold_CI,
#       ymax = threshold.pre.mean + threshold_CI,
#       group = gabor_type,
#       color = gabor_type
#     ),
#     size  = 0.8,
#     width = .00,
#     alpha = 0.8,
#     position = position_dodge(0.5)
#   ) +
#   
#   labs(y = "Threshold predicted by LMM", x = "Set size") +
#   
#   
#   scale_color_manual(
#     labels = c("Ladder", "Snake"),
#     values = c("#F28522", "#674EA7"), #DDAA33
#     name = "gabor type"
#   ) +
#   
#   
#   scale_y_continuous(limits = c(1, 5)) +
#   
#   scale_x_continuous(breaks = c(1, 2, 3, 5),
#                      labels = c("1", "2", "3", "5"), limits = c(0.5, 5.5))+
#   
#   theme(
#     axis.title.x = element_text(color = "black", size = 14, face = "bold"),
#     axis.title.y = element_text(color = "black", size = 14, face = "bold"),
#     panel.border = element_blank(),
#     # remove panel grid lines
#     panel.grid.major = element_blank(),
#     panel.grid.minor = element_blank(),
#     # remove panel background
#     panel.background = element_blank(),
#     # add axis line
#     axis.line = element_line(colour = "grey"),
#     # x,y axis tick labels
#     axis.text.x = element_text(size = 12, face = "bold"),
#     axis.text.y = element_text(size = 12, face = "bold"),
#     # legend size
#     legend.title = element_text(size = 12, face = "bold"),
#     legend.text = element_text(size = 10),
#     # facet wrap title
#     strip.text.x = element_text(size = 12, face = "bold")
#   ) 
# 
# 
# my_plot3



# # get slopes, test against 0
# vcov_matrix <- vcov(model)
# fixed_effects <- lme4::fixef(model)
# 
# slope_RL <- fixed_effects["setsize"]
# se_RL <- sqrt(vcov_matrix["setsize", "setsize"])
# t_RL <- slope_RL / se_RL
# p_RL <- 2 * (1 - pnorm(abs(t_RL)))
# 
# 
# 
# slope_RS <- fixed_effects["setsize"] + fixed_effects["setsize:gabor_typesnake"]
# 
# se_RS <- sqrt(vcov_matrix["setsize", "setsize"] +
#                 vcov_matrix["setsize:gabor_typesnake",
#                             "setsize:gabor_typesnake"] +
#                 2 * vcov_matrix["setsize", "setsize:gabor_typesnake"])
# t_RS <- slope_RS / se_RS
# p_RS <- 2 * (1 - pnorm(abs(t_RS)))
# 
# 
# # adjust p
# 
# p_vals <- c(p_RS, p_RL)
# p_values_corrected <- p.adjust(p_vals, method = "holm")
# 
# 
# results <- data.frame(
#   Condition = c("RS", "RL"),
#   Slope = c(slope_RS, slope_RL),
#   SE = c(se_RS, se_RL),
#   t_value = c(t_RS, t_RL),
#   p_value = c(p_RS, p_RL),
#   adj_p = p_values_corrected
# )
# results



# model uniformity judgment task
# overall probability of a non-uniform response, pooling orientation outcomes
# binary response: 1 = non-uniform (x), 0 = uniform (w)
# do not log-transform the binary response; use the binomial logit link

str(data_exp3_uniformity)
table(data_exp3_uniformity$gabor_type2, data_exp3_uniformity$setsize)

# combine trials with identical fixed and random predictors into binomial counts
# this preserves the trial-level likelihood up to a parameter-independent constant
# and avoids fitting thousands of repeated design-matrix rows
data_uniformity_counts <- data_exp3_uniformity %>%
  group_by(participant, setsize, gabor_type2) %>%
  summarise(
    nonuniform_n = sum(resp_no == 1),
    uniform_n = sum(resp_no == 0),
    .groups = "drop"
  )

# full model: Set Size x Gabor Type
# participant-specific intercepts and slopes for both within-participant factors
# and their interaction; use the same random effects in the reduced model
model_glmm <- lme4::glmer(
  cbind(nonuniform_n, uniform_n) ~ setsize * gabor_type2 +
    (1 + setsize * gabor_type2 | participant),
  data = data_uniformity_counts,
  family = binomial(link = "logit"),
  control = lme4::glmerControl(optimizer = "bobyqa",
                              optCtrl = list(maxfun = 200000))
)

# reduced model: no fixed Set Size x Gabor Type interaction
model_glmm2 <- lme4::glmer(
  cbind(nonuniform_n, uniform_n) ~ setsize + gabor_type2 +
    (1 + setsize * gabor_type2 | participant),
  data = data_uniformity_counts,
  family = binomial(link = "logit"),
  control = lme4::glmerControl(optimizer = "bobyqa",
                              optCtrl = list(maxfun = 200000))
)

anova(model_glmm2, model_glmm, test = "Chisq")
summary(model_glmm)

# inspect convergence and singularity before interpreting results
lme4::isSingular(model_glmm)
lme4::isSingular(model_glmm2)
model_glmm@optinfo$conv$lme4$messages
model_glmm2@optinfo$conv$lme4$messages

# planned slopes from the full model, in log-odds per additional Gabor
setsize_trends_uniformity <- emmeans::emtrends(
  model_glmm,
  ~ gabor_type2,
  var = "setsize"
)

setsize_trends_uniformity

# Holm correction across the two slopes tested against zero
emmeans::test(
  setsize_trends_uniformity,
  null = 0,
  adjust = "holm"
)

# one planned slope comparison: Snake minus Ladder
slope_diff_arrangement <- emmeans::contrast(
  setsize_trends_uniformity,
  method = list("Snake - Ladder" = c(-1, 1)),
  adjust = "none"
)
summary(slope_diff_arrangement, infer = TRUE)

# estimated probabilities at each observed set size
# conditional on participant random effects equal to zero
emms_uniformity <- emmeans::emmeans(
  model_glmm,
  ~ gabor_type2 | setsize,
  at = list(setsize = c(2, 3, 5)),
  type = "response"
)
summary(emms_uniformity, infer = c(TRUE, FALSE))

# Correctness-specific analyses require recorded orientation responses.
# Do not reconstruct correctness from whether the next intensity decreases.


# ===========uniformity: adjust for presented tilt===============
# intensity is the presented tilt magnitude in degrees for each trial.
# This is an adjusted analysis alongside the unadjusted model above.
# Tilt is adaptive, so this is not a causal estimate of an instruction/grouping effect.

stopifnot(all(is.finite(data_exp3_uniformity$intensity)),
          all(data_exp3_uniformity$intensity >= 0))

# describe the presented tilts, rather than only the staircase thresholds
tilt_by_condition <- data_exp3_uniformity %>%
  group_by(gabor_type2, setsize) %>%
  summarise(
    n_trials = n(),
    mean_tilt_deg = mean(intensity),
    median_tilt_deg = median(intensity),
    min_tilt_deg = min(intensity),
    max_tilt_deg = max(intensity),
    .groups = "drop"
  )
tilt_by_condition

# center tilt at the grand mean across valid uniformity trials
# a one-unit change in tilt_c still means one degree
mean_tilt_deg <- mean(data_exp3_uniformity$intensity)
mean_tilt_deg

# preserve the exact tilt in the grouping: do not average tilt within a cell
# the previous 144-row counts no longer contain enough information for this model
data_uniformity_tilt_counts <- data_exp3_uniformity %>%
  mutate(tilt_c = intensity - mean_tilt_deg) %>%
  group_by(participant, setsize, gabor_type2, tilt_c) %>%
  summarise(
    nonuniform_n = sum(resp_no == 1),
    uniform_n = sum(resp_no == 0),
    .groups = "drop"
  )

# assume a common linear relationship between tilt and non-uniform log-odds
model_glmm_tilt <- lme4::glmer(
  cbind(nonuniform_n, uniform_n) ~ setsize * gabor_type2 + tilt_c +
    (1 + setsize * gabor_type2 | participant),
  data = data_uniformity_tilt_counts,
  family = binomial(link = "logit"),
  control = lme4::glmerControl(optimizer = "bobyqa",
                              optCtrl = list(maxfun = 200000))
)

# reduced model: retain tilt and omit only the fixed interaction
model_glmm_tilt_nointeraction <- lme4::glmer(
  cbind(nonuniform_n, uniform_n) ~ setsize + gabor_type2 + tilt_c +
    (1 + setsize * gabor_type2 | participant),
  data = data_uniformity_tilt_counts,
  family = binomial(link = "logit"),
  control = lme4::glmerControl(optimizer = "bobyqa",
                              optCtrl = list(maxfun = 200000))
)

# refit the unadjusted model to the SAME count table for the tilt LRT
# do not compare log likelihoods from different count aggregations
model_glmm_tilt_without_tilt <- lme4::glmer(
  cbind(nonuniform_n, uniform_n) ~ setsize * gabor_type2 +
    (1 + setsize * gabor_type2 | participant),
  data = data_uniformity_tilt_counts,
  family = binomial(link = "logit"),
  control = lme4::glmerControl(optimizer = "bobyqa",
                              optCtrl = list(maxfun = 200000))
)

# report Chisq, Df and Pr(>Chisq) for each comparison
# 1) Set Size x Arrangement after accounting for presented tilt
lrt_uniformity_interaction_tilt <- anova(
  model_glmm_tilt_nointeraction, model_glmm_tilt, test = "Chisq"
)
lrt_uniformity_interaction_tilt

# 2) contribution of presented tilt (separate question from the interaction)
lrt_uniformity_tilt <- anova(
  model_glmm_tilt_without_tilt, model_glmm_tilt, test = "Chisq"
)
lrt_uniformity_tilt
summary(model_glmm_tilt)

# inspect convergence and singularity before interpreting results
lme4::isSingular(model_glmm_tilt)
lme4::isSingular(model_glmm_tilt_nointeraction)
lme4::isSingular(model_glmm_tilt_without_tilt)
model_glmm_tilt@optinfo$conv$lme4$messages
model_glmm_tilt_nointeraction@optinfo$conv$lme4$messages
model_glmm_tilt_without_tilt@optinfo$conv$lme4$messages

# adjusted slopes at the common mean tilt (tilt_c = 0)
setsize_trends_uniformity_tilt <- emmeans::emtrends(
  model_glmm_tilt, ~ gabor_type2, var = "setsize",
  at = list(tilt_c = 0)
)
emmeans::test(setsize_trends_uniformity_tilt, null = 0, adjust = "holm")

slope_diff_arrangement_tilt <- emmeans::contrast(
  setsize_trends_uniformity_tilt,
  method = list("Snake - Ladder" = c(-1, 1)), adjust = "none"
)
summary(slope_diff_arrangement_tilt, infer = TRUE)

# compare Snake and Ladder response probabilities at each observed set size
# holding presented tilt at the same grand mean in both arrangements
emms_uniformity_tilt <- emmeans::emmeans(
  model_glmm_tilt, ~ gabor_type2 | setsize,
  at = list(setsize = c(2, 3, 5), tilt_c = 0), type = "response"
)
summary(emms_uniformity_tilt, infer = c(TRUE, FALSE))

arrangement_comparisons_tilt <- emmeans::contrast(
  emms_uniformity_tilt,
  method = list("Snake - Ladder" = c(-1, 1))
)
# report log-odds differences; Holm correction across the three set sizes
summary(arrangement_comparisons_tilt, by = NULL, type = "link",
        adjust = "holm", infer = c(FALSE, TRUE))
