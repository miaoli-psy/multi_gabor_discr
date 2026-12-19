# Exp 4: within-trial dispersion of adjustment errors (Figure 3b)

library(tidyverse)
library(lme4)
library(emmeans)
library(gghalves)
library(patchwork) 


setwd("d:/OneDrive/projects/multi_gabor_discr/src/analysis/")

PAL        <- c(ladder = "#F28522", snake = "#674EA7")
ORI_LEVELS <- c(2, 4, 10)

# ---- helpers ----------------------------------------------------------------

# shortest signed angular difference, wrapped to [-90, 90)
angle_dist <- function(a, b) (a - b + 90) %% 180 - 90

theme_gabor <- function() {
  theme(
    axis.title.x     = element_text(colour = "black", size = 14, face = "bold"),
    axis.title.y     = element_text(colour = "black", size = 14, face = "bold"),
    axis.text.x      = element_text(size = 12, face = "bold"),
    axis.text.y      = element_text(size = 12, face = "bold"),
    panel.border     = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line        = element_line(colour = "grey"),
    legend.title     = element_blank(),
    legend.text      = element_text(size = 12, face = "bold"),
    legend.position  = "top",
    strip.text       = element_text(size = 12, face = "bold"),
    strip.background = element_blank(),
    panel.spacing    = unit(1.0, "lines")
  )
}

# ---- data -------------------------------------------------------------------

data_exp4 <- read_csv("../../data/gabor_adjst_ori_alldata.csv",
                      show_col_types = FALSE)

data <- data_exp4 %>%
  dplyr::select(participant, label, ori, abs_ori,
                inner_resp, midd_resp, outer_resp) %>%
  filter(label %in% c("setsize3_r_ladder", "setsize3_r_snake")) %>%
  drop_na(inner_resp, midd_resp, outer_resp) %>%
  mutate(
    arr = if_else(str_detect(label, "snake"), "snake", "ladder"),
    # identical final settings modulo 180 degrees; tolerance is numerical only
    identical_settings = abs(angle_dist(inner_resp, midd_resp)) < 1e-8 &
                         abs(angle_dist(inner_resp, outer_resp)) < 1e-8,
    s   = if_else(ori < 0, -1, 1),                 # fold CCW onto CW axis
    err_inner = angle_dist(s * inner_resp, abs_ori),
    err_mid   = angle_dist(s * midd_resp,  abs_ori),
    err_outer = angle_dist(s * outer_resp, abs_ori)
  ) %>%
  mutate(
    arr     = factor(arr, levels = c("ladder", "snake")),
    abs_ori = factor(abs_ori, levels = ORI_LEVELS)
  )


#within trial disperson

disp <- data %>%
  rowwise() %>%
  mutate(sd_err = sd(c(err_inner, err_mid, err_outer))) %>%
  ungroup() %>%
  mutate(
    var_err  = sd_err^2,              # for the robustness models
    rms_pair = sd_err * sqrt(2)       # RMS difference between two Gabors
  )


# lmm

m_full_ml <- lmer(sd_err ~ abs_ori * arr + (1 | participant),
                  data = disp, REML = FALSE)
m_red_ml  <- lmer(sd_err ~ abs_ori + arr + (1 | participant),
                  data = disp, REML = FALSE)

anova(m_red_ml, m_full_ml)


emm <- emmeans(m_full_ml, ~ arr | abs_ori)

contrast <- pairs(emm, adjust = "tukey")
contrast


# ---- sensitivity: exclude identical settings ---------------------------------
# Keep the original analysis above. Identical settings can reflect a uniform
# percept, so exclusion is a sensitivity check, not an invalid-response rule.
# Denominators are multi-Gabor trials with all three reports available.

identical_overall <- disp %>%
  summarise(n_trials = n(),
            n_identical = sum(identical_settings),
            pct_identical = 100 * mean(identical_settings))

identical_by_participant <- disp %>%
  group_by(participant, arr, abs_ori) %>%
  summarise(n_trials = n(),
            n_identical = sum(identical_settings),
            n_retained = sum(!identical_settings),
            pct_identical = 100 * mean(identical_settings),
            .groups = "drop")

identical_by_condition <- identical_by_participant %>%
  group_by(arr, abs_ori) %>%
  summarise(n_trials = sum(n_trials),
            n_identical = sum(n_identical),
            mean_participant_pct = mean(pct_identical),
            min_participant_pct = min(pct_identical),
            max_participant_pct = max(pct_identical),
            n_participants_retained = sum(n_retained > 0),
            pct_identical = 100 * n_identical / n_trials,
            .groups = "drop")

identical_overall
print(identical_by_condition, width = Inf)
print(identical_by_participant, n = Inf)

disp_no_identical <- disp %>% filter(!identical_settings)

# Same response, fixed effects, random effects and estimation as the original.
m_full_ml_no_identical <- lmer(
  sd_err ~ abs_ori * arr + (1 | participant),
  data = disp_no_identical, REML = FALSE)
m_red_ml_no_identical <- lmer(
  sd_err ~ abs_ori + arr + (1 | participant),
  data = disp_no_identical, REML = FALSE)

lrt_no_identical <- anova(m_red_ml_no_identical, m_full_ml_no_identical)
lrt_no_identical
summary(m_full_ml_no_identical)

emm_no_identical <- emmeans(m_full_ml_no_identical, ~ arr | abs_ori)
# As above, Tukey adjustment is within each orientation (one pair per group),
# not across the three orientations.
contrast_no_identical <- pairs(emm_no_identical, adjust = "tukey")
contrast_no_identical

dispersion_contrast_check <- bind_rows(
  as.data.frame(contrast) %>% mutate(analysis = "All trials"),
  as.data.frame(contrast_no_identical) %>%
    mutate(analysis = "Excluding identical settings")
)
print(as_tibble(dispersion_contrast_check), width = Inf)

dispersion_model_checks <- tibble(
  model = c("full", "reduced", "full_no_identical", "reduced_no_identical"),
  singular = c(isSingular(m_full_ml), isSingular(m_red_ml),
               isSingular(m_full_ml_no_identical), isSingular(m_red_ml_no_identical))
)
dispersion_model_checks
lapply(list(m_full_ml, m_red_ml, m_full_ml_no_identical,
            m_red_ml_no_identical), function(m) m@optinfo$conv$lme4$messages)

check_dir <- "../../results/pi_revision/experiment4_identical_settings"
dir.create(check_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(identical_overall, file.path(check_dir, "identical_overall.csv"))
write_csv(identical_by_participant,
          file.path(check_dir, "identical_by_participant.csv"))
write_csv(identical_by_condition,
          file.path(check_dir, "identical_by_condition.csv"))
write_csv(dispersion_contrast_check,
          file.path(check_dir, "dispersion_contrast_check.csv"))
write_csv(as.data.frame(lrt_no_identical) %>% rownames_to_column("model"),
          file.path(check_dir, "dispersion_lrt_no_identical.csv"))

#plot

disp_pp <- disp %>%
  group_by(participant, arr, abs_ori) %>%
  summarise(sd_err = mean(sd_err, na.rm = TRUE), .groups = "drop")

disp_grp <- disp_pp %>%
  group_by(arr, abs_ori) %>%
  summarise(m  = mean(sd_err, na.rm = TRUE),
            se = sd(sd_err, na.rm = TRUE) / sqrt(n()),
            .groups = "drop")

p_fig3b <- ggplot() +
  geom_line(data = disp_pp,
            aes(x = abs_ori, 
                y = sd_err,
                group = interaction(participant, arr), 
                colour = arr),
            alpha = 0.15, 
            linewidth = 0.4) +
  geom_line(data = disp_grp,
            aes(x = abs_ori, 
                y = m, 
                group = arr, 
                colour = arr),
            linewidth = 1.1) +
  geom_errorbar(data = disp_grp,
                aes(x = abs_ori, 
                    ymin = m - se, 
                    ymax = m + se,
                    colour = arr),
                width = 0.12, 
                linewidth = 0.8) +
  geom_point(data = disp_grp,
             aes(x = abs_ori,
                 y = m, 
                 colour = arr),
             size = 3) +
  scale_colour_manual(values = PAL,
                      labels = c("Ladder", "Snake")) +
  scale_x_discrete(labels = function(v) paste0(v, "\u00b0")) +
  
  labs(x = "Orientation",
       y = "Within-trial SD of\nadjustment errors (\u00b0)") +
  
  theme_gabor()

p_fig3b



plot_dispersion_paired <- function(disp_pp, disp_grp) {
  ggplot(disp_pp,
                         aes(x = arr, 
                             y = sd_err, 
                             fill = arr)) +
  geom_half_violin(side = "l",
                   alpha = 0.3, 
                   width = 1,
                   colour = "white",
                   trim = FALSE) +
  geom_line(aes(group = participant),
            colour = "grey", 
            linewidth = 0.4) +
  geom_point(aes(colour = arr), 
             size = 2.2, 
             alpha = 0.5) +
  geom_errorbar(data = disp_grp,
                aes(x = arr, 
                    ymin = m - se, 
                    ymax = m + se, 
                    colour = arr),
                width = 0.08, 
                linewidth = 0.8, 
                inherit.aes = FALSE) +
  geom_point(data = disp_grp, 
             aes(x = arr,
                 y = m, 
                 colour = arr),
             size = 5, 
             inherit.aes = FALSE) +
  facet_wrap(~ abs_ori,
             nrow = 1,
             labeller = labeller(abs_ori = function(v) paste0(v, "\u00b0"))) +
  
  scale_fill_manual(values = PAL) +
  
  scale_colour_manual(values = PAL) +
  
  scale_x_discrete(
    limits = c("snake", "ladder"),
    labels = c(snake = "Snake", ladder = "Ladder")
  ) +
  
  labs(x = NULL, y = "Within-trial SD of\nadjustment errors (\u00b0)") +
  
  theme_gabor() +
  
  theme(legend.position = "none")
}

p_fig3b_paired <- plot_dispersion_paired(disp_pp, disp_grp)

p_fig3b_paired

disp_pp_no_identical <- disp_no_identical %>%
  group_by(participant, arr, abs_ori) %>%
  summarise(sd_err = mean(sd_err), .groups = "drop")

disp_grp_no_identical <- disp_pp_no_identical %>%
  group_by(arr, abs_ori) %>%
  summarise(m = mean(sd_err), se = sd(sd_err) / sqrt(n()), .groups = "drop")

p_fig3b_no_identical <- plot_dispersion_paired(
  disp_pp_no_identical, disp_grp_no_identical)
p_fig3b_no_identical

# Optional separate sensitivity figure; the original Figure 3b is unchanged.
# ggsave(file.path(check_dir, "figure3b_no_identical.svg"),
#        p_fig3b_no_identical, device = grDevices::svg,
#        width = 7, height = 3.5, units = "in")

# ---- percentage of trials with the same reported orientation -----------------
# Give each participant equal weight, rather than pooling trials across people.
same_orientation_grp <- identical_by_participant %>%
  group_by(arr, abs_ori) %>%
  summarise(m = mean(pct_identical),
            se = sd(pct_identical) / sqrt(n()),
            .groups = "drop")

# Paired, two-sided t-tests of participant percentages at each orientation.
# Positive differences mean more same-orientation reports for Ladders.
same_orientation_paired <- identical_by_participant %>%
  dplyr::select(participant, abs_ori, arr, pct_identical) %>%
  pivot_wider(names_from = arr, values_from = pct_identical) %>%
  drop_na(ladder, snake)

same_orientation_tests <- same_orientation_paired %>%
  group_by(abs_ori) %>%
  group_modify(~ {
    tt <- t.test(.x$ladder, .x$snake, paired = TRUE)
    difference <- .x$ladder - .x$snake
    tibble(n_pairs = nrow(.x),
           contrast = "Ladder - Snake",
           mean_difference_pp = mean(difference),
           se_difference_pp = sd(difference) / sqrt(nrow(.x)),
           ci_low_pp = tt$conf.int[1],
           ci_high_pp = tt$conf.int[2],
           t = unname(tt$statistic),
           df = unname(tt$parameter),
           p = tt$p.value)
  }) %>%
  ungroup() %>%
  mutate(p_holm = p.adjust(p, method = "holm"),
         significance = case_when(
           p_holm < .001 ~ "***",
           p_holm < .01 ~ "**",
           p_holm < .05 ~ "*",
           TRUE ~ "ns"
         ))
# Differences and CIs are in percentage points; CIs are unadjusted 95% CIs.
# The plot annotations and reported p_holm use Holm correction over three tests.
print(same_orientation_tests, width = Inf)
write_csv(same_orientation_tests,
          file.path(check_dir, "same_reported_orientation_tests.csv"))

p_same_orientation <- ggplot(identical_by_participant,
                              aes(x = arr, y = pct_identical)) +
  geom_line(aes(group = participant),
            colour = "grey",
            linewidth = 0.4) +
  geom_point(aes(colour = arr),
             size = 2.2,
             alpha = 0.5) +
  geom_errorbar(data = same_orientation_grp,
                aes(x = arr, ymin = m - se, ymax = m + se, colour = arr),
                width = 0.08,
                linewidth = 0.8,
                inherit.aes = FALSE) +
  geom_point(data = same_orientation_grp,
             aes(x = arr, y = m, colour = arr),
             size = 5,
             inherit.aes = FALSE) +
  annotate("segment", x = 1, xend = 2, y = 94, yend = 94,
           linewidth = 0.4) +
  annotate("segment", x = c(1, 2), xend = c(1, 2),
           y = 92.5, yend = 94, linewidth = 0.4) +
  geom_text(data = same_orientation_tests,
            aes(x = 1.5, y = 98, label = significance),
            size = 5, fontface = "bold", inherit.aes = FALSE) +
  facet_wrap(~ abs_ori,
             nrow = 1,
             labeller = labeller(abs_ori = function(v) paste0(v, "\u00b0"))) +
  scale_colour_manual(values = PAL) +
  scale_x_discrete(
    limits = c("snake", "ladder"),
    labels = c(snake = "Snakes", ladder = "Ladders")
  ) +
  scale_y_continuous(breaks = seq(0, 100, 20)) +
  coord_cartesian(ylim = c(0, 100)) +
  labs(x = NULL, y = "Trials with the same\nreported orientation (%)") +
  theme_gabor() +
  theme(legend.position = "none")

p_same_orientation

ggsave(file.path(check_dir, "same_reported_orientation.svg"),
       p_same_orientation, device = grDevices::svg,
       width = 7, height = 3.5, units = "in", bg = "white")


#also run correlation_analysis.R

if (exists("p_fig3a")) {
fig3 <- p_fig3a/ p_fig3b_paired +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(size = 16, face = "bold"))

fig3
}

# ggsave("p_fig3.svg",fig3, width = 7, height = 7, units = "in")
