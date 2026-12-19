library(tidyverse)
library(gghalves)
library(lme4)
library(emmeans)


setwd("d:/OneDrive/projects/multi_gabor_discr/src/analysis/")

PAL         <- c(ladder = "#F28522", snake = "#674EA7")
PAIR_LEVELS <- c("inner-middle", "middle-outer", "inner-outer")
ORI_LEVELS  <- c(2, 4, 10)


# helpers 

# shortest signed angular difference [-90, 90)
angle_dist <- function(a, b) (a - b + 90) %% 180 - 90


# cannot average correlation direction, so apply fisher transform
fisher_z <- function(r) atanh(pmin(pmax(r, -0.9999), 0.9999))
fisher_r <- function(z) tanh(z)

# cor() that returns NA instead of erroring on zero-variance input
safe_cor <- function(x, y, method) {
  ok <- complete.cases(x, y)
  if (sum(ok) < 3) return(NA_real_)
  if (sd(x[ok]) == 0 || sd(y[ok]) == 0) return(NA_real_)
  suppressWarnings(cor(x[ok], y[ok], method = method))
}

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

# data

data_exp4 <- read_csv("../../data/gabor_adjst_ori_alldata.csv")


data <- data_exp4 %>%
  dplyr::select(participant, label, ori, abs_ori,
                inner_resp, midd_resp, outer_resp) %>%
  filter(label %in% c("setsize3_r_ladder", "setsize3_r_snake")) %>%
  drop_na(inner_resp, midd_resp, outer_resp) %>%
  mutate(
    arr = if_else(str_detect(label, "snake"), "snake", "ladder"),
    # same whole-trial exclusion as dispersion_analysis.R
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


# participant-level correlations

compute_r_pp <- function(d, method = "pearson") {
  d %>%
    group_by(arr, abs_ori, participant) %>%
    summarise(
      n_trials       = n(),
      `inner-middle` = safe_cor(err_inner, err_mid,   method),
      `middle-outer` = safe_cor(err_mid,   err_outer, method),
      `inner-outer`  = safe_cor(err_inner, err_outer, method),
      .groups = "drop"
    ) %>%
    pivot_longer(all_of(PAIR_LEVELS), names_to = "pair", values_to = "r") %>%
    mutate(pair = factor(pair, levels = PAIR_LEVELS),
           z    = fisher_z(r))
}

summarise_r_pp <- function(r_pp) {
  r_pp %>%
    group_by(arr, abs_ori, pair) %>%
    summarise(
      n_pp   = sum(!is.na(z)),
      z_mean = mean(z, na.rm = TRUE),
      z_se   = sd(z, na.rm = TRUE) / sqrt(n_pp),
      .groups = "drop"
    ) %>%
    mutate(
      r_mean = fisher_r(z_mean),
      ci_lo  = fisher_r(z_mean - qt(.975, n_pp - 1) * z_se),
      ci_hi  = fisher_r(z_mean + qt(.975, n_pp - 1) * z_se)
    )
}

# r

r_pp<- compute_r_pp(data, "pearson")
r_pp
r_summary <- summarise_r_pp(r_pp)
r_summary

# r per arrangement * orientation.

r_report <- r_summary %>%
        group_by(arr, abs_ori) %>%
        summarise(r_min = round(min(r_mean), 2),
                  r_max = round(max(r_mean), 2), .groups = "drop")
r_report


# ladder vs. snake paired t

paired_test <- function(d) {
  w <- d %>%
    dplyr::select(participant, arr, z) %>%
    pivot_wider(names_from = arr, values_from = z) %>%
    filter(!is.na(ladder), !is.na(snake))
  if (nrow(w) < 3) return(tibble())
  tt <- t.test(w$ladder, w$snake, paired = TRUE)
  dd <- w$ladder - w$snake
  tibble(n = nrow(w),
         z_ladder = mean(w$ladder), z_snake = mean(w$snake),
         r_ladder = fisher_r(mean(w$ladder)), r_snake = fisher_r(mean(w$snake)),
         t = unname(tt$statistic), df = unname(tt$parameter),
         p = tt$p.value, dz = mean(dd) / sd(dd))
}

# by orientation x pair
tests_by_ori <- r_pp %>%
  group_by(abs_ori, pair) %>%
  group_modify(~ paired_test(.x)) %>%
  ungroup() %>%
  mutate(p_holm = p.adjust(p, method = "holm"))

#  collapsed across orientation (average z within participant first)
tests_collapsed <- r_pp %>%
  group_by(participant, arr, pair) %>%
  summarise(z = mean(z, na.rm = TRUE), .groups = "drop") %>%
  group_by(pair) %>%
  group_modify(~ paired_test(.x)) %>%
  ungroup() %>%
  mutate(p_holm = p.adjust(p, method = "holm"))


# per-participant r, paired across arrangements 

# ---- sensitivity: exclude trials with three identical final settings ---------
# Preserve the original correlations and use the same Fisher transform and
# Holm families: nine orientation x pair tests; three collapsed tests.
data_no_identical <- data %>% filter(!identical_settings)

r_pp_no_identical <- compute_r_pp(data_no_identical, "pearson")
# Retain empty cells for reporting; a missing/undefined correlation is not zero.
r_pp_no_identical <- r_pp %>%
  dplyr::select(participant, arr, abs_ori, pair) %>%
  left_join(r_pp_no_identical,
            by = c("participant", "arr", "abs_ori", "pair")) %>%
  mutate(n_trials = replace_na(n_trials, 0L))

r_summary_no_identical <- summarise_r_pp(r_pp_no_identical)
print(r_summary_no_identical, n = Inf)

tests_by_ori_no_identical <- r_pp_no_identical %>%
  group_by(abs_ori, pair) %>%
  group_modify(~ paired_test(.x)) %>%
  ungroup() %>%
  mutate(p_holm = p.adjust(p, method = "holm"))
tests_by_ori_no_identical

# Match the original available-orientation averaging rule; record how many
# orientations contribute so loss of cells is visible rather than hidden.
r_pp_collapsed_no_identical <- r_pp_no_identical %>%
  group_by(participant, arr, pair) %>%
  summarise(n_orientations = sum(is.finite(z)),
            z = mean(z, na.rm = TRUE), .groups = "drop") %>%
  mutate(r = fisher_r(z))

tests_collapsed_no_identical <- r_pp_collapsed_no_identical %>%
  group_by(pair) %>%
  group_modify(~ paired_test(.x)) %>%
  ungroup() %>%
  mutate(p_holm = p.adjust(p, method = "holm"))
tests_collapsed_no_identical

correlation_check_by_ori <- bind_rows(
  tests_by_ori %>% mutate(analysis = "All trials"),
  tests_by_ori_no_identical %>% mutate(analysis = "Excluding identical settings")
)
correlation_check_collapsed <- bind_rows(
  tests_collapsed %>% mutate(analysis = "All trials"),
  tests_collapsed_no_identical %>% mutate(analysis = "Excluding identical settings")
)
print(correlation_check_by_ori, n = Inf, width = Inf)
print(correlation_check_collapsed, n = Inf, width = Inf)

correlation_cells_unavailable <- r_pp_no_identical %>% filter(!is.finite(z))
correlation_cells_unavailable

check_dir <- "../../results/pi_revision/experiment4_identical_settings"
dir.create(check_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(r_pp_no_identical, file.path(check_dir, "correlations_pp_no_identical.csv"))
write_csv(r_summary_no_identical,
          file.path(check_dir, "correlations_summary_no_identical.csv"))
write_csv(r_pp_collapsed_no_identical,
          file.path(check_dir, "correlations_collapsed_pp_no_identical.csv"))
write_csv(correlation_check_by_ori,
          file.path(check_dir, "correlation_check_by_orientation.csv"))
write_csv(correlation_check_collapsed,
          file.path(check_dir, "correlation_check_collapsed.csv"))
write_csv(correlation_cells_unavailable,
          file.path(check_dir, "correlation_cells_unavailable.csv"))

# per-participant r, paired across arrangements

r_mean_pts <- r_pp %>%
  group_by(arr, abs_ori, pair) %>%
  summarise(n_pp = sum(is.finite(z)),
            z_mean = mean(z, na.rm = TRUE),
            z_se = sd(z, na.rm = TRUE) / sqrt(n_pp),
            .groups = "drop") %>%
  # Between-participant +/- 1 SEM on Fisher z, back-transformed to r.
  mutate(r = fisher_r(z_mean),
         r_lo = fisher_r(z_mean - z_se),
         r_hi = fisher_r(z_mean + z_se))

p_r_pp <- ggplot(r_pp, 
                 aes(x = arr, 
                     y = r, 
                     fill = arr)) +
  geom_hline(yintercept = 0, 
             colour = "grey80",
             linewidth = 0.4, 
             linetype = "dashed") +
  geom_half_violin(side = "l",
                   alpha = 0.3,
                   width = 1,
                   colour = "white", 
                   trim = FALSE) +
  geom_line(aes(group = participant),
            colour = "grey", 
            linewidth = 0.3) +
  geom_point(aes(colour = arr),
             size = 1.8, 
             alpha = 0.5) +
  geom_point(data = r_mean_pts, 
             aes(x = arr, 
                 y = r, 
                 colour = arr), 
             size = 4) +
  # Draw black error bars last so small SEMs remain visible over mean markers.
  geom_errorbar(data = r_mean_pts,
                aes(x = arr, ymin = r_lo, ymax = r_hi),
                colour = "black",
                width = 0.18,
                linewidth = 0.8,
                inherit.aes = FALSE) +
  facet_grid(pair ~ abs_ori,
             labeller = labeller(abs_ori = function(v) paste0(v, "\u00b0"))) +
  
  scale_fill_manual(values = PAL) +
  
  scale_colour_manual(values = PAL) +
  
  scale_x_discrete(
    # Supplementary plot: Snakes on the left, Ladders on the right.
    limits = c("snake", "ladder"),
    labels = c(snake = "Snakes", ladder = "Ladders")
  ) +
  
  coord_cartesian(ylim = c(-0.5, 1)) +
  
  labs(x = NULL, y = "Correlation of adjustment errors (r)") +
  
  theme_gabor() +
  
  theme(legend.position = "none")

p_r_pp


r_pp_collapsed <- r_pp %>%
  group_by(participant, arr, pair) %>%
  summarise(z = mean(z, na.rm = TRUE), .groups = "drop") %>%
  mutate(r = fisher_r(z))

r_mean_collapsed <- r_pp_collapsed %>%
  group_by(arr, pair) %>%
  summarise(n_pp = sum(is.finite(z)),
            z_mean = mean(z, na.rm = TRUE),
            z_se = sd(z, na.rm = TRUE) / sqrt(n_pp),
            .groups = "drop") %>%
  # Between-participant +/- 1 SEM on the Fisher z scale, back-transformed to r.
  # Average orientations within each participant before computing this SEM.
  mutate(r = fisher_r(z_mean),
         r_lo = fisher_r(z_mean - z_se),
         r_hi = fisher_r(z_mean + z_se))
r_mean_collapsed

p_fig3a <- ggplot(r_pp_collapsed, 
                  aes(x = arr, 
                      y = r, 
                      fill = arr)) +
  geom_hline(yintercept = 0,
             colour = "grey80",
             linewidth = 0.4, 
             linetype = "dashed") +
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
  geom_errorbar(data = r_mean_collapsed,
                aes(x = arr,
                    ymin = r_lo,
                    ymax = r_hi,
                    colour = arr),
                width = 0.08,
                linewidth = 0.8,
                inherit.aes = FALSE) +
  geom_point(data = r_mean_collapsed, 
             aes(x = arr, 
                 y = r, 
                 colour = arr),
             size = 5) +
  facet_wrap(~ pair, 
             nrow = 1) +
  scale_fill_manual(values = PAL) +
  
  scale_colour_manual(values = PAL) +
  
  scale_x_discrete(
    limits = c("snake", "ladder"),
    labels = c(snake = "Snake", ladder = "Ladder")
  ) +
  
  coord_cartesian(ylim = c(-0.1, 1)) +
  
  labs(x = NULL, y = "Correlation of adjustment errors (r)") +
  
  theme_gabor() +
  
  theme(legend.position = "none")

p_fig3a

# ggsave("p_r_pp.svg",p_r_pp, width = 7, height = 7, units = "in")

