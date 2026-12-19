# Exp 4: compulsory contour-integration model

library(tidyverse)
library(gghalves)
library(ggplot2)

setwd("d:/OneDrive/projects/multi_gabor_discr/src/analysis/")

PAL <- c(ladder = "#F28522", snake = "#674EA7")


FLIP_ORI_SIGN <- TRUE #TRUE --> clockwise positive
SGN <- if (FLIP_ORI_SIGN) -1 else 1


# helpers

# wrap to [-90, 90): orientation is 180-deg periodic
wrap_deg <- function(x) (x + 90) %% 180 - 90

report_vs0 <- function(x, name, p_adj = NA_real_) {
  x  <- x[!is.na(x)]
  tt <- t.test(x, mu = 0)
  cat(sprintf("%-20s mean=%+.3f  95%% CI [%+.3f, %+.3f]  t(%d)=%.2f  p=%.4f%s  dz=%.2f\n",
              name, mean(x), tt$conf.int[1], tt$conf.int[2],
              tt$parameter, tt$statistic, tt$p.value,
              if (is.na(p_adj)) "" else sprintf("  p_holm=%.4f", p_adj),
              mean(x) / sd(x)))
}

report_paired <- function(x_snake, x_ladder, name) {
  d  <- x_snake - x_ladder
  tt <- t.test(d)
  cat(sprintf("%-20s snake %+.3f  ladder %+.3f  |  diff %+.3f 95%% CI [%+.3f, %+.3f]  t(%d)=%.2f  p=%.4f  dz=%.2f\n",
              name, mean(x_snake, na.rm = TRUE), mean(x_ladder, na.rm = TRUE),
              mean(d, na.rm = TRUE), tt$conf.int[1], tt$conf.int[2],
              tt$parameter, tt$statistic, tt$p.value,
              mean(d, na.rm = TRUE) / sd(d, na.rm = TRUE)))
}

theme_gabor <- function() {
  theme(
    axis.title.x = element_text(color = "black", size = 14, face = "bold"),
    axis.title.y = element_text(color = "black", size = 14, face = "bold"),
    axis.text.x  = element_text(size = 14, face = "bold"),
    axis.text.y  = element_text(size = 14, face = "bold"),
    panel.border = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(colour = "grey"),
    legend.title = element_blank(),
    legend.text = element_text(size = 12, face = "bold"),
    panel.spacing = unit(1.0, "lines")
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

    ori        = SGN * ori,
    inner_resp = SGN * inner_resp,
    midd_resp  = SGN * midd_resp,
    outer_resp = SGN * outer_resp,

    s = sign(ori),

    # direction-aligned adjustment errors
    err_inner = wrap_deg(s * inner_resp - abs_ori),
    err_mid   = wrap_deg(s * midd_resp  - abs_ori),
    err_outer = wrap_deg(s * outer_resp - abs_ori),

    # middle-vs-ends contrast
    k = err_mid - 0.5 * (err_inner + err_outer)
  )



# contour-reversal slope b: k = intercept + b * abs_ori

fc_slope <- data %>%
  group_by(participant, arr) %>%
  group_modify(~{
    m <- lm(k ~ abs_ori, data = .x)
    tibble(slope     = coef(m)[["abs_ori"]],
           intercept = coef(m)[["(Intercept)"]])
  }) %>%
  ungroup()

fc_mean_k <- data %>%
  group_by(participant, arr) %>%
  summarise(mean_k = mean(k, na.rm = TRUE), .groups = "drop")

w_slope <- fc_slope %>%
  dplyr::select(participant, arr, slope) %>%
  pivot_wider(names_from = arr, values_from = slope)

w_mean_k <- fc_mean_k %>%
  pivot_wider(names_from = arr, values_from = mean_k)


# ---- results reported in ms
# Two-sided tests. Holm correction across Arrangements is applied separately
# to the two slope tests and the two mean-k tests. Paired comparisons are unadjusted.

# Collinearity predicts b = 0. This is the existing slope-against-zero test,
# presented explicitly against that prediction, with Holm correction over two tests.
# A non-significant result alone does not establish collinearity, which also
# predicts k = 0 at every presented orientation.
collinearity_slope_tests <- fc_slope %>%
  group_by(arr) %>%
  group_modify(~{
    tt <- t.test(.x$slope, mu = 0)
    tibble(null_slope = 0,
           mean_b = mean(.x$slope),
           ci_low = tt$conf.int[1],
           ci_high = tt$conf.int[2],
           t = unname(tt$statistic),
           df = unname(tt$parameter),
           p = tt$p.value,
           dz = mean(.x$slope) / sd(.x$slope))
  }) %>%
  ungroup() %>%
  mutate(p_holm = p.adjust(p, method = "holm"))
print(collinearity_slope_tests, width = Inf)

p_slope_adj <- collinearity_slope_tests$p_holm[
  match(c("snake", "ladder"), collinearity_slope_tests$arr)
]

# contour-reversal slope b
report_vs0(w_slope$snake,  "snake  b vs 0", p_slope_adj[1])
report_vs0(w_slope$ladder, "ladder b vs 0", p_slope_adj[2])
report_paired(w_slope$snake, w_slope$ladder, "b snake vs ladder")


p_mean_k_adj <- p.adjust(c(t.test(w_mean_k$snake,  mu = 0)$p.value,
                           t.test(w_mean_k$ladder, mu = 0)$p.value),
                         method = "holm")

# mean k
report_vs0(w_mean_k$snake,  "snake  mean k vs 0", p_mean_k_adj[1])
report_vs0(w_mean_k$ladder, "ladder mean k vs 0", p_mean_k_adj[2])
report_paired(w_mean_k$snake, w_mean_k$ladder, "mean k snake vs ladder")


# slope-based: b against b = -2

cat(
  sprintf(
    "b as %% of complete reversal    snake %.1f%%  ladder %.1f%%\n",
    100 * mean(w_slope$snake, na.rm = TRUE) / -2,
    100 * mean(w_slope$ladder, na.rm = TRUE) / -2
  )
)

#  mean k against the mean k a complete reversal would give,
full_rev_mean_k <- -2 * mean(data$abs_ori)

# mean k as %% of complete reversal
pct_snake  <- 100 * mean(w_mean_k$snake,  na.rm = TRUE) / full_rev_mean_k
pct_snake
pct_ladder <- 100 * mean(w_mean_k$ladder, na.rm = TRUE) / full_rev_mean_k
pct_ladder


# ---- predictions of the three configurations --------------------------------
# Orientations below are aligned with the direction of the presented tilt.
# For Snakes, zero relative to the reference also denotes the horizontal array
# axis. Ladders use a vertical reference; the same k contrast is a comparison.
# Complete collinearity gives k = 0 and b = 0. Equal errors at all locations
# also give k = 0, so these contrasts alone cannot establish collinearity.

configuration_predictions <- expand_grid(
  abs_ori = c(2, 4, 10),
  configuration = c("middle reversal", "end reversal", "complete collinearity")
) %>%
  mutate(
    report_inner = case_when(
      configuration == "middle reversal" ~ abs_ori,
      configuration == "end reversal" ~ -abs_ori,
      TRUE ~ 0
    ),
    report_mid = case_when(
      configuration == "middle reversal" ~ -abs_ori,
      configuration == "end reversal" ~ abs_ori,
      TRUE ~ 0
    ),
    report_outer = report_inner,
    error_inner = report_inner - abs_ori,
    error_mid = report_mid - abs_ori,
    error_outer = report_outer - abs_ori,
    k = error_mid - (error_inner + error_outer) / 2,
    b = case_when(
      configuration == "middle reversal" ~ -2,
      configuration == "end reversal" ~ 2,
      TRUE ~ 0
    )
  )
print(configuration_predictions, n = Inf, width = Inf)


# Fig 4d: folded contrast k against absolute presented orientation

k_pp <- data %>%
  group_by(participant, arr, abs_ori) %>%
  summarise(k = mean(k, na.rm = TRUE), .groups = "drop")

k_summary <- k_pp %>%
  group_by(arr, abs_ori) %>%
  summarise(
    m  = mean(k, na.rm = TRUE),
    se = sd(k, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  )

# the fitted model itself: group-mean slope and intercept per arrangement,
# so the line drawn here has slope b
fit_line <- fc_slope %>%
  group_by(arr) %>%
  summarise(
    b  = mean(slope, na.rm = TRUE),
    k0 = mean(intercept, na.rm = TRUE),
    .groups = "drop"
  )

# The three ideal configurations for Snakes:
#   middle-reversal configuration (theta, -theta, theta)  -> k = -2|theta|
#   end-reversal configuration    (-theta, theta, -theta) -> k = +2|theta|
#   complete collinearity         (0, 0, 0)              -> k = 0
# They reach -20 and +20 at |theta| = 10, far beyond the observed effect, so
# they run off the panel. That is deliberate: the panel is scaled to the data,
# and the two dashed lines show the direction and steepness each hypothesis
# predicts.


p_fig4d <- ggplot() +
  geom_hline(yintercept = 0,
             colour = "grey45",
             linewidth = 0.5) +
  annotate("text", x = 10, y = 0.2, hjust = 1, vjust = 0,
           label = "collinearity prediction: k = 0",
           size = 3.2, colour = "grey45") +
  geom_abline(
    slope = -2,
    intercept = 0,
    linetype = "dashed",
    colour = "grey30",
    linewidth = 0.5
  ) +
  geom_abline(
    slope =  2,
    intercept = 0,
    linetype = "dashed",
    colour = "grey30",
    linewidth = 0.5
  ) +
  annotate(
    "text",
    x = 1.35,
    y = -2.6,
    hjust = 0,
    vjust = 1,
    size = 3.6,
    colour = "grey30",
    fontface = "bold",
    label = "middle reversal"
  ) +
  annotate(
    "text",
    x = 1.35,
    y = 2.6,
    hjust = 0,
    vjust = 0,
    size = 3.6,
    colour = "grey30",
    fontface = "bold",
    label = "end reversal"
  ) +
  geom_line(
    data = k_pp,
    aes(
      abs_ori,
      k,
      group = interaction(participant, arr),
      colour = arr
    ),
    alpha = 0.15,
    linewidth = 0.4
  ) +
  geom_abline(data = fit_line,
              aes(
                slope = b,
                intercept = k0,
                colour = arr
              ),
              linewidth = 1.1) +
  geom_errorbar(
    data = k_summary,
    aes(
      x = abs_ori,
      ymin = m - se,
      ymax = m + se,
      colour = arr
    ),
    width = 0.0,
    linewidth = 0.2,
    position = position_dodge(width = 0.45)
  ) +
  geom_point(
    data = k_summary,
    aes(
      x = abs_ori,
      y = m,
      colour = arr
    ),
    size = 2.6,
    stroke = 0.9,
    alpha = 0.5,
    position = position_dodge(width = 0.45)
  ) +
  scale_colour_manual(
    values = PAL,
    breaks = c("snake", "ladder"),
    labels = c("Snakes", "Ladders")
  ) +
  scale_x_continuous(breaks = c(2, 4, 10)) +
  coord_cartesian(xlim = c(0.1, 10.1), ylim = c(-3, 3)) +
  labs(
    x = "Presented orientation magnitude |\u03b8| (\u00b0)",
    y = "Middle\u2013ends difference k (\u00b0)"
  ) +
  theme_gabor() +
  theme(legend.position = "top")

p_fig4d


#Fig4c: b for ladders and snakes

slope_across_pp <- fc_slope %>%
  group_by(arr) %>%
  summarise(avg_slope = mean(slope, na.rm = TRUE), .groups = "drop")

p_fig4c <- ggplot(fc_slope, aes(x = arr, y = slope, fill = arr)) +
  geom_hline(
    yintercept = 0,
    colour = "grey80",
    linewidth = 0.5,
    linetype = "dashed"
  ) +
  geom_half_violin(
    side = "l",
    alpha = 0.3,
    width = 1,
    color = "white",
    trim = FALSE
  ) +
  geom_line(aes(group = participant),
            color = "grey",
            linewidth = 0.4) +
  geom_point(aes(color = arr), size = 2.2, alpha = 0.5) +
  geom_point(
    data = slope_across_pp,
    aes(x = arr, y = avg_slope, color = arr),
    alpha = 0.8,
    size = 5
  ) +
  scale_fill_manual(values  = PAL) +
  scale_color_manual(values = PAL) +
  scale_x_discrete(
    limits = c("snake", "ladder"),
    labels = c(snake = "Snakes", ladder = "Ladders")
  ) +
  labs(x = NULL, y = "Contour-reversal slope b") +
  theme_gabor() +
  theme(legend.position = "none")

p_fig4c


# 4e: mean contrast k, per participant 


mean_k_across_pp <- fc_mean_k %>%
  group_by(arr) %>%
  summarise(avg = mean(mean_k, na.rm = TRUE), .groups = "drop")

p_fig4e <- ggplot(fc_mean_k, aes(x = arr, y = mean_k, fill = arr)) +
  geom_hline(
    yintercept = 0,
    colour = "grey80",
    linewidth = 0.5,
    linetype = "dashed"
  ) +
  geom_half_violin(
    side = "l",
    alpha = 0.3,
    width = 1,
    color = "white",
    trim = FALSE
  ) +
  geom_line(aes(group = participant),
            color = "grey",
            linewidth = 0.4) +
  geom_point(aes(color = arr), size = 2.2, alpha = 0.5) +
  geom_point(
    data = mean_k_across_pp,
    aes(x = arr, y = avg, color = arr),
    alpha = 0.8,
    size = 5
  ) +
  scale_fill_manual(values  = PAL) +
  scale_color_manual(values = PAL) +
  scale_x_discrete(
    limits = c("snake", "ladder"),
    labels = c(snake = "Snakes", ladder = "Ladders")
  ) +
  labs(x = NULL, y = "Mean middle\u2013ends difference (\u00b0)") +
  theme_gabor() +
  theme(legend.position = "none")

p_fig4e


# 
# ggsave("fig4d.svg", p_fig4d, width = 4.5, height = 4, units = "in")
# ggsave("fig4c.svg", p_fig4c, width = 3,   height = 4, units = "in")
# ggsave("fig4e.svg", p_fig4e, width = 3,   height = 4, units = "in")

