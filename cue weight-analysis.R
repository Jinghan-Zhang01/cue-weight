#packages=======================================================================
library(tidyverse)
library(readxl)
library(ggplot2)
library(lme4)
library(car)
library(emmeans)
library(dplyr)
library(Rmisc)
library(patchwork)

#Plotting Tone 2 and Tone 3=====================================================
keypoints <- data.frame(
  Tone = rep(c("Tone 2", "Tone 3"), each = 3),
  Time = c(0, 0.2087, 1.0,
           0, 0.6000, 1.0), 
  F0   = c(206.4, 188.9, 330.0, 
           127.0,  70.0, 200.0)
)
tp_points <- keypoints %>%
  group_by(Tone) %>%
  slice(2) %>%
  ungroup()
smooth_contour <- function(df, n_points = 200) {
  t_seq <- seq(0, 1, length.out = n_points)
  f0_seq <- numeric(n_points)
  for (i in seq_along(t_seq)) {
    t <- t_seq[i]
    if (t <= df$Time[2]) {
      ratio <- (t - df$Time[1]) / (df$Time[2] - df$Time[1])
      f0_seq[i] <- df$F0[1] + (df$F0[2] - df$F0[1]) * (1 - cos(pi * ratio)) / 2
    } else {
      ratio <- (t - df$Time[2]) / (df$Time[3] - df$Time[2])
      f0_seq[i] <- df$F0[2] + (df$F0[3] - df$F0[2]) * (1 - cos(pi * ratio)) / 2
    }
  }
  data.frame(Tone = df$Tone[1], Time = t_seq, F0 = f0_seq)
}
curve_data <- keypoints %>%
  split(.$Tone) %>%
  lapply(smooth_contour, n_points = 200) %>%
  bind_rows()
dot_data <- keypoints %>%
  split(.$Tone) %>%
  lapply(smooth_contour, n_points = 20) %>%
  bind_rows()
tone_colors <- c("Tone 2" = "#7CAE00", "Tone 3" = "#00BFC4")
p <- ggplot(curve_data, aes(x = Time, y = F0, color = Tone)) +
  geom_vline(data = tp_points, aes(xintercept = Time, color = Tone),
             linetype = "dashed", linewidth = 0.65, alpha = 0.85, show.legend = FALSE) +
  geom_line(linewidth = 1.05) +
  geom_point(data = dot_data, size = 1.6) +
  geom_point(data = tp_points, aes(x = Time, y = F0, color = Tone),
             shape = 21, fill = "white", size = 3.8, stroke = 1.4) +
  scale_color_manual(values = tone_colors) +
  scale_x_continuous(breaks = seq(0, 1, by = 0.2), limits = c(0, 1.02), expand = c(0.02, 0)) +
  scale_y_continuous(breaks = seq(50, 350, by = 50), limits = c(50, 350)) +
  labs(
    title = "Pitch Contours & Turning Points of Tone 2 and Tone 3",
    x = "Time",
    y = "Fundamental Frequency (Hz)",
    color = "Tone"
  ) +
  theme_bw(base_size = 10.5) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 11.5, margin = margin(b = 8)),
    axis.title = element_text(face = "bold", size = 10, color = "grey15"),
    axis.title.x = element_text(margin = margin(t = 6)),
    axis.title.y = element_text(margin = margin(r = 6)),
    axis.text = element_text(color = "grey25", size = 9),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey92", linewidth = 0.4),
    panel.border = element_rect(color = "grey45", linewidth = 0.6),
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 9.5, color = "grey15"),
    legend.text = element_text(size = 9, color = "grey25"),
    legend.key.size = unit(0.45, "cm"),
    legend.key.height = unit(0.65, "cm"),
    legend.spacing.y = unit(0.15, "cm"),
    plot.margin = margin(10, 12, 8, 10)
  )

print(p)
ggsave(
  filename = file.path(path.expand("~"), "Desktop", "Figure1_Tone2_Tone3_Contours.png"),
  plot = p,
  width = 6.8,
  height = 4,
  dpi = 300
)

#Method=========================================================================
pitch_df <- data.frame(
  p_idx   = 1:5,
  p_label = factor(c("2", "2a", "2b", "2c", "3"), levels = c("2", "2a", "2b", "2c", "3")),
  f_start = c(206.40, 186.55, 166.70, 146.85, 127.00),
  f_tp    = c(188.900, 159.175, 129.450, 99.725, 70.000),
  f_end   = c(330.0, 297.5, 265.0, 232.5, 200.0),
  p_col   = c("#1D4ED8", "#3B82F6", "#6B7280", "#EA580C", "#DC2626")
)
tp_labels_txt <- c("2", "2a", "2b", "2c", "3")
tp_times_num  <- c(0.2087, 0.3065, 0.4043, 0.5022, 0.6000)
tp_times_fmt  <- c("0.21", "0.3065", "0.4043", "0.5022", "0.60")
tp_facet_vec  <- sprintf("TP = %s (%s)", tp_labels_txt, tp_times_fmt)
tp_df <- data.frame(
  tp_idx   = 1:5,
  tp_label = factor(tp_labels_txt, levels = tp_labels_txt),
  tp_time  = tp_times_num,
  tp_facet = factor(tp_facet_vec, levels = rev(tp_facet_vec))
)
comb_25 <- expand.grid(p_idx = 1:5, tp_idx = 1:5) %>%
  left_join(pitch_df, by = "p_idx") %>%
  left_join(tp_df, by = "tp_idx") %>%
  mutate(
    p_facet = factor(paste0("the pitch set = ", p_label), levels = paste0("the pitch set = ", c("2", "2a", "2b", "2c", "3")))
  )
traj_25 <- do.call(rbind, lapply(seq_len(nrow(comb_25)), function(i) {
  r <- comb_25[i, ]
  data.frame(
    time     = c(0.0, r$tp_time, 1.0),
    f0       = c(r$f_start, r$f_tp, r$f_end),
    p_label  = r$p_label,
    p_facet  = r$p_facet,
    tp_facet = r$tp_facet,
    tp_time  = r$tp_time,
    f_tp     = r$f_tp
  )
}))
tp_pts_25 <- traj_25 %>% filter(abs(time - tp_time) < 1e-8)
p_b_top <- ggplot() +
  geom_line(data = traj_25, aes(x = time, y = f0, color = p_label), linewidth = 0.9) +
  geom_point(data = traj_25, aes(x = time, y = f0, color = p_label), size = 1.1) +
  geom_point(data = tp_pts_25, aes(x = tp_time, y = f_tp, color = p_label),
             size = 2.2, shape = 21, fill = "white", stroke = 1.05) +
  facet_grid(tp_facet ~ p_facet) +
  scale_color_manual(
    name = "the pitch set step",
    values = setNames(pitch_df$p_col, levels(pitch_df$p_label))
  ) +
  scale_x_continuous(breaks = c(0, 0.5, 1.0), labels = c("0", "0.5", "1")) +
  scale_y_continuous(breaks = c(100, 200, 300)) +
  coord_cartesian(ylim = c(55, 345)) +
  labs(
    title = "Orthogonal Continuum: All 25 the pitch set × TP Combinations & 5 Duration Variants",
    x = "Normalized Syllable Time",
    y = "F0 (Hz)"
  ) +
  theme_bw(base_size = 10) +
  theme(
    plot.title = element_text(face = "bold", size = 11.5, hjust = 0.5, margin = margin(b = 5)),
    plot.title.position = "plot",
    strip.text = element_text(face = "bold", size = 7.8),
    axis.title = element_text(face = "bold", size = 9.5),
    axis.text = element_text(size = 7.5),
    legend.position = "top",
    legend.text = element_text(size = 8.2),
    panel.grid.minor = element_blank(),
    plot.margin = margin(4, 6, 1, 6)
  )
dur_bar_df <- data.frame(
  dur_step = factor(c("0.2 s", "0.3 s", "0.4 s", "0.5 s", "0.6 s"),
                    levels = c("0.2 s", "0.3 s", "0.4 s", "0.5 s", "0.6 s")),
  dur_num  = c(0.2, 0.3, 0.4, 0.5, 0.6),
  fill_col = c("#FDE68A", "#FBBF24", "#F59E0B", "#D97706", "#92400E")
)
p_b_bottom <- ggplot(dur_bar_df, aes(x = dur_step, y = dur_num, fill = dur_step)) +
  geom_col(width = 0.52, color = "#78350F", linewidth = 0.5) +
  geom_label(aes(label = dur_step), vjust = -0.15, size = 2.8, fontface = "bold",
             color = "#78350F", fill = "#FFFBEB", label.padding = unit(0.14, "lines"),
             label.size = 0.25, show.legend = FALSE) +
  annotate("label", x = 6.35, y = 0.38, hjust = 0.5,
           label = "Every the pitch set × TP pair\nhas all 5 durations\n(25 × 5 = 125 stimuli)",
           size = 2.8, fontface = "bold", color = "#92400E",
           fill = "#FFFBEB", label.size = 0.35) +
  scale_fill_manual(values = setNames(dur_bar_df$fill_col, dur_bar_df$dur_step)) +
  scale_x_discrete(expand = expansion(add = c(0.55, 1.85))) +
  scale_y_continuous(limits = c(0, 0.78), breaks = c(0.2, 0.4, 0.6)) +
  labs(
    x = "Duration Dimension (5 variants for every stimulus)",
    y = "Duration (s)"
  ) +
  theme_bw(base_size = 10) +
  theme(
    axis.title = element_text(face = "bold", size = 9.5),
    axis.text = element_text(size = 8.5),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    plot.margin = margin(1, 6, 4, 6)
  )
p_b <- p_b_top / p_b_bottom + plot_layout(heights = c(3.2, 1.0))
print(p_b)

#Cue-weighting patterns in Mandarin Chinese Tone 2-3 categorical perception=====
#Data Extraction================================================================
setwd("/Users/zhangjinghan/Desktop/muqian/shengdiaoganzhi/yinpin/bi/母语者数据")
data <- read_xlsx("data_1_zhenghe.xlsx")
data$Tone2 <- ifelse(data$key_response.keys=="left",1,0)
#pitch-Duration=================================================================
data_clean1 <- subset(data, !is.na(Duration) & !is.na(pitch) & !is.na(Tone2))
toplot1 <- summarySE(data_clean1, groupvars = c("Duration", "pitch"), measurevar = "Tone2", na.rm = T)
p1 <- ggplot(toplot1, aes(x = pitch, y = Duration, fill = Tone2)) +
  geom_tile(color = "white") + 
  geom_text(aes(label = round(Tone2, 2)), size = 3, color = "white", fontface = "bold")+
  scale_fill_gradient(low = "lightblue", high = "black") +  
  labs(
    title = "(a) the pitch set-Duration (color according to Tone 2)",
    x = "the pitch set",
    y = "Duration",
    fill = "Tone 2"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
    axis.text.x = element_text(angle = 0, hjust = 1, vjust = 0.5)
  )
#TP-the pitch set===============================================================
data_clean2 <- subset(data, !is.na(TP) & !is.na(pitch) & !is.na(Tone2))
toplot2 <- summarySE(data_clean2, groupvars = c("pitch", "TP"), measurevar = "Tone2", na.rm = T)
p2 <- ggplot(toplot2, aes(x = TP, y = pitch, fill = Tone2)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Tone2, 2)), size = 3, color = "white", fontface = "bold")+
  scale_fill_gradient(low = "lightblue", high = "black") +  
  labs(
    title = "(b) TP-the pitch set (color according to Tone 2)",
    x = "TP",
    y = "the pitch set",
    fill = "Tone 2"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
    axis.text.x = element_text(angle = 0, hjust = 1, vjust = 0.5)
  )
#TP-Duration====================================================================
data_clean3 <- subset(data, !is.na(TP) & !is.na(Duration) & !is.na(Tone2))
toplot3 <- summarySE(data_clean3, groupvars = c("Duration", "TP"), measurevar = "Tone2", na.rm = T)
p3 <- ggplot(toplot3, aes(x = TP, y = Duration, fill = Tone2)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Tone2, 2)), size = 3, color = "white", fontface = "bold")+
  scale_fill_gradient(low = "lightblue", high = "black") +  
  labs(
    title = "(c) TP-Duration (color according to Tone 2)",
    x = "TP",
    y = "Duration",
    fill = "Tone 2"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
    axis.text.x = element_text(angle = 0, hjust = 1, vjust = 0.5)
  )
#Combine Three Plots============================================================
final_plot <- (p1 / p2 / p3) + 
  plot_annotation(
    theme = theme(
      plot.background = element_rect(color = "black", linewidth = 1.5, fill = NA)
    )
  )
print(final_plot)

#Glmer Modle====================================================================
options(contrasts = c("contr.sum", "contr.poly"))
data$Duration <- as.factor(data$Duration)
data$TP       <- as.factor(data$TP)
data$pitch    <- as.factor(data$pitch)
m1 <- glmer(Tone2~Duration*TP*pitch+(1|name),data = data,family = "binomial",control = glmerControl(
  optimizer = "bobyqa",
  optCtrl = list(maxfun = 1e5)
))
Anova(m1, type = "III")
emm_dur   <- emmeans(m1, ~ Duration, type = "link")
emm_tp    <- emmeans(m1, ~ TP,       type = "link")
emm_pitch <- emmeans(m1, ~ pitch,    type = "link")
span_dur   <- diff(range(as.data.frame(emm_dur)$emmean))
span_tp    <- diff(range(as.data.frame(emm_tp)$emmean))
span_pitch <- diff(range(as.data.frame(emm_pitch)$emmean))
global_cue_weights <- data.frame(
  Cue = c("Duration", "TP", "pitch"),
  LogOdds_Span = c(span_dur, span_tp, span_pitch)
) %>%
  mutate(
    Relative_Weight_Pct = (LogOdds_Span / sum(LogOdds_Span)) * 100
  ) %>%
  arrange(desc(Relative_Weight_Pct))
cat("\n=================== 【global cue weights】 ===================\n")
print(global_cue_weights)

#Tone2 Percentage===============================================================
t2_summary_table <- data %>%
  dplyr::group_by(pitch, TP, Duration) %>%
  dplyr::summarise(
    `T2 percentage` = round(mean(Tone2 == 1, na.rm = TRUE) * 100, 2),
    .groups = "drop"
  )
print(head(t2_summary_table))
write.csv(t2_summary_table, "Tone2_Percentage_Summary.csv", row.names = FALSE)

#Pairwise Cue Interaction Plots=================================================
data <- read_xlsx("data_1_zhenghe.xlsx")
data <- data %>%
  mutate(
    Tone2 = ifelse(key_response.keys == "left", 1, 0),
    Tone3 = 1 - Tone2,
    pitch    = factor(pitch, levels = c("2", "2a", "2b", "2c", "3")),
    TP       = factor(TP, levels = c("2", "2a", "2b", "2c", "3")),
    Duration = factor(Duration, levels = c("200", "300", "400", "500", "600"))
  ) %>%
  filter(!is.na(pitch), !is.na(TP), !is.na(Duration))
five_colors <- c(
  "1" = "#2b83ba", 
  "2" = "#abdda4", 
  "3" = "#fdae61", 
  "4" = "#7b3294", 
  "5" = "#d7191c"  
)
tp_colors  <- setNames(five_colors, c("2", "2a", "2b", "2c", "3"))
dur_colors <- setNames(five_colors, c("200", "300", "400", "500", "600"))
common_theme <- theme_bw(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", hjust = 0.5, size = 13),
    axis.title       = element_text(face = "bold", size = 11),
    axis.text        = element_text(size = 10),
    legend.position  = "bottom",
    legend.title     = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )
#the pitch set × TP=============================================================
sum_p1 <- data %>%
  group_by(pitch, TP) %>%
  dplyr::summarise(
    Mean_Tone2 = mean(Tone2, na.rm = TRUE),
    SE_Tone2   = sd(Tone2, na.rm = TRUE) / sqrt(sum(!is.na(Tone2))),
    .groups = "drop"
  )
p1 <- ggplot(sum_p1, aes(x = pitch, y = Mean_Tone2, color = TP, group = TP)) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "gray60", linewidth = 0.6) +
  geom_errorbar(aes(ymin = Mean_Tone2 - SE_Tone2, ymax = Mean_Tone2 + SE_Tone2),
                width = 0.12, position = position_dodge(0.15), alpha = 0.7) +
  geom_line(linewidth = 1.1, position = position_dodge(0.15)) +
  geom_point(size = 2.5, position = position_dodge(0.15)) +
  scale_color_manual(values = tp_colors, name = "TP") +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25), labels = scales::percent) +
  labs(
    title = "(a) Tone Identification: the pitch set × TP",
    x = "the pitch set continuum step (Tone 2 -> Tone 3)",
    y = "proportion of tone 2 responses"
  ) +
  common_theme
#the pitch set × Duration=======================================================
sum_p2 <- data %>%
  group_by(pitch, Duration) %>%
  dplyr::summarise(
    Mean_Tone2 = mean(Tone2, na.rm = TRUE),
    SE_Tone2   = sd(Tone2, na.rm = TRUE) / sqrt(sum(!is.na(Tone2))),
    .groups = "drop"
  )
p2 <- ggplot(sum_p2, aes(x = pitch, y = Mean_Tone2, color = Duration, group = Duration)) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "gray60", linewidth = 0.6) +
  geom_errorbar(aes(ymin = Mean_Tone2 - SE_Tone2, ymax = Mean_Tone2 + SE_Tone2),
                width = 0.12, position = position_dodge(0.15), alpha = 0.7) +
  geom_line(linewidth = 1.1, position = position_dodge(0.15)) +
  geom_point(size = 2.5, position = position_dodge(0.15)) +
  scale_color_manual(values = dur_colors, name = "Duration") +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25), labels = scales::percent) +
  labs(
    title = "(b) Tone Identification: the pitch set × Duration",
    x = "the pitch set continuum step (Tone 2 -> Tone 3)",
    y = "proportion of tone 2 responses"
  ) +
  common_theme
#TP × Duration==================================================================
sum_p3 <- data %>%
  group_by(TP, Duration) %>%
  dplyr::summarise(
    Mean_Tone2 = mean(Tone2, na.rm = TRUE),
    SE_Tone2   = sd(Tone2, na.rm = TRUE) / sqrt(sum(!is.na(Tone2))),
    .groups = "drop"
  )
p3 <- ggplot(sum_p3, aes(x = TP, y = Mean_Tone2, color = Duration, group = Duration)) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "gray60", linewidth = 0.6) +
  geom_errorbar(aes(ymin = Mean_Tone2 - SE_Tone2, ymax = Mean_Tone2 + SE_Tone2),
                width = 0.12, position = position_dodge(0.15), alpha = 0.7) +
  geom_line(linewidth = 1.1, position = position_dodge(0.15)) +
  geom_point(size = 2.5, position = position_dodge(0.15)) +
  scale_color_manual(values = dur_colors, name = "Duration") +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25), labels = scales::percent) +
  labs(
    title = "(c) Tone Identification: TP × Duration",
    x = "TP continuum step (Tone 2 -> Tone 3)",
    y = "proportion of tone 2 responses"
  ) +
  common_theme
#Combine Three Plots============================================================
final_plot <- (p1 / p2 / p3) + 
  plot_annotation(
    theme = theme(
      plot.background = element_rect(color = "black", linewidth = 1.5, fill = NA)
    )
  )
print(final_plot)

#perceptual percentage==========================================================
library(dplyr)
pitch_avg_tone2 <- sum_p1 %>%
  dplyr::group_by(pitch) %>%
  dplyr::summarise(
    Mean_Y_Value = mean(Mean_Tone2, na.rm = TRUE),
    Tone2_Percentage = sprintf("%.2f%%", Mean_Y_Value * 100),
    .groups = "drop"
  )
cat("\n=== 【Mean Tone 2 identification rates across Pitch x-axis levels】 ===\n")
print(as.data.frame(pitch_avg_tone2))

#Interrelationships=============================================================
tp_activation_by_pitch <- joint_tests(m1, by = "pitch")
print("===Test for statistically significant effects of TP at each Pitch level===")
print(tp_activation_by_pitch)
#Pitch Effects Across TP Levels=================================================
tp_activation_by_TP <- joint_tests(m1, by = "TP")
print("===Pitch Effects Across TP Levels===")
print(tp_activation_by_TP)
#Congruent vs. Opposite Effects of TP and Duration==============================
emm_prob <- emmeans(m1, ~ Duration | TP, type = "response")
df_prob <- as.data.frame(emm_prob) %>%
  mutate(
    Prob_str = sprintf("%.1f%%", prob * 100) 
  ) %>%
  select(TP, Duration, Prob_str)
prob_wide_table <- df_prob %>%
  pivot_wider(names_from = Duration, values_from = Prob_str)
print("===Congruent vs. Opposite Effects of TP and Duration===")
print(prob_wide_table)


