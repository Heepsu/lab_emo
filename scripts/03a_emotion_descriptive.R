data <- readRDS(here("data", "preprocessed", "data.rds"))

# --- PREPARE DATA FOR PLOTTING --- # 

# Calculate mean and standard error of the mean (SEM) for each Object.Name
mean_data <- data %>%
  group_by(Object.Name, Environment) %>%
  summarise(
    mean_response = mean(Response, na.rm = TRUE),
    std_err = se(Response),
    .groups = 'drop'
  )

mean_data_uni <- mean_data %>% filter(`Object.Name` %in% emo_uni)
mean_data_bi <- mean_data %>% filter(`Object.Name` %in% emo_bi)

# mean response for each video
video_means <- data %>%
  group_by(Object.Name, Environment, Choice) %>%
  summarize(mean_response = mean(Response, na.rm = TRUE), .groups = "drop")

video_means_uni <- video_means %>% filter(`Object.Name` %in% emo_uni)
video_means_bi <- video_means %>% filter(`Object.Name` %in% emo_bi)

create_boxplot <- function(df){
  
  boxplot <- ggplot(df, aes(x = Environment, y = mean_response, fill = Environment)) +
    geom_boxplot(
      width = 0.6,
      position = position_dodge(0.8),
      outlier.shape = NA,
      alpha = 0.5
    ) +
    geom_jitter(
      position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.8),
      color = "black", 
      shape = 21,      
      size = 2,
      alpha = 0.8
    ) +
    facet_wrap(~ Object.Name) +
    scale_y_continuous(limits = c(1, 9), breaks = 1:9) +
    scale_fill_brewer(palette = "Set2") +
    labs(x = "", y = "Mean Rating / Video", fill = "Environment") +
    theme_classic(base_size = 14, base_family = "sans") +
    theme(
      panel.border = element_rect(color = "black", fill = NA, linewidth = 0.7), 
      axis.line = element_blank(),
      panel.grid.major.y = element_line(color = "grey85", linewidth = 0.5, linetype = "dashed"),
      legend.position = "bottom",
      # strip.background = element_blank(),
      strip.background = element_rect(fill = NA, color = "black", linewidth = 0.7), # Box around facet titles
      #    strip.text = element_text(size = 12, face = "bold", margin = margin(t = 4, b = 4))
    )
  
  return(boxplot)
}

boxplot_uni <- create_boxplot(video_means_uni)
print(boxplot_uni)

boxplot_bi <- create_boxplot(video_means_bi)
print(boxplot_bi)

# --- # 

library(dplyr)
library(ggplot2)

env_colors <- c(
  "Urban"  = "#6C8EAD",
  "Nature" = "#66A66B"
)

# Group natpos/natneg -> Nature and citpos/citneg -> Urban, then compute mean response
video_means <- data %>%
  mutate(
    env_group = case_when(
      Environment %in% c("natpos", "natneg") ~ "Nature",
      Environment %in% c("citpos", "citneg") ~ "Urban",
      TRUE ~ as.character(Environment)
    ),
    env_group = factor(env_group, levels = c("Urban", "Nature"))
  ) %>%
  group_by(Object.Name, env_group, Choice) %>%
  summarize(mean_response = mean(Response, na.rm = TRUE), .groups = "drop")

video_means_uni <- video_means %>% filter(`Object.Name` %in% emo_uni)
video_means_bi  <- video_means %>% filter(`Object.Name` %in% emo_bi)

create_boxplot <- function(df) {
  ggplot(df, aes(x = env_group, y = mean_response, fill = env_group)) +
    geom_boxplot(
      width = 0.6,
      outlier.shape = NA,
      alpha = 0.5
    ) +
    geom_jitter(
      width = 0.15,
      color = "black",
      shape = 21,
      size = 2,
      alpha = 0.8
    ) +
    facet_wrap(~ Object.Name) +
    scale_y_continuous(limits = c(1, 9), breaks = 1:9) +
    scale_fill_manual(values = env_colors) +
    labs(x = "", y = "Mean Rating / Video", fill = "Environment") +
    theme_classic(base_size = 14, base_family = "sans") +
    theme(
      panel.border = element_rect(color = "black", fill = NA, linewidth = 0.7),
      axis.line = element_blank(),
      axis.text.x = element_blank(), # Optional: hides redundant x-axis labels if legend is at the bottom
      panel.grid.major.y = element_line(color = "grey85", linewidth = 0.5, linetype = "dashed"),
      legend.position = "bottom",
      strip.background = element_rect(fill = NA, color = "black", linewidth = 0.7)
    )
}

boxplot_uni <- create_boxplot(video_means_uni)
print(boxplot_uni)

boxplot_bi <- create_boxplot(video_means_bi)
print(boxplot_bi)

unique(video_means$Choice)

# --- PLOT EMOTION MEANS --- # 


calm_aroused_grouped <- data %>%
  filter(
    str_squish(str_to_lower(Object.Name)) %>%
      str_detect("calm.*arous|arous.*calm")
  ) %>%
  mutate(
    Env_Group = case_when(
      str_detect(Environment, regex("nat", ignore_case = TRUE)) ~ "Nature",
      str_detect(Environment, regex("cit", ignore_case = TRUE)) ~ "City",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Env_Group)) %>%
  mutate(Env_Group = factor(Env_Group, levels = c("Nature", "City"))) %>%
  group_by(Object.Name, Env_Group, Choice) %>%
  summarise(mean_response = mean(Response, na.rm = TRUE), .groups = "drop")

plot_calm_aroused_density <- ggplot(
  calm_aroused_grouped,
  aes(x = mean_response, fill = Env_Group, color = Env_Group)
) +
  geom_density(
    alpha = 0.45,
    linewidth = 0.9,
    adjust = 1
  ) +
  scale_x_continuous(limits = c(1, 9), breaks = 1:9) +
  scale_fill_brewer(palette = "Set2") +
  scale_color_brewer(palette = "Set2") +
  labs(
    x = "Mean Rating / Video",
    y = "Density",
    fill = "Environment",
    color = "Environment"
  ) +
  theme_classic(base_size = 14, base_family = "sans") +
  theme(
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.7),
    axis.line = element_blank(),
    panel.grid.major.y = element_line(color = "grey85", linewidth = 0.5, linetype = "dashed"),
    legend.position = "bottom",
    strip.background = element_rect(fill = NA, color = "black", linewidth = 0.7)
  )

print(plot_calm_aroused_density)


##################################
# VALENCE AND AROUSAL OF STIMULI #
##################################

plot_data <- data %>%
  filter(Object.Name %in% c("Unpleasant-Pleasant", "Aroused-Calm")) %>%
  group_by(Choice, Environment, Object.Name) %>%
  summarise(Mean_Rating = mean(Response, na.rm = TRUE), .groups = 'drop') %>%
  pivot_wider(names_from = Object.Name, values_from = Mean_Rating)

ggplot(plot_data, aes(x = `Unpleasant-Pleasant`, y = `Aroused-Calm`, color = Environment)) +
  # Add quadrant lines (the midpoint is 5)
  geom_vline(xintercept = 5, linetype = "dashed", color = "gray70") +
  geom_hline(yintercept = 5, linetype = "dashed", color = "gray70") +
  
  geom_point(size = 3.5, alpha = 0.8) +
  scale_color_brewer(palette = "Set2") +
  
  labs(
    title = "",
    subtitle = "",
    x = "Valence (Unpleasant ↔ Pleasant)",
    y = "Arousal (Aroused ↔ Calm)"
  ) +
  scale_x_continuous(limits = c(1, 9), breaks = 1:9) +
  scale_y_continuous(limits = c(1, 9), breaks = 1:9) +
  theme_classic() +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 14)
  )


# --- SAVE MEAN DATA --- #
saveRDS(mean_data, file = here("data", "preprocessed", "mean_emotion_data.rds"))
saveRDS(mean_data_uni, here("data", "preprocessed", "mean_emotion_uni.rds"))
saveRDS(mean_data_bi, here("data", "preprocessed", "mean_emotion_bi.rds"))
saveRDS(video_means, here("data", "preprocessed", "video_means.rds"))
saveRDS(video_means_uni, here("data", "preprocessed", "video_means_uni.rds"))
saveRDS(video_means_uni, here("data", "preprocessed", "video_means_bi.rds"))

rm(boxplot_bi, boxplot_uni, data, mean_data, mean_data_uni, mean_data_bi, plot_data, video_means, video_means_uni, video_means_bi)
