#######################
# CHOICE SUMMARY DATA #
#######################
data <- readRDS(here("data", "preprocessed", "data.rds"))

# 1. Simplify the data: One row per unique choice/trial
# This removes the extra rows created by the multiple emotion ratings
unique_choices <- data %>%
  select(Participant.Public.ID, videoset1, videoset2, Choice) %>%
  distinct() %>%
  mutate(
    v1_cat = case_when(
      str_detect(videoset1, "natpos") ~ "natpos",
      str_detect(videoset1, "natneg") ~ "natneg",
      str_detect(videoset1, "citpos") ~ "citpos",
      str_detect(videoset1, "citneg") ~ "citneg",
      TRUE ~ "other"
    ),
    v2_cat = case_when(
      str_detect(videoset2, "natpos") ~ "natpos",
      str_detect(videoset2, "natneg") ~ "natneg",
      str_detect(videoset2, "citpos") ~ "citpos",
      str_detect(videoset2, "citneg") ~ "citneg",
      TRUE ~ "other"
    ),
    picked_cat = case_when(
      str_detect(Choice, "natpos") ~ "natpos",
      str_detect(Choice, "natneg") ~ "natneg",
      str_detect(Choice, "citpos") ~ "citpos",
      str_detect(Choice, "citneg") ~ "citneg",
      TRUE ~ "other"
    ),
    # The category not picked is whichever one doesn't match the picked_cat
    not_picked_cat = if_else(picked_cat == v1_cat, v2_cat, v1_cat)
  )


head_to_head <- unique_choices %>%
  filter(picked_cat != "other", not_picked_cat != "other") %>%
  count(winner = picked_cat, loser = not_picked_cat, name = "wins") %>%
  # Name both pmin and pmax explicitly
  group_by(
    cat_a = pmin(winner, loser), 
    cat_b = pmax(winner, loser)
  ) %>%
  mutate(
    total_matchups = sum(wins),
    head_to_head_win_rate = (wins / total_matchups) * 100
  ) %>%
  ungroup() %>%
  select(-cat_a, -cat_b)

print(head_to_head)

ggplot(head_to_head, aes(x = loser, y = winner, fill = head_to_head_win_rate)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(
    aes(label = sprintf("%d wins\n(%.1f%%)", wins, head_to_head_win_rate)),
    color = "black",
    size = 3.5
  ) +
  scale_fill_gradient(
    low = "#e0f2fe", 
    high = "#0284c7", 
    name = "Win Rate (%)",
    limits = c(0, 100)
  ) +
  labs(
    title = "Head-to-Head Preference Matrix",
    subtitle = "Y-axis category beat X-axis category",
    x = "Losing Category (Not Picked)",
    y = "Winning Category (Picked)"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(size = 10, face = "bold"),
    plot.title = element_text(face = "bold")
  )


###

library(dplyr)
library(tidyr)
library(ggplot2)
library(forcats)

# Count how often each stimulus appeared as an option (in either videoset1 or videoset2)
appearances <- unique_choices %>%
  pivot_longer(
    cols = c(videoset1, videoset2),
    names_to = "slot",
    values_to = "stimulus"
  ) %>%
  count(stimulus, name = "n_shown")

# Count how often each stimulus was chosen
picks <- unique_choices %>%
  count(Choice, name = "n_picked") %>%
  rename(stimulus = Choice)

# Combine and calculate selection rate
stimulus_summary <- appearances %>%
  left_join(picks, by = "stimulus") %>%
  mutate(
    n_picked = replace_na(n_picked, 0L),
    pick_rate = n_picked / n_shown
  ) %>%
  arrange(desc(pick_rate))

expected_rate <- mean(stimulus_summary$pick_rate, na.rm = TRUE)

ggplot(stimulus_summary, aes(x = pick_rate, y = fct_reorder(stimulus, pick_rate))) +
  geom_vline(xintercept = expected_rate, linetype = "dashed", color = "gray40") +
  geom_segment(aes(x = 0, xend = pick_rate, yend = stimulus), color = "gray70") +
  geom_point(aes(size = n_shown), color = "#2B6CB0") +
  geom_text(
    aes(label = paste0(n_picked, "/", n_shown)),
    hjust = -0.2,
    size = 3,
    color = "gray25"
  ) +
  scale_x_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, max(stimulus_summary$pick_rate, na.rm = TRUE) * 1.18)
  ) +
  labs(
    title = "Selection Rate by Specific Stimulus",
    subtitle = "Labels show picked / shown counts; dashed line shows mean selection rate",
    x = "Selection Rate (% of appearances chosen)",
    y = "Stimulus (Choice)",
    size = "Times Shown"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank())

participant_reach <- unique_choices %>%
  group_by(stimulus = Choice) %>%
  summarise(
    n_picked = n(),
    n_participants = n_distinct(Participant.Public.ID),
    .groups = "drop"
  ) %>%
  arrange(desc(n_picked))

###

unique_choices %>%
  count(Participant.Public.ID, name = "n_trials") %>%
  count(n_trials, name = "n_participants")

### 

unique_choices %>%
  count(Participant.Public.ID, name = "n_trials") %>%
  summary()

###

subj_stim_rates <- unique_choices %>%
  pivot_longer(
    cols = c(videoset1, videoset2),
    names_to = "slot",
    values_to = "stimulus"
  ) %>%
  mutate(picked = as.integer(stimulus == Choice)) %>%
  group_by(Participant.Public.ID, stimulus) %>%
  summarise(
    n_shown = n(),
    n_picked = sum(picked, na.rm = TRUE),
    subj_rate = n_picked / n_shown,
    .groups = "drop"
  )

stimulus_summary <- subj_stim_rates %>%
  group_by(stimulus) %>%
  summarise(
    n_participants = n(),
    total_shown = sum(n_shown),
    total_picked = sum(n_picked),
    mean_subj_rate = mean(subj_rate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_subj_rate))
