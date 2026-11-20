data <- readRDS(here("data", "preprocessed", "data.rds"))

# --- 1. Modified Function to Return Results ---
run_lmm_analysis <- function(data, emotion_scale_value) {
  
  data_filtered <- data %>% filter(Object.Name == emotion_scale_value)
  
  if (nrow(data_filtered) == 0) return(NULL)
  
  lmm_model <- lmer(
    Response ~ Environment + (1 | Choice) + (1 | Participant.Public.ID),
    data = data_filtered
  )
  
  # Get Pairwise Comparisons
  em_results <- emmeans(lmm_model, specs = pairwise ~ Environment)
  
  # Convert contrasts to a dataframe and add the Scale name
  pairwise_df <- as.data.frame(em_results$contrasts) %>%
    mutate(Scale = emotion_scale_value)
  
  # (Optional) Keep your text-saving logic here if you still want the .txt files
  output_dir <- "results/LMM"
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  
  filename_base <- gsub("[^[:alnum:]]", "_", emotion_scale_value)
  output_filepath <- paste0(output_dir, "/", filename_base, "_lmm_summary.txt")
  capture.output(summary(lmm_model), em_results, file = output_filepath)
  
  return(pairwise_df)
}

# --- 2. Run Analysis and Collect Data ---
scales_to_analyze <- c(
  'Calm-Aroused', 'Fear', 'Constricted-Spacious', 
  'Tense-Relaxed', 'Unpleasant-Pleasant', 'Joy', 
  'Leave-Stay', 'Anxiety', 'Liking', 'Excitement', 'Unsafe-Safe', 'Awe'
)

all_results_list <- list()

for (scale in scales_to_analyze) {
  message("Analyzing scale: ", scale)
  res <- run_lmm_analysis(data = data, emotion_scale_value = scale)
  if (!is.null(res)) {
    all_results_list[[scale]] <- res
  }
}

# Combine all scales into one master dataframe
final_plot_data <- bind_rows(all_results_list)

# --- 3. Forest Plotting (Applying your specific style) ---
plot_ready_data <- final_plot_data %>%
  mutate(
    conf.low = estimate - (1.96 * SE),
    conf.high = estimate + (1.96 * SE),
    contrast = gsub(" - ", " vs ", contrast)
  )

# Define clean facet names (edit as needed)
facet_names <- c(
  'Constricted Spacious' = "Constricted-Spacious",
  'Leave-Stay' = "Stay-Leave"
)

forest_plot <- ggplot(plot_ready_data, aes(x = estimate, y = contrast)) +
  # Reference line at 0
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  # Error bars
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), 
                 height = 0.3, color = "steelblue") +
  # Point estimates
  geom_point(size = 2, color = "darkblue") +
  # Faceting by Scale
  facet_wrap(~Scale, scales = "free_y", ncol = 3,
             labeller = labeller(Scale = as_labeller(facet_names, default = label_value))) +
  theme_bw() +
  labs(
    title = "",
    subtitle = "Estimates with 95% Confidence Intervals (Bonferroni Adjusted)",
    x = "Estimate (Mean Difference)",
    y = ""
  ) +
  theme(
    strip.text = element_text(face = "bold", size = 9),
    axis.text.y = element_text(size = 8),
    panel.spacing = unit(1, "lines")
  )

# Save the final result
ggsave("results/LMM/Master_Forest_Plot.pdf", plot = forest_plot, width = 14, height = 12)
print(forest_plot)

rm(data, final_plot_data, forest_plot, plot_ready_data, res, facet_names, scale, scales_to_analyze, all_results_list)

# --- # 

library(dplyr)
library(tidyr)
library(lme4)
library(emmeans)
library(ggplot2)
library(here)

data <- readRDS(here("data", "preprocessed", "data.rds"))

# Helper to build a per-participant (and per-choice/environment) Calm-Aroused covariate
build_calm_aroused_cov <- function(data) {
  # Adjust grouping keys if Calm-Aroused is measured once per Choice x Participant
  # across Environments, or once per Choice x Participant x Environment.
  # Using Choice, Participant.Public.ID, and Environment handles both safely when
  # each row corresponds to a trial/choice within an environment.
  data %>%
    filter(Object.Name == "Aroused-Calm") %>%
    group_by(Choice, Participant.Public.ID, Environment) %>%
    summarise(
      calm_aroused_cov = mean(Response, na.rm = TRUE),
      .groups = "drop"
    )
}

calm_aroused_df <- build_calm_aroused_cov(data)

# --- 1. Modified Function to Return Results ---
run_lmm_analysis <- function(data, calm_aroused_cov_df, emotion_scale_value) {
  if (emotion_scale_value == "Calm-Aroused") {
    return(NULL)
  }
  
  data_filtered <- data %>%
    filter(Object.Name == emotion_scale_value) %>%
    left_join(
      calm_aroused_cov_df,
      by = c("Choice", "Participant.Public.ID", "Environment")
    ) %>%
    filter(!is.na(Response), !is.na(calm_aroused_cov))
  
  if (nrow(data_filtered) == 0) return(NULL)
  
  lmm_model <- lmer(
    Response ~ Environment + calm_aroused_cov + (1 | Choice) + (1 | Participant.Public.ID),
    data = data_filtered
  )
  
  # Get Pairwise Comparisons adjusted for Calm-Aroused
  em_results <- emmeans(lmm_model, specs = pairwise ~ Environment)
  
  # Convert contrasts to a dataframe and add the Scale name
  pairwise_df <- as.data.frame(em_results$contrasts) %>%
    mutate(Scale = emotion_scale_value)
  
  output_dir <- "results/LMM"
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  
  filename_base <- gsub("[^[:alnum:]]", "_", emotion_scale_value)
  output_filepath <- paste0(output_dir, "/", filename_base, "_lmm_summary.txt")
  capture.output(summary(lmm_model), em_results, file = output_filepath)
  
  return(pairwise_df)
}

# --- 2. Run Analysis and Collect Data (Calm-Aroused excluded from outcomes) ---
scales_to_analyze <- c(
  "Fear", "Constricted-Spacious",
  "Tense-Relaxed", "Unpleasant-Pleasant", "Joy",
  "Leave-Stay", "Anxiety", "Liking", "Excitement", "Unsafe-Safe", "Awe"
)

all_results_list <- list()

for (scale in scales_to_analyze) {
  message("Analyzing scale: ", scale)
  res <- run_lmm_analysis(
    data = data,
    calm_aroused_cov_df = calm_aroused_df,
    emotion_scale_value = scale
  )
  if (!is.null(res)) {
    all_results_list[[scale]] <- res
  }
}

# Combine all scales into one master dataframe
final_plot_data <- bind_rows(all_results_list)

# --- 3. Forest Plotting ---
stopifnot(nrow(final_plot_data) > 0)

# Handle variations in emmeans contrast column naming across versions/settings
if (!"estimate" %in% names(final_plot_data)) {
  if ("diff" %in% names(final_plot_data)) {
    final_plot_data <- final_plot_data %>% rename(estimate = diff)
  } else if ("emmean" %in% names(final_plot_data)) {
    final_plot_data <- final_plot_data %>% rename(estimate = emmean)
  } else {
    stop(
      "Could not find 'estimate' column. Available columns: ",
      paste(names(final_plot_data), collapse = ", ")
    )
  }
}

plot_ready_data <- final_plot_data %>%
  mutate(
    conf.low = estimate - (1.96 * SE),
    conf.high = estimate + (1.96 * SE),
    contrast = gsub(" - ", " vs ", contrast)
  )

# --- 3. Forest Plotting ---
stopifnot(nrow(final_plot_data) > 0)

# Handle variations in emmeans contrast column naming across versions/settings
if (!"estimate" %in% names(final_plot_data)) {
  if ("diff" %in% names(final_plot_data)) {
    final_plot_data <- final_plot_data %>% rename(estimate = diff)
  } else if ("emmean" %in% names(final_plot_data)) {
    final_plot_data <- final_plot_data %>% rename(estimate = emmean)
  } else {
    stop(
      "Could not find 'estimate' column. Available columns: ",
      paste(names(final_plot_data), collapse = ", ")
    )
  }
}

plot_ready_data <- final_plot_data %>%
  mutate(
    conf.low = estimate - (1.96 * SE),
    conf.high = estimate + (1.96 * SE),
    contrast = gsub(" - ", " vs ", contrast)
  )

# --- #

library(dplyr)
library(lme4)
library(emmeans)
library(ggplot2)
library(here)

data <- readRDS(here("data", "preprocessed", "data.rds"))

# Helper to collapse Environment into only "Nature" and "Urban"
# Edit the matching strings below to match your exact Environment labels
collapse_environment <- function(env_vec) {
  env_chr <- as.character(env_vec)
  collapsed <- dplyr::case_when(
    grepl("nature|natural|forest|park|green|wood", env_chr, ignore.case = TRUE) ~ "Nature",
    grepl("urban|city|street|built|town|suburb", env_chr, ignore.case = TRUE) ~ "Urban",
    env_chr %in% c("Nature", "Urban") ~ env_chr,
    TRUE ~ NA_character_
  )
  factor(collapsed, levels = c("Nature", "Urban"))
}

data_clean <- data %>%
  mutate(
    Response = suppressWarnings(as.numeric(as.character(Response))),
    Environment = collapse_environment(Environment)
  ) %>%
  filter(!is.na(Environment), !is.na(Response))

# Build per-choice / per-participant / per-environment Calm-Aroused covariate
# (If Calm-Aroused is measured once per participant, group by Participant.Public.ID only
# and join on "Participant.Public.ID")
calm_aroused_df <- data_clean %>%
  filter(Object.Name == "Aroused-Calm") %>%
  group_by(Choice, Participant.Public.ID, Environment) %>%
  summarise(
    calm_aroused_cov = mean(Response, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(!is.na(calm_aroused_cov))

# --- 1. Fit Interaction LMM & Extract Simple Slopes for Arousal ---
run_arousal_slopes_analysis <- function(data, calm_aroused_cov_df, emotion_scale_value) {
  if (emotion_scale_value == "Aroused-Calm") {
    return(NULL)
  }
  
  data_filtered <- data %>%
    filter(Object.Name == emotion_scale_value) %>%
    inner_join(
      calm_aroused_cov_df,
      by = c("Choice", "Participant.Public.ID", "Environment")
    )
  
  if (nrow(data_filtered) == 0) {
    warning("No overlapping rows found for scale: ", emotion_scale_value)
    return(NULL)
  }
  
  lmm_model <- lmer(
    Response ~ Environment * calm_aroused_cov + (1 | Choice) + (1 | Participant.Public.ID),
    data = data_filtered,
    REML = TRUE
  )
  
  # Simple slopes of arousal (calm_aroused_cov) within Nature and Urban
  slopes_trends <- emtrends(lmm_model, ~ Environment, var = "calm_aroused_cov")
  slopes_contrasts <- pairs(slopes_trends)
  
  slopes_df <- as.data.frame(summary(slopes_trends))
  slopes_df[["Scale"]] <- as.character(emotion_scale_value)
  
  # Normalize slope column name across emmeans versions
  if (!"slope" %in% names(slopes_df)) {
    if ("calm_aroused_cov.trend" %in% names(slopes_df)) {
      slopes_df[["slope"]] <- slopes_df[["calm_aroused_cov.trend"]]
    } else if ("emmean" %in% names(slopes_df)) {
      slopes_df[["slope"]] <- slopes_df[["emmean"]]
    }
  }
  
  # Normalize SE column name
  if (!"SE" %in% names(slopes_df) && "std.error" %in% names(slopes_df)) {
    slopes_df[["SE"]] <- slopes_df[["std.error"]]
  }
  
  # Normalize confidence interval bounds
  if (!"asymp.LCL" %in% names(slopes_df)) {
    if ("lower.CL" %in% names(slopes_df)) {
      slopes_df[["asymp.LCL"]] <- slopes_df[["lower.CL"]]
    } else {
      slopes_df[["asymp.LCL"]] <- slopes_df[["slope"]] - (1.96 * slopes_df[["SE"]])
    }
  }
  
  if (!"asymp.UCL" %in% names(slopes_df)) {
    if ("upper.CL" %in% names(slopes_df)) {
      slopes_df[["asymp.UCL"]] <- slopes_df[["upper.CL"]]
    } else {
      slopes_df[["asymp.UCL"]] <- slopes_df[["slope"]] + (1.96 * slopes_df[["SE"]])
    }
  }
  
  output_dir <- "results/LMM"
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  
  filename_base <- gsub("[^[:alnum:]]", "_", emotion_scale_value)
  output_filepath <- paste0(output_dir, "/", filename_base, "_interaction_slopes.txt")
  capture.output(
    summary(lmm_model),
    anova(lmm_model),
    slopes_trends,
    slopes_contrasts,
    file = output_filepath
  )
  
  return(slopes_df)
}

# --- 2. Run Across All Outcome Scales (Calm-Aroused Excluded) ---
scales_to_analyze <- c(
  "Fear", "Constricted-Spacious",
  "Tense-Relaxed", "Unpleasant-Pleasant", "Joy",
  "Leave-Stay", "Anxiety", "Liking", "Excitement", "Unsafe-Safe", "Awe"
)

all_slopes_list <- list()

for (scale in scales_to_analyze) {
  message("Analyzing simple slopes for scale: ", scale)
  res <- run_arousal_slopes_analysis(
    data = data_clean,
    calm_aroused_cov_df = calm_aroused_df,
    emotion_scale_value = scale
  )
  if (!is.null(res)) {
    res[["Scale"]] <- as.character(scale)
    all_slopes_list[[scale]] <- res
  }
}

final_slopes_data <- bind_rows(all_slopes_list)
stopifnot(nrow(final_slopes_data) > 0, "Scale" %in% names(final_slopes_data))

# --- 3. Plot Simple Slopes of Arousal ---
facet_names <- c(
  "Constricted-Spacious" = "Constricted-Spacious",
  "Leave-Stay" = "Stay-Leave"
)

slopes_plot <- ggplot(
  final_slopes_data,
  aes(x = slope, y = Environment, color = Environment)
) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbarh(
    aes(xmin = asymp.LCL, xmax = asymp.UCL),
    height = 0.25,
    linewidth = 0.8
  ) +
  geom_point(size = 2.5) +
  facet_wrap(
    ~Scale,
    scales = "free_x",
    ncol = 3,
    labeller = labeller(Scale = as_labeller(facet_names, default = label_value))
  ) +
  scale_color_manual(values = c("Nature" = "#2E7D32", "Urban" = "#1565C0")) +
  theme_bw() +
  labs(
    title = "Simple Slopes of Arousal (Calm-Aroused) by Environment",
    subtitle = "Effect of a 1-unit change in Calm-Aroused on each outcome scale within Nature vs. Urban",
    x = "Simple Slope Estimate (with 95% CI)",
    y = "",
    color = "Environment"
  ) +
  theme(
    strip.text = element_text(face = "bold", size = 9),
    axis.text.y = element_text(size = 9),
    panel.spacing = unit(1, "lines"),
    legend.position = "top"
  )

ggsave("results/LMM/Simple_Slopes_Arousal.pdf", plot = slopes_plot, width = 14, height = 12)
print(slopes_plot)
