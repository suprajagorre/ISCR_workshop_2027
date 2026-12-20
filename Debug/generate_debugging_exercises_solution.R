# ==============================================================================
# generate_debug_solutions.R
# Creates 6 standalone solution scripts in ~/ISCR_SZIH/debugging_handson_exercises
# ==============================================================================

output_dir <- path.expand("~/debugging_handson_exercises")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

solutions <- list(
  
  # ----------------------------------------------------------------------------
  # Solution 1: build_baseline_plot
  # ----------------------------------------------------------------------------
  "debug_01_baseline_plot_sol.R" = r"---(
# ==============================================================================
# Solution 1: build_baseline_plot
# What was fixed:
#   1. PARAMCD changed from "DIAB" to "DIABP" (and output_name to "diabp").
#   2. output_dir expanded with path.expand() and created with dir.create()
#      if it does not exist.
#   3. Error bar formula aligned with subtitle: Mean ± SD (mean - sd, mean + sd)
#      instead of mean ± 2*sd.
#   4. Built output path cleanly using file.path() only when !is.null(output_name).
# ==============================================================================

library(pharmaverseadam)
library(dplyr)
library(ggplot2)

source("~/ISCR_workshop_2027/Debug/functions.R")

build_baseline_plot <- function(data, parameter, output_name = NULL,
                                width = 8, height = 6, dpi = 300) {
  
  rows <- select_baseline(data, code = parameter)
  
  output_dir <- path.expand("~/debugging_handson_exercises")
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  # n counts measured records. Mean and SD use the same observed AVALs.
  df <- rows %>%
    group_by(ARM, PARAM, PARAMCD) %>%
    summarise(
      n      = sum(!is.na(AVAL)),
      mean   = mean(AVAL, na.rm = TRUE),
      sd     = sd(AVAL, na.rm = TRUE),
      median = median(AVAL, na.rm = TRUE),
      min    = min(AVAL, na.rm = TRUE),
      max    = max(AVAL, na.rm = TRUE),
      .groups = "drop"
    )
  
  param_label <- unique(df$PARAM)
  
  p <- ggplot(df, aes(x = ARM, y = mean)) +
    geom_errorbar(
      aes(ymin = mean - sd, ymax = mean + sd),
      width = 0.2,
      color = "navy",
      linewidth = 0.8
    ) +
    geom_point(size = 3, color = "navy") +
    labs(
      title = paste("Baseline", param_label, "by Treatment Arm"),
      subtitle = "Error bars represent Mean ± SD",
      x = "Treatment Arm",
      y = paste("Mean", param_label)
    ) +
    theme_minimal()
  
  # Export the chart if an output name is provided
  if (!is.null(output_name)) {
    outputname <- file.path(output_dir, paste0(output_name, ".png"))
    ggsave(
      filename = outputname,
      plot     = p,
      width    = width,
      height   = height,
      dpi      = dpi,
      bg       = "white"
    )
    message("Saved chart to: ", outputname)
  }
  
  return(p)
}

# Exports the chart to the path you specify AND returns the plot object
chart_vs <- build_baseline_plot(
  data        = advs,
  parameter   = "DIABP",
  output_name = "diabp"
)
print(chart_vs)
)---",

# ----------------------------------------------------------------------------
# Solution 2: build_baseline_tableplot
# ----------------------------------------------------------------------------
"debug_02_baseline_tableplot_sol.R" = r"---(
# ==============================================================================
# Solution 2: build_baseline_tableplot
# What was fixed:
#   1. Defined `param_label` BEFORE using it inside gt() tab_header().
#   2. Passed `stats_df` (data frame) to ggplot() instead of `summary_table` (gt object).
#   3. Added missing `+` operator between ggplot() and geom_errorbar().
# ==============================================================================

rm(list = ls())
library(dplyr)
library(ggplot2)
library(pharmaverseadam)
library(gt)

source("~/ISCR_workshop_2027/Debug/functions.R")


build_baseline_tableplot <- function(data, parameter) {
  
  rows <- select_baseline(data, code = parameter)
  
  # 1. Compute numeric summary statistics (retaining ARM and PARAM for plotting)
  stats_df <- rows %>%
    group_by(ARM, PARAM, PARAMCD) %>%
    summarise(
      n      = sum(!is.na(AVAL)),
      mean   = mean(AVAL, na.rm = TRUE),
      sd     = sd(AVAL, na.rm = TRUE),
      median = median(AVAL, na.rm = TRUE),
      min    = min(AVAL, na.rm = TRUE),
      max    = max(AVAL, na.rm = TRUE),
      .groups = "drop"
    )
  
  # Define param_label BEFORE using it in gt() and ggplot()
  param_label <- unique(stats_df$PARAM)[1]
  
  # 2. Build gt summary table
  summary_table <- stats_df %>%
    transmute(
      `Treatment Arm`          = ARM,
      `Number of participants` = as.character(n),
      `Mean (SD)`              = sprintf("%.2f (%.2f)", mean, sd),
      Median                   = sprintf("%.2f", median),
      Range                    = sprintf("%.1f; %.2f", min, max)
    ) %>%
    gt() %>%
    tab_header(
      title    = paste("Baseline", param_label),
      subtitle = "Intention-to-Treat Population"
    )
  
  # 3. Build ggplot using stats_df (NOT summary_table) and include `+`
  plot <- ggplot(stats_df, aes(x = ARM, y = mean)) +
    geom_errorbar(
      aes(ymin = mean - sd, ymax = mean + sd),
      width = 0.2,
      color = "navy",
      linewidth = 0.8
    ) +
    geom_point(size = 3, color = "navy") +
    labs(
      title = paste("Baseline", param_label, "by Treatment Arm"),
      subtitle = "Error bars represent Mean ± SD",
      x = "Treatment Arm",
      y = paste("Mean", param_label)
    ) +
    theme_minimal()
  
  # 4. Return both outputs as a named list
  list(
    table = summary_table,
    plot  = plot
  )
}

# Run and inspect outputs
chart_vs <- build_baseline_tableplot(advs, "DIABP")
chart_vs$table
chart_vs$plot
)---",

# ----------------------------------------------------------------------------
# Solution 3: plot_top_events
# ----------------------------------------------------------------------------
"debug_03_plot_top_events_sol.R" = r"---(
# ==============================================================================
# Solution 3: plot_top_events
# What was fixed:
#   1. Removed the broken trailing pipe `%>%` before `top_events <-`.
#   2. Used filtered `df` instead of global `adae`.
#   3. Sorted counts descending (`sort = TRUE`) and used `top_n` instead of hardcoded 5.
#   4. Passed `top_events` (not `data`) to ggplot() and moved `y = total` inside aes().
# ==============================================================================

rm(list = ls())
library(dplyr)
library(ggplot2)
library(rtables)
library(pharmaverseadam)

source("~/ISCR_workshop_2027/Debug/functions.R")

plot_top_events <- function(data, top_n = 5) {
  
  df <- data %>%
    filter(SAFFL == "Y", !is.na(AEDECOD))
  
  top_events <- df %>%
    select(USUBJID, AEDECOD, AETERM) %>%
    count(AEDECOD, sort = TRUE, name = "total") %>%
    slice_head(n = top_n)
  
  # Plotting from top_events ----
  dodge <- position_dodge(width = 0.8)
  ggplot(top_events, aes(x = AEDECOD, y = total)) +
    geom_col(position = dodge, width = 0.72, fill = "#1b9e77") +
    geom_text(aes(label = total), position = dodge, hjust = -0.2, size = 3.5) +
    scale_x_discrete(limits = rev(as.character(top_events$AEDECOD))) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    coord_flip() +
    labs(
      title = paste("Top", nrow(top_events), "adverse events"),
      x = "Adverse event preferred term",
      y = "Number of events"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
}

plot_top_events(data = adae, top_n = 3)
)---",

# ----------------------------------------------------------------------------
# Solution 4: ct_summarise
# ----------------------------------------------------------------------------
"debug_04_ct_summarise_sol.R" = r"---(
# ==============================================================================
# Solution 4: ct_summarise
# What was fixed:
#   1. Changed `summary |>` to `summary_df |>` when building `stat_table_df`.
#   2. Fixed typo `ggpot(` -> `ggplot(`.
#   3. Passed `summary_df` (data frame) to ggplot() instead of `gt_tbl` (gt object).
# ==============================================================================

library(tidyr)
library(dplyr)
library(ggplot2)
library(gt)
library(rlang)
library(pharmaverseadam)

ct_summarise <- function(data,
                         ...,
                         filter_expr = TRUE,
                         value_col = AVAL,
                         visit_order_col = AVISITN,
                         plot = TRUE) {
  # Capture unquoted arguments
  group_quos <- enquos(...)
  value_quo  <- enquo(value_col)
  order_quo  <- enquo(visit_order_col)
  
  # Apply user-supplied filter expression if provided
  df_filtered <- data %>% filter({{ filter_expr }})
  
  endpoint <- df_filtered |>
    distinct(PARAM) |>
    pull(PARAM) |>
    paste(collapse = ", ")
  
  # Drop rows with missing analysis values or AVISIT
  df_filtered <- df_filtered |>
    filter(!is.na(!!value_quo), !is.na(AVISIT))
  
  # Order AVISIT as a factor using AVISITN (if the column exists in data)
  if (as_name(order_quo) %in% names(df_filtered)) {
    visit_levels <- df_filtered |>
      filter(!is.na(!!order_quo)) |>
      group_by(AVISIT) |>
      summarise(.order = min(!!order_quo, na.rm = TRUE), .groups = "drop") |>
      arrange(.order) |>
      pull(AVISIT)
    
    df_filtered <- df_filtered |>
      mutate(AVISIT = factor(AVISIT, levels = visit_levels))
  }
  
  # Group by any supplied columns (e.g., ARM, AVISIT)
  summary_df <- df_filtered |>
    group_by(!!!group_quos) |>
    summarise(
      n      = n(),
      mean   = mean(!!value_quo, na.rm = TRUE),
      sd     = sd(!!value_quo, na.rm = TRUE),
      se     = sd / sqrt(n),
      median = median(!!value_quo, na.rm = TRUE),
      min    = min(!!value_quo, na.rm = TRUE),
      max    = max(!!value_quo, na.rm = TRUE),
      lower  = mean - 2 * se,
      upper  = mean + 2 * se,
      .groups = "drop"
    ) |>
    arrange(AVISIT, ARM)
  
  # Format into clinical trial table layout (ARM in columns, stats in rows)
  stat_table_df <- summary_df |>
    mutate(
      `n`         = sprintf("%d", n),
      `Mean (SD)` = sprintf("%.2f (%.2f)", mean, sd),
      `SE`        = sprintf("%.2f", se),
      `Median`    = sprintf("%.2f", median),
      `Min, Max`  = sprintf("%.2f, %.2f", min, max)
    ) |>
    select(AVISIT, ARM, `n`, `Mean (SD)`, `Median`, `Min, Max`) |>
    pivot_longer(
      cols = c(`n`, `Mean (SD)`, `Median`, `Min, Max`),
      names_to = "Statistic",
      values_to = "Value"
    ) |>
    pivot_wider(
      names_from = ARM,
      values_from = Value
    ) |>
    arrange(AVISIT)
  
  # Create clinical trial style gt table
  gt_tbl <- stat_table_df |>
    gt(groupname_col = "AVISIT", rowname_col = "Statistic") |>
    tab_header(
      title = paste("Summary of", endpoint, "by Visit"),
      subtitle = paste("Analysis Variable:", as_name(value_quo))
    ) |>
    tab_stubhead(label = "Visit / Statistic") |>
    cols_align(align = "center", columns = -c(AVISIT, Statistic)) |>
    tab_options(
      table.font.size = px(12),
      row_group.font.weight = "bold",
      row_group.background.color = "#F4F6F9",
      column_labels.font.weight = "bold",
      data_row.padding = px(4)
    )
  
  if (!plot) {
    return(gt_tbl)
  }
  
  # Plot (Mean ± 2*SE by Visit)
  p <- ggplot(
    summary_df,
    aes(
      x = AVISIT,
      y = mean,
      color = ARM
    )
  ) +
    geom_point(position = position_dodge(width = 0.2), size = 2.5) +
    geom_errorbar(
      aes(ymin = lower, ymax = upper),
      position = position_dodge(width = 0.2),
      width = 0.2
    ) +
    labs(
      x = "VISIT",
      y = paste(endpoint)
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
  
  list(
    table = gt_tbl,
    plot = p
  )
}

res <- ct_summarise(advs, AVISIT, ARM, filter_expr = PARAMCD == "DIABP")
res$table
res$plot
)---",

# ----------------------------------------------------------------------------
# Solution 5: plot_top_events by arm
# ----------------------------------------------------------------------------
"debug_05_plot_top_events_by_arm_sol.R" = r"---(
# ==============================================================================
# Solution 5: plot_top_events by arm
# What was fixed:
#   1. Used `slice_head(n = top_n)` instead of hardcoded 5.
#   2. Completed `arm_events` counts grouped by `AEDECOD` and `ACTARM`.
#   3. Passed `arm_events` with `fill = ACTARM` to ggplot() instead of `top_events`.
#   4. Called `adae` (from pharmaverseadam) instead of `ex_adae`.
# ==============================================================================

rm(list = ls())
library(dplyr)
library(ggplot2)
library(pharmaverseadam)

source("~/ISCR_workshop_2027/Debug/functions.R")

plot_top_events <- function(data, top_n = 5) {
  
  adae_clean <- data %>%
    filter(SAFFL == "Y", !is.na(AEDECOD))
  
  top_events <- adae_clean %>%
    count(AEDECOD, sort = TRUE, name = "total") %>%
    slice_head(n = top_n)
  
  # Distribution of the top events by actual treatment arm
  arm_events <- adae_clean %>%
    filter(AEDECOD %in% top_events$AEDECOD) %>%
    count(AEDECOD, ACTARM, name = "events")
  
  dodge <- position_dodge(width = 0.8)
  
  ggplot(arm_events, aes(x = AEDECOD, y = events, fill = ACTARM)) +
    geom_col(position = dodge, width = 0.72) +
    geom_text(aes(label = events), position = dodge, hjust = -0.2, size = 3.5) +
    scale_x_discrete(limits = rev(as.character(top_events$AEDECOD))) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    scale_fill_brewer(palette = "Dark2") +
    coord_flip() +
    labs(
      title = paste("Top", nrow(top_events), "adverse events by treatment arm"),
      x = "Adverse event preferred term",
      y = "Number of events",
      fill = "Actual treatment arm"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
}

plot_top_events(adae, top_n = 3)
)---",

# ----------------------------------------------------------------------------
# Solution 6: Targeted tryCatch() on visit_order_col in ct_summarise()
# ----------------------------------------------------------------------------
"debug_06_trycatch_visit_order_sol.R" = r"---(
# ==============================================================================
# Solution 6: Targeted tryCatch() on `visit_order_col` in ct_summarise()
# What was fixed:
#   1. Replaced invalid `catch =` argument with `error = function(e)`.
#   2. Added check for missing `visit_order_col` argument (`missing(visit_order_col)`).
#   3. Added check that `visit_order_col` is numeric (`!is.numeric(data[[col_name]])`).
#   4. Added early `if (is.null(order_col_name)) return(NULL)` when validation fails.
# ==============================================================================

library(tidyr)
library(dplyr)
library(ggplot2)
library(gt)
library(rlang)
library(pharmaverseadam)

source("~/ISCR_workshop_2027/Debug/functions.R")

ct_summarise <- function(data,
                         ...,
                         filter_expr = TRUE,
                         value_col = AVAL,
                         visit_order_col,
                         plot = TRUE) {
  
  group_quos <- enquos(...)
  value_quo  <- enquo(value_col)
  order_quo  <- enquo(visit_order_col)
  filter_quo <- enquo(filter_expr)
  
  # Targeted tryCatch: validate `visit_order_col` (passed & numeric)
  order_col_name <- tryCatch(
    expr = {
      if (missing(visit_order_col)) {
        stop("Argument `visit_order_col` was not passed.")
      }
      col_name <- as_name(order_quo)
      if (!is.numeric(data[[col_name]])) {
        stop("Argument `visit_order_col` (", col_name, ") must be numeric.")
      }
      col_name
    },
    error = function(e) {
      message("Error in `visit_order_col`: ", e$message)
      return(NULL)
    }
  )
  
  if (is.null(order_col_name)) return(NULL)
  
  # Filter dataset
  df_filtered <- data %>%
    filter(!!filter_quo)
  
  endpoint <- df_filtered |>
    distinct(PARAM) |>
    pull(PARAM) |>
    paste(collapse = ", ")
  
  df_filtered <- df_filtered |>
    filter(!is.na(!!value_quo), !is.na(AVISIT))
  
  # Order AVISIT chronologically using numeric `visit_order_col`
  visit_levels <- df_filtered |>
    filter(!is.na(!!order_quo)) |>
    group_by(AVISIT) |>
    summarise(.order = min(!!order_quo, na.rm = TRUE), .groups = "drop") |>
    arrange(.order) |>
    pull(AVISIT)
  
  df_filtered <- df_filtered |>
    mutate(AVISIT = factor(AVISIT, levels = visit_levels))
  
  # Summarise statistics
  summary_df <- df_filtered |>
    group_by(!!!group_quos) |>
    summarise(
      n      = n(),
      mean   = mean(!!value_quo, na.rm = TRUE),
      sd     = sd(!!value_quo, na.rm = TRUE),
      se     = sd / sqrt(n),
      median = median(!!value_quo, na.rm = TRUE),
      min    = min(!!value_quo, na.rm = TRUE),
      max    = max(!!value_quo, na.rm = TRUE),
      lower  = mean - 2 * se,
      upper  = mean + 2 * se,
      .groups = "drop"
    ) |>
    arrange(AVISIT, ARM)
  
  # Format summary table (ARM in columns, statistics in rows)
  stat_table_df <- summary_df |>
    mutate(
      `n`         = sprintf("%d", n),
      `Mean (SD)` = sprintf("%.2f (%.2f)", mean, sd),
      `Median`    = sprintf("%.2f", median),
      `Min, Max`  = sprintf("%.2f, %.2f", min, max)
    ) |>
    select(AVISIT, ARM, `n`, `Mean (SD)`, `Median`, `Min, Max`) |>
    pivot_longer(
      cols = c(`n`, `Mean (SD)`, `Median`, `Min, Max`),
      names_to = "Statistic",
      values_to = "Value"
    ) |>
    pivot_wider(
      names_from = ARM,
      values_from = Value
    ) |>
    arrange(AVISIT)
  
  gt_tbl <- stat_table_df |>
    gt(groupname_col = "AVISIT", rowname_col = "Statistic") |>
    tab_header(
      title = paste("Summary of", endpoint, "by Visit"),
      subtitle = paste("Analysis Variable:", as_name(value_quo))
    ) |>
    tab_stubhead(label = "Visit / Statistic") |>
    cols_align(align = "center", columns = -c(AVISIT, Statistic)) |>
    tab_options(
      table.font.size = px(12),
      row_group.font.weight = "bold",
      row_group.background.color = "#F4F6F9",
      column_labels.font.weight = "bold",
      data_row.padding = px(4)
    )
  
  if (!plot) {
    return(gt_tbl)
  }
  
  # Plot Mean ± 2*SE by Visit
  p <- ggplot(summary_df, aes(x = AVISIT, y = mean, color = ARM)) +
    geom_point(position = position_dodge(width = 0.2), size = 2.5) +
    geom_errorbar(
      aes(ymin = lower, ymax = upper),
      position = position_dodge(width = 0.2),
      width = 0.2
    ) +
    labs(x = "VISIT", y = endpoint) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
  
  list(table = gt_tbl, plot = p)
}

# ---- Test calls ----
# 1. Valid numeric column (runs silently, returns table + plot)
res_valid   <- ct_summarise(advs, AVISIT, ARM, filter_expr = PARAMCD == "DIABP", visit_order_col = AVISITN)

# 2. Missing visit_order_col (prints error message, returns NULL)
res_missing <- ct_summarise(advs, AVISIT, ARM, filter_expr = PARAMCD == "DIABP")

# 3. Non-numeric column (prints error message, returns NULL)
res_char    <- ct_summarise(advs, AVISIT, ARM, filter_expr = PARAMCD == "DIABP", visit_order_col = AVISIT)

# Inspect valid outputs
res_valid$table
res_valid$plot
)---"
)

# ------------------------------------------------------------------------------
# Prompt user for which solution(s) to generate
# ------------------------------------------------------------------------------
n_total <- length(solutions)
cat("Available solutions:\n")
for (i in seq_len(n_total)) {
  cat(sprintf("  [%d] %s\n", i, names(solutions)[i]))
}

user_input <- trimws(readline(
  prompt = sprintf("\nEnter solution number(s) to generate (e.g., 3 | 1,4 | 2:5 | or 'all' for 1-%d): ", n_total)
))

if (user_input == "" || tolower(user_input) == "all") {
  selected_idx <- seq_len(n_total)
} else {
  selected_idx <- tryCatch(
    eval(parse(text = paste0("c(", user_input, ")"))),
    error = function(e) stop("Invalid input. Please enter numbers like 3, 1,4, 2:5, or 'all'.", call. = FALSE)
  )
  selected_idx <- unique(as.integer(selected_idx))
  
  if (any(is.na(selected_idx)) || any(selected_idx < 1 | selected_idx > n_total)) {
    stop(sprintf("Please enter valid numbers between 1 and %d.", n_total), call. = FALSE)
  }
}

for (idx in selected_idx) {
  fname <- names(solutions)[idx]
  file_path <- file.path(output_dir, fname)
  writeLines(trimws(solutions[[idx]], which = "left"), con = file_path)
  message("Created: ", file_path)
}

message("\nGenerated ", length(selected_idx), " solution script(s) in: ", output_dir)