# ==============================================================================
# generate_debug_drills.R
# Creates 6 standalone debugging exercise scripts in ~/ISCR_SZIH/debugging
# ==============================================================================

output_dir <- path.expand("~/debugging_handson_exercises")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

scripts <- list(
  
  # ----------------------------------------------------------------------------
  # Script 1: build_baseline_plot (wrong PARAMCD, output dir, 2*sd vs sd label)
  # ----------------------------------------------------------------------------
  "debug_01_baseline_plot.R" = r"---(
# Step 1 : Run the below lines of code in the program----
# Step 2 : If any error occurs 
# Step 3 : Read the error message try to fix it
# Step 4 : Further use traceback to identify where and when the error occurs----
# Step 3 : fix the bug and run the code again----
# Step 4 : produce a dot chart


library(pharmaverseadam)
library(dplyr)
library(ggplot2)

source("~/ISCR_workshop_2027/Debug/functions.R")

build_baseline_plot <- function(data, parameter, output_name = NULL,
                                width = 8, height = 6, dpi = 300) {
  
  rows <- select_baseline(data, code = parameter)
  
  output_dir<-"~/ISCR_SZIH/"
  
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
      aes(ymin = mean - 2*sd, ymax = mean + 2*sd),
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
  
  outputname<-paste0(output_dir,output_name,".png")
  # Export the chart if an output name is provided
  if (!is.null(output_name)) {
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
  parameter = "DIAB",
  output_name =  "diab"
)
)---",

# ----------------------------------------------------------------------------
# Script 2: build_baseline_tableplot (param_label order, gt passed to ggplot, missing +)
# ----------------------------------------------------------------------------
"debug_02_baseline_tableplot.R" = r"---(
# step 1 : Run the code----
# step 2 : if any error occurs use traceback and indentify where the and when error occurs----
# Step 3 : fix the bug and the run code if no errors check the output if it is as expected----
# step 4 : if the output is not as expected user browser() function to see where the programming is not going as expected----
# step 5 : Make necessary changes----


# load libraries and required function 
rm(list=ls())
library(dplyr)
library(ggplot2)
library(pharmaverseadam)
library(gt)

source("~/ISCR_workshop_2027/Debug/functions.R")

# Writing function which return chart and table for baseline measurements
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
  

  
  summary_table <- stats_df %>%
    transmute(
      `Treatment Arm`          = ARM,
      `Number of participants` = as.character(n),
      `Mean (SD)`              = sprintf("%.2f (%.2f)", mean, sd),
      Median                   = sprintf("%.2f", median),
      Range                    = sprintf("%.1f; %.2f", min, max)
    )%>%
    gt()%>%
    tab_header(
      title    = paste("Baseline", param_label),
      subtitle = "Intention-to-Treat Population"
    )


  param_label <- unique(stats_df$PARAM)[1]
  
  plot <- ggplot(summary_table, aes(x = ARM, y = mean)) 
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
)---",

# ----------------------------------------------------------------------------
# Script 3: plot_top_events (broken pipe, hardcoded n=5, wrong ggplot data & aes)
# ----------------------------------------------------------------------------
"debug_03_plot_top_events.R" = r"---(
# What are the Top 3 most frequest adverse events

# step 1 : Run the code----
# step 2 : if any error occurs use traceback and identify where the and when error occurs----
# Step 3 : fix the bug and the run code if no errors check the output if it is as expected----
# step 4 : if the output is not as expected use browser() function to see where the programming is not going as expected----
# step 5 : Make necessary changes----

rm(list = ls())
library(dplyr)
library(ggplot2)
library(rtables)
library(pharmaverseadam)

source("~/ISCR_workshop_2027/Debug/functions.R")

plot_top_events <- function(data, top_n) {
  
  df <- data %>%
    filter(SAFFL=="Y",!is.na(AEDECOD)) %>%
    
    top_events<-adae%>%
      select(USUBJID,AEDECOD,AETERM)%>%
      count(AEDECOD, name = "total") %>%
      slice_head(n = 5)

# Plotting from the data ----
  dodge <- position_dodge(width = 0.8)
  ggplot(data , aes(x=AEDECOD),y=total) +
    geom_col(position = dodge, width = 0.72) +
    geom_text(aes(label = total), position = dodge, hjust = -0.2, size = 3.5) +
    scale_x_discrete(limits = rev(as.character(top_events$AEDECOD))) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    scale_fill_brewer(palette = "Dark2") +
    coord_flip() +
    labs(title = paste("Top", nrow(top_events), "adverse events"),
         x = "Adverse event preferred term", y = "Number of events") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
}

plot_top_events(data=adae,top_n=3)
)---",

# ----------------------------------------------------------------------------
# Script 4: ct_summarise (summary vs summary_df, ggpot typo, gt_tbl passed to plot)
# ----------------------------------------------------------------------------
"debug_04_ct_summarise.R" = r"---(
# step 1 : Run the code----
# step 2 : if any error occurs use traceback and indentify where the and when error occurs----
# Step 3 : fix the bug and the run code if no errors check the output if it is as expected----
# step 4 : if  unable to identify error or fix the bug use breakpoints to inspect the dataset inside function
# step 5 : Make necessary changes----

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
                         visit_order_col = AVISITN,
                         plot = TRUE) {
  # Capture unquoted arguments
  group_quos <- enquos(...)

  value_quo  <- enquo(value_col)
  order_quo  <- enquo(visit_order_col)
  
  # Apply user-supplied filter expression if provided
  df_filtered <- data%>%filter({{filter_expr}})
  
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
    arrange(AVISIT, ARM) # Ensure row order is preserved for gt
  
  # Format into clinical trial table layout (ARM in columns, stats in rows)
  stat_table_df <- summary |>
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
    arrange(AVISIT) # Keep groupname_col in factor order
  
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
  p <- ggpot(
    gt_tbl,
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

ct_summarise(advs, AVISIT, ARM, filter_expr = PARAMCD == "DIABP")
)---",

# ----------------------------------------------------------------------------
# Script 5: plot_top_events by arm (incomplete arm_events, events col, ex_adae)
# ----------------------------------------------------------------------------
"debug_05_plot_top_events_by_arm.R" = r"---(
# What are the Top 3 most frequest adverse events regardless of treatment.
# What is distribution of events by treatment?

# step 1 : Run the code----
# step 2 : if any error occurs use traceback and indentify where the and when error occurs----
# Step 3 : fix the bug and the run code if no errors check the output if it is as expected----
# step 4 : if the output is not as expected us debug strategy to see where the programming is not going as expected----
# step 5 : Make necessary changes----

rm(list = ls())
library(dplyr)
library(ggplot2)
library(pharmaverseadam)

source("~/ISCR_workshop_2027/Debug/functions.R")

plot_top_events<- function(data, top_n = 5) {
  
  adae <- data %>%
    filter(SAFFL=="Y",!is.na(AEDECOD)) 
  
  top_events <- adae %>%
    filter(!is.na(AEDECOD)) %>%
    count(AEDECOD, sort = TRUE, name = "total") %>%
    slice_head(n = 5)
  
  # add the necessary code for plotting the top events by arm
  arm_events<-
  
  
  dodge <- position_dodge(width = 0.8)
  
  ggplot(top_events, aes(x = AEDECOD, y = events)) +
    geom_col(position = dodge, width = 0.72) +
    geom_text(aes(label = events), position = dodge, hjust = -0.2, size = 3.5) +
    scale_x_discrete(limits = rev(as.character(top_events$AEDECOD))) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    scale_fill_brewer(palette = "Dark2") +
    coord_flip() +
    labs(title = paste("Top", nrow(top_events), "adverse events by treatment arm"),
         x = "Adverse event preferred term", y = "Number of events",
         fill = "Actual treatment arm") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
}

plot_top_events(ex_adae,top_n=3)
)---",

# ----------------------------------------------------------------------------
# Script 6: Targeted tryCatch() on visit_order_col in ct_summarise()
# ----------------------------------------------------------------------------
"debug_06_trycatch_visit_order.R" = r"---(
# Exercise 6: Targeted tryCatch() on `visit_order_col` in ct_summarise()
#
# Step 1 : Run the code below and observe what happens on all 3 test calls.
# Step 2 : Notice that even on the VALID call (`visit_order_col = AVISITN`),
#          an error message prints immediately!
# Step 3 : Inspect ONLY the tryCatch() block validating `visit_order_col`:
#          - Fix the error handler syntax (R uses `error = function(e)`, not `catch =`)
#          - Add checks for:
#              1) missing `visit_order_col`
#              2) non-numeric column (e.g., AVISIT instead of AVISITN)
#          - Return NULL early if validation fails
# Step 4 : Re-run all 3 test calls. The valid call should run silently and
#          return table + plot; the other 2 should print a clear message and return NULL.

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
  # BUG 1: `catch =` is not a valid argument in R's tryCatch()
  # BUG 2: Missing checks for missing(visit_order_col) and !is.numeric()
  order_col_name <- tryCatch(
    expr = {
      col_name <- as_name(order_quo)
      col_name
    },
    catch = message("Error in `visit_order_col`: Invalid argument!")
  )
  
  # BUG 3: Missing early `if (is.null(order_col_name)) return(NULL)`
  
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
# 1. Valid numeric column (should run silently, return table + plot)
res_valid   <- ct_summarise(advs, AVISIT, ARM, filter_expr = PARAMCD == "DIABP", visit_order_col = AVISITN)

# 2. Missing visit_order_col (should print error message, return NULL)
res_missing <- ct_summarise(advs, AVISIT, ARM, filter_expr = PARAMCD == "DIABP")

# 3. Non-numeric column (should print error message, return NULL)
res_char    <- ct_summarise(advs, AVISIT, ARM, filter_expr = PARAMCD == "DIABP", visit_order_col = AVISIT)

# Inspect valid outputs
res_valid$table
res_valid$plot
)---"
)

for (fname in names(scripts)) {
  file_path <- file.path(output_dir, fname)
  writeLines(trimws(scripts[[fname]], which = "left"), con = file_path)
  message("Created: ", file_path)
}

message("\nAll ", length(scripts), " debugging scripts created in: ", output_dir)