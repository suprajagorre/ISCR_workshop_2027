library(dplyr)
library(rlang)


select_baseline <- function(data, code) {
  rows <- filter(data, AVISITN == 0, PARAMCD == .env$code)
  if (nrow(rows) == 0L) {
    stop("No baseline records matched the requested parameter.")
  }
  rows
}


plot_top_events <- function(data, top_n = 5) {

  top_events <- data %>%
    filter(!is.na(AEDECOD)) %>%
    count(AEDECOD, sort = TRUE, name = "total") %>%
    slice_head(n = top_n)
  

  arm_events <- data %>%
    count(AEDECOD, ACTARM, name = "events", .drop = FALSE) %>%
    semi_join(top_events, by = "AEDECOD")
  
  dodge <- position_dodge(width = 0.8)
  ggplot(arm_events, aes(x = AEDECOD, y = events, fill = ACTARM)) +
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

ct_summarise <- function(data,
                         ...,
                         filter_expr = NULL,
                         value_col = AVAL,
                         visit_order_col = AVISITN,
                         plot = TRUE) {
  # Capture unquoted arguments
  group_quos  <- enquos(...)
  filter_quo  <- enquo(filter_expr)
  value_quo   <- enquo(value_col)
  order_quo   <- enquo(visit_order_col)
  
  # Apply user-supplied filter expression if provided
  df_filtered <- if (!quo_is_null(filter_quo)) {
    data |> filter(!!filter_quo)
  } else {
    data
  }
  
  endpoint <- df_filtered |>
    distinct(PARAM) |>
    pull() |>
    paste(collapse = ", ")
  
  # Drop rows with missing analysis values or AVISIT
  df_filtered <- df_filtered |>
    filter(!is.na(!!value_quo), !is.na(AVISIT))
  
  # Order AVISIT as a factor using AVISITN (if the column exists in data)
  if (as_name(order_quo) %in% names(df_filtered)) {
    visit_levels <- df_filtered |>
      distinct(AVISIT, !!order_quo) |>
      arrange(!!order_quo) |>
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

