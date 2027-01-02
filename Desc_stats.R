# Descriptive statistics -------------------------------------------------------
#
# - Sanity checks for verifying data treatment 
# - Justifying pre-processing methodology
#
# ------------------------------------------------------------------------------

learn_set_df <- readRDS(here(project_dir$data, "learn_set_df.rds"))

# 1). Missing values: logical vs. genuine NAs

miss_tbl <- lapply(names(learn_set_df), function(col) {
  x <- learn_set_df[[col]]
  n_na <- sum(is.na(x))
  n_logical <- if (is.numeric(x)) {
    sum(!is.na(x) & x == -1)
  } else if (is.character(x) || is.factor(x)) {
    sum(!is.na(x) & as.character(x) == "Non Applicable")
  } else {
    0L
  }
  tibble(
    variable        = col,
    observed        = length(x) - n_na - n_logical,
    genuine_na      = n_na,
    logical_absence = n_logical
  )
}) |>
  bind_rows() |>
  filter(genuine_na > 0 | logical_absence > 0) |>
  arrange(desc(logical_absence), desc(genuine_na))


# Stacked horizontal bar chart (shares of the 25,024 rows)
p_missing <- miss_tbl |>
  mutate(variable = factor(variable, levels = rev(variable))) |>
  pivot_longer(c(observed, genuine_na, logical_absence),
               names_to = "status", values_to = "n") |>
  mutate(
    pct    = n / nrow(learn_set_df),
    status = recode(status,
                    observed        = "Observed",
                    genuine_na      = "Genuine NA",
                    logical_absence = 'Logical absence (-1 / "Non Applicable")')
  ) |>
  ggplot(aes(x = variable, y = pct, fill = status)) +
  geom_col() +
  coord_flip() +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c(
    "Observed"                                = "#2b6cb0",
    "Genuine NA"                              = "#e53e3e",
    'Logical absence (-1 / "Non Applicable")' = "#cbd5e0"
  )) +
  labs(title = "Logical Absences vs. Genuine NAs per Variable",
       x = NULL, y = "Share of dataset", fill = NULL) +
  theme_minimal()

# 2). City population before and after log transformation

skewness <- function(x) mean(((x - mean(x)) / sd(x))^3, na.rm = TRUE)

pop_long <- learn_set_df |>
  transmute(
    `Raw population`        = round(expm1(log_city_population)),
    `Log population` = log_city_population
  ) |>
  pivot_longer(everything(), names_to = "scale", values_to = "value") |>
  mutate(scale = factor(scale, levels = c("Raw population", "Log population")))

pop_stats <- pop_long |>
  group_by(scale) |>
  summarise(
    n      = n(),
    mean   = mean(value),
    median = median(value),
    sd     = sd(value),
    min    = min(value),
    max    = max(value),
    skew   = skewness(value),
    .groups = "drop"
  )

pop_lines <- pop_stats |>
  select(scale, mean, median) |>
  pivot_longer(c(mean, median), names_to = "stat", values_to = "x")

p_pop <- ggplot(pop_long, aes(x = value)) +
  geom_histogram(bins = 45, fill = "#2b6cb0", colour = "white") +
  geom_vline(data = pop_lines, aes(xintercept = x, linetype = stat, colour = stat),
             linewidth = 0.9) +
  facet_wrap(~ scale, scales = "free") +
  scale_colour_manual(values = c(mean = "#e53e3e", median = "#1a365d")) +
  labs(title = "City Population Before and After log1p Transformation",
       x = NULL, y = "Count", colour = NULL, linetype = NULL) +
  theme_minimal()

# 3). Cardinality reduction with rare grouping (step_other, 1%)

# For modeling, put step_other() inside your workflow so it runs per CV fold.

rec_rare <- recipe(target ~ ., data = learn_set_df) |>
  update_role(person_id, new_role = "id") |>
  step_other(all_nominal_predictors(), threshold = 0.01) |>
  prep()

df_rare <- bake(rec_rare, new_data = NULL)

cat_cols <- learn_set_df |>
  select(-person_id, -target, -status) |>
  select(where(~ is.character(.) || is.factor(.))) |>
  names()

rare_tbl <- lapply(cat_cols, function(col) {
  n_before <- n_distinct(learn_set_df[[col]], na.rm = TRUE)
  n_after  <- n_distinct(df_rare[[col]], na.rm = TRUE)
  tibble(
    variable  = col,
    before    = n_before,
    after     = n_after,
    collapsed = n_before - n_after
  )
}) |>
  bind_rows() |>
  filter(collapsed > 0) |>
  arrange(desc(before))

print(rare_tbl)

p_rare <- rare_tbl |>
  mutate(variable = factor(variable, levels = rev(variable))) |>
  pivot_longer(c(before, after), names_to = "stage", values_to = "n_levels") |>
  mutate(stage = factor(stage, levels = c("before", "after"),
                        labels = c("Before", "After step_other(0.01)"))) |>
  ggplot(aes(x = variable, y = n_levels, fill = stage)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_fill_manual(values = c("Before" = "#a0aec0", "After step_other(0.01)" = "#2b6cb0")) +
  labs(title = "Cardinality Before vs. After Rare Grouping (1% Threshold)",
       x = NULL, y = "Distinct non-NA levels", fill = NULL) +
  theme_minimal()

# 4). Target variable (C vs. F) by evaluation subgroup (status)

status_tbl <- learn_set_df |>
  count(status, target) |>
  group_by(status) |>
  mutate(
    total = sum(n),
    pct   = n / total
  ) |>
  ungroup() |>
  mutate(pct_dataset = total / nrow(learn_set_df))

# Compact summary table (1 row per subgroup)
status_summary <- status_tbl |>
  select(status, target, n, total, pct_dataset, pct) |>
  pivot_wider(names_from = target, values_from = c(n, pct), values_fill = 0) |>
  arrange(desc(total)) |>
  transmute(
    status,
    n           = total,
    pct_dataset = round(100 * pct_dataset, 2),
    n_C,
    n_F,
    pct_C       = round(100 * pct_C, 2),
    pct_F       = round(100 * pct_F, 2)
  )

# Order subgroups largest-at-top for horizontal bars
lvl_order <- status_summary |>
  arrange(n) |>
  mutate(lbl = paste0(status, "\n(n = ", scales::comma(n), ")")) |>
  pull(lbl)

panel_levels <- c("Count (individuals)", "Share within subgroup")
overall_c    <- mean(learn_set_df$target == "C")

combined_df <- bind_rows(
  status_tbl |> transmute(
    status_lbl = factor(paste0(status, "\n(n = ", scales::comma(total), ")"), levels = lvl_order),
    target, panel = panel_levels[1], value = n
  ),
  status_tbl |> transmute(
    status_lbl = factor(paste0(status, "\n(n = ", scales::comma(total), ")"), levels = lvl_order),
    target, panel = panel_levels[2], value = pct
  )
) |>
  mutate(panel = factor(panel, levels = panel_levels))

total_lbl_df <- status_summary |>
  mutate(
    status_lbl = factor(paste0(status, "\n(n = ", scales::comma(n), ")"), levels = lvl_order),
    panel      = factor(panel_levels[1], levels = panel_levels),
    label      = sprintf("%.1f%%", pct_dataset)
  )

ref_df <- tibble(
  panel = factor(panel_levels[2], levels = panel_levels),
  x     = overall_c
)

p_status <- ggplot(combined_df, aes(x = value, y = status_lbl, fill = target)) +
  geom_col(width = 0.62, position = position_stack(reverse = TRUE)) +
  geom_text(
    data = filter(combined_df, panel == panel_levels[2]),
    aes(label = sprintf("%.1f%%", 100 * value)),
    position = position_stack(vjust = 0.5, reverse = TRUE),
    colour = "white", fontface = "bold", size = 3.2
  ) +
  geom_text(
    data = total_lbl_df,
    aes(x = n, y = status_lbl, label = label),
    inherit.aes = FALSE,
    hjust = -0.15, size = 3.1, fontface = "bold", colour = "#2d3748"
  ) +
  geom_vline(
    data = ref_df, aes(xintercept = x),
    inherit.aes = FALSE,
    linetype = "dashed", linewidth = 0.8, colour = "#1a202c"
  ) +
  facet_wrap(~ panel, scales = "free_x") +
  scale_fill_manual(
    values = c("C" = "#2b6cb0", "F" = "#dd6b20"),
    labels = c("C" = "Class C", "F" = "Class F")
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.14)),
    labels = function(x) {
      if (max(x, na.rm = TRUE) <= 1.5) scales::percent(x, accuracy = 1)
      else scales::comma(x)
    }
  ) +
  labs(
    title    = "Target Variable (C vs. F) by Evaluation Subgroup (status)",
    subtitle = sprintf("Dashed line = overall Class C share (%.1f%%)", 100 * overall_c),
    x = NULL, y = NULL, fill = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "top")

# 5). Target variable (C vs. F) by salary and retirement_pay

inc_long <- bind_rows(
  learn_set_df |> filter(salary != -1) |>
    transmute(
      variable = paste0("Salary (Current Employees, n = ", scales::comma(n()), ")"),
      value = salary, target
    ),
  learn_set_df |> filter(retirement_pay != -1) |>
    transmute(
      variable = paste0("Retirement Pay (Retired, n = ", scales::comma(n()), ")"),
      value = retirement_pay, target
    )
) |>
  mutate(variable = factor(variable, levels = unique(variable)))

p_income <- ggplot(inc_long, aes(x = target, y = value, fill = target)) +
  geom_boxplot(width = 0.48, alpha = 0.92, outlier.alpha = 0.25, outlier.size = 1) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 2.6,
               fill = "#1a202c", colour = "white") +
  facet_wrap(~ variable, scales = "free_y") +
  scale_fill_manual(values = c("C" = "#2b6cb0", "F" = "#dd6b20")) +
  scale_y_continuous(labels = scales::label_comma(suffix = " €")) +
  labs(
    title    = "Target Variable (C vs. F) by Salary and Retirement Pay",
    subtitle = "Applicable rows only (excluding -1); line = median, diamond = mean",
    x = "Target class", y = "Annual amount (€)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# 6). Save outputs

ggsave(file.path(project_dir$output, "01_missing_values.png"),         plot = p_missing, width = 9.0,  height = 6.0, dpi = 300, bg = "white")
ggsave(file.path(project_dir$output, "02_city_population_log.png"),    plot = p_pop,     width = 10.0, height = 4.5, dpi = 300, bg = "white")
ggsave(file.path(project_dir$output, "05_rare_grouping_1pct.png"),     plot = p_rare,    width = 9.0,  height = 6.5, dpi = 300, bg = "white")
ggsave(file.path(project_dir$output, "06_target_by_status.png"),       plot = p_status,  width = 10.5, height = 4.8, dpi = 300, bg = "white")
ggsave(file.path(project_dir$output, "07_target_salary_pension.png"),  plot = p_income,  width = 9.5,  height = 4.8, dpi = 300, bg = "white")
