# 07_pay_and_satisfaction.R
# Insights that join O*NET to BLS pay:
#   1. How median pay changes with typical education and Job Zone
#   2. Which skills and knowledge areas track pay (rank correlation)
#   3. Work values (O*NET's stand-in for job satisfaction) against number of tasks and against pay
#
# A note on "job satisfaction"
#   Neither O*NET nor BLS surveys how satisfied workers are. O*NET's Work Values rate, on 1-7, how far an
#   occupation can satisfy six needs: Achievement, Independence, Recognition, Relationships, Support and
#   Working Conditions. They are set by analysts, not reported by workers, so treat them as a proxy.
#   Working Conditions includes pay and job security, so part of its link with pay is built in.
#
# Needs:   data/tidy/*.csv from 02_tidy_onet.R (occupation_master has the BLS wages) and the raw O*NET folder.
# Writes:  output/figures/07a_*.png ... 07f_*.png, output/pay_correlations.csv, output/work_value_correlations.csv
#
# Correlations are Spearman (rank-based): wages are skewed, and we only ask "do higher ratings go with
# higher pay?", not "by how many dollars?". Correlation is not cause: skills that track pay also track
# seniority and education.

library(tidyverse)
library(here)
library(fs)
library(scales)

# ---- Load ------------------------------------------------------------------------------------------------
tidy <- \(f) read_csv(here("data", "tidy", f), show_col_types = FALSE)
occ       <- tidy("occupation_master.csv")
skills    <- tidy("skills_long.csv")
knowledge <- tidy("knowledge_long.csv")

onet_dir <- dir_ls(here("data", "raw"), type = "directory", regexp = "db_.*_text$")[1]
stopifnot("Run 01_download_data.R first: no O*NET folder in data/raw" = !is.na(onet_dir))
raw <- \(f) read_tsv(path(onet_dir, f), show_col_types = FALSE, na = c("", "n/a", "NA")) |>
  janitor::clean_names() |>
  mutate(soc = str_sub(o_net_soc_code, 1, 7))   # 7-character SOC code, the level BLS reports at

dir_create(here("output", "figures"))
caption_src <- "Sources: O*NET database; BLS Occupational Employment and Wage Statistics"
theme_set(theme_minimal(base_size = 11) + theme(plot.title.position = "plot"))

# ---- One pay value per SOC code ----------------------------------------------------------------------------
# occupation_master can hold several detailed O*NET codes per SOC; they share the same BLS wage.
pay <- occ |>
  group_by(soc) |>
  summarise(title = first(title),
            median_wage = if (all(is.na(median_wage))) NA_real_ else first(na.omit(median_wage)),
            employment  = if (all(is.na(employment)))  NA_real_ else first(na.omit(employment)),
            .groups = "drop") |>
  filter(!is.na(median_wage))     # BLS gives no median above its top-code cap, so these are dropped

message(nrow(pay), " occupations have a BLS median wage")

# ---- Job Zone and typical education per SOC ---------------------------------------------------------------
job_zones <- raw("Job Zones.txt") |>
  group_by(soc) |> summarise(job_zone = round(mean(job_zone)), .groups = "drop")

# Typical education = the level (1-12) with the highest average % of workers reporting it.
# Levels with few occupations are grouped so each bar has a usable sample.
education_group <- function(level) {
  case_when(level == 1 ~ "Less than high school",
            level == 2 ~ "High school diploma",
            level %in% 3:4 ~ "Certificate or some college",
            level == 5 ~ "Associate's degree",
            level %in% 6:7 ~ "Bachelor's degree",
            level %in% 8:9 ~ "Master's degree",
            level >= 10 ~ "Doctoral or professional")
}
education_order <- c("Less than high school", "High school diploma", "Certificate or some college",
                     "Associate's degree", "Bachelor's degree", "Master's degree", "Doctoral or professional")

typical_education <- raw("Education, Training, and Experience.txt") |>
  filter(scale_id == "RL") |>
  group_by(soc, category) |> summarise(pct = mean(data_value, na.rm = TRUE), .groups = "drop") |>
  group_by(soc) |> slice_max(pct, n = 1, with_ties = FALSE) |> ungroup() |>
  transmute(soc, education = factor(education_group(category), levels = education_order))

pay_info <- pay |>
  left_join(job_zones, by = "soc") |>
  left_join(typical_education, by = "soc") |>
  # Plot-ready grouping columns: reversed so the lowest level is drawn at the top, Job Zone as a category
  mutate(education_plot = fct_rev(education), zone_plot = factor(job_zone))

# ---- 1. Pay by education and by Job Zone --------------------------------------------------------------------
# Plot the median of occupation medians with the middle half (25th-75th percentile) as a band.
pay_range_plot <- function(df, group, title, ylab) {
  summary <- df |>
    filter(!is.na({{ group }})) |>
    group_by({{ group }}) |>
    summarise(n = n(), p25 = quantile(median_wage, .25), median = median(median_wage),
              p75 = quantile(median_wage, .75), .groups = "drop")
  print(summary)
  ggplot(summary, aes(y = {{ group }})) +
    geom_linerange(aes(xmin = p25, xmax = p75), linewidth = 5, colour = "#2b6c8f", alpha = .35) +
    geom_point(aes(x = median), size = 3, colour = "#2b6c8f") +
    geom_text(aes(x = p75, label = paste0(dollar(median), "  (", n, " occ.)")), hjust = -0.1, size = 3.3) +
    scale_x_continuous(labels = label_dollar(), expand = expansion(mult = c(0.02, 0.3))) +
    labs(title = title, subtitle = "Dot: median of occupation medians. Band: middle half of occupations.",
         x = "Median annual wage (USD)", y = ylab, caption = caption_src)
}

# `group` must be a plain column name: the summary keeps that name, and the plot refers to it again
p_edu <- pay_range_plot(pay_info, education_plot, "Pay rises with the education an occupation usually needs", NULL)
ggsave(here("output", "figures", "07a_pay_by_education.png"), p_edu, width = 9, height = 5, dpi = 200)

p_zone <- pay_range_plot(pay_info, zone_plot, "Pay rises with each Job Zone", "Job Zone")
ggsave(here("output", "figures", "07b_pay_by_job_zone.png"), p_zone, width = 9, height = 4.5, dpi = 200)

# ---- 2. Which skills and knowledge track pay -------------------------------------------------------------------
# Average each rating over an SOC's detailed codes, then correlate with median wage across occupations.
ratings <- bind_rows(mutate(skills, type = "Skill"), mutate(knowledge, type = "Knowledge")) |>
  group_by(soc, type, element_name) |>
  summarise(importance = mean(importance, na.rm = TRUE), .groups = "drop")

pay_cor <- ratings |>
  inner_join(pay, by = "soc") |>
  group_by(type, element_name) |>
  summarise(spearman_r = cor(importance, median_wage, method = "spearman", use = "complete.obs"),
            occupations = n(), .groups = "drop") |>
  arrange(desc(spearman_r))

write_csv(pay_cor, here("output", "pay_correlations.csv"))
print(pay_cor, n = 15)

p_cor <- pay_cor |>
  slice(c(1:12, (n() - 5):n())) |>                      # strongest 12 positive and 6 most negative
  mutate(element_name = fct_reorder(element_name, spearman_r)) |>
  ggplot(aes(spearman_r, element_name, fill = spearman_r > 0)) +
  geom_col() +
  geom_vline(xintercept = 0, colour = "grey40") +
  facet_grid(type ~ ., scales = "free_y", space = "free_y") +
  scale_fill_manual(values = c(`TRUE` = "#2b6c8f", `FALSE` = "#c0703a"), guide = "none") +
  labs(title = "Thinking skills track pay; hands-on equipment skills do not",
       x = "Spearman rank correlation with median wage", y = NULL, caption = caption_src)
ggsave(here("output", "figures", "07c_pay_correlations.png"), p_cor, width = 9, height = 7, dpi = 200)

# Scatter for the single strongest skill, on a log pay scale
top_skill <- pay_cor |> filter(type == "Skill") |> slice(1) |> pull(element_name)
p_scatter <- ratings |>
  filter(type == "Skill", element_name == top_skill) |>
  inner_join(pay_info, by = "soc") |>
  ggplot(aes(importance, median_wage)) +
  geom_point(aes(colour = factor(job_zone)), alpha = .5) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "black", linetype = "dashed", se = FALSE) +
  scale_y_log10(labels = label_dollar()) +
  scale_colour_viridis_d(name = "Job Zone", end = .9) +
  labs(title = paste(top_skill, "importance against pay"), x = "Importance (1-5)",
       y = "Median annual wage (log scale)", caption = caption_src)
ggsave(here("output", "figures", "07d_top_skill_vs_pay.png"), p_scatter, width = 9, height = 6, dpi = 200)

# ---- 3. Work values (satisfaction proxy) against number of tasks and pay -----------------------------------------
# Tasks: count task statements per detailed O*NET code, then average within each SOC
# (summing would inflate SOC codes that contain several detailed occupations).
tasks <- raw("Task Statements.txt") |>
  count(o_net_soc_code, soc, name = "tasks") |>
  group_by(soc) |> summarise(tasks = mean(tasks), .groups = "drop")

work_values <- raw("Work Values.txt") |>
  filter(scale_id == "EX") |>                            # EX = extent (1-7); VH rows are only high-point codes
  group_by(soc, value = element_name) |>
  summarise(score = mean(data_value, na.rm = TRUE), .groups = "drop")

wv <- work_values |>
  inner_join(tasks, by = "soc") |>
  left_join(pay, by = "soc") |>
  left_join(job_zones, by = "soc")

wv_cor <- wv |>
  group_by(value) |>
  summarise(with_tasks = cor(tasks, score, method = "spearman"),
            with_pay   = cor(median_wage, score, method = "spearman", use = "complete.obs"),
            .groups = "drop") |>
  arrange(desc(with_pay))
write_csv(wv_cor, here("output", "work_value_correlations.csv"))
print(wv_cor)

# Does "fewer tasks" mean "more satisfying"? One panel per work value.
p_tasks <- ggplot(wv, aes(tasks, score)) +
  geom_point(alpha = .3, colour = "#2b6c8f") +
  geom_smooth(method = "lm", formula = y ~ x, colour = "black", linetype = "dashed", se = FALSE) +
  facet_wrap(~value) +
  labs(title = "Fewer tasks does not go with higher work-value scores",
       subtitle = "Each dot is one occupation; the link is weak for every value",
       x = "Number of task statements", y = "Work value score (1-7)", caption = "Source: O*NET database")
ggsave(here("output", "figures", "07e_tasks_vs_work_values.png"), p_tasks, width = 10, height = 6, dpi = 200)

# Both correlations side by side
p_wv <- wv_cor |>
  pivot_longer(c(with_tasks, with_pay), names_to = "against", values_to = "r") |>
  mutate(against = recode(against, with_tasks = "Number of tasks", with_pay = "Median wage"),
         value = fct_reorder(value, r, .fun = max)) |>
  ggplot(aes(r, value, fill = against)) +
  geom_col(position = "dodge") +
  geom_vline(xintercept = 0, colour = "grey40") +
  scale_fill_manual(values = c("Number of tasks" = "#9bb7c9", "Median wage" = "#2b6c8f"), name = NULL) +
  labs(title = "Pay, not task count, lines up with work values",
       x = "Spearman rank correlation", y = NULL, caption = caption_src) +
  theme(legend.position = "top")
ggsave(here("output", "figures", "07f_work_value_correlations.png"), p_wv, width = 9, height = 5, dpi = 200)

message("Saved figures 07a-07f and output/pay_correlations.csv, output/work_value_correlations.csv")
