# 08_insights_page_data.R
# Builds app/insights-data.js, the data behind app/insights.html (the "Data insights" page that sits next to
# the Career Options Finder). The page itself has no R or internet dependency: it just reads this file.
#
# What goes in (all from O*NET 29.3 and BLS May 2024, the same versions as the rest of the pipeline):
#   - an overview of the database (tables, Job Zones, interests, education, skills, hot technologies)
#   - pay by education, Job Zone and interest; which skills and knowledge track pay
#   - work values (O*NET's stand-in for job satisfaction) against number of tasks and pay
#   - per-occupation rows for the interactive charts (interest profile, skill vs pay, tasks vs work value)
#
# Needs:   data/tidy/*.csv from 02_tidy_onet.R and the raw O*NET folder from 01_download_data.R.
# Writes:  app/insights-data.js  (a plain script that sets window.INSIGHTS, so the page also works when
#          opened straight from disk, where browsers block reading .json files)

library(tidyverse)
library(here)
library(fs)
library(jsonlite)

# ---- Load ------------------------------------------------------------------------------------------------
tidy <- \(f) read_csv(here("data", "tidy", f), show_col_types = FALSE)
occ       <- tidy("occupation_master.csv")
skills    <- tidy("skills_long.csv")
knowledge <- tidy("knowledge_long.csv")

onet_dir <- dir_ls(here("data", "raw"), type = "directory", regexp = "db_.*_text$")[1]
stopifnot("Run 01_download_data.R first: no O*NET folder in data/raw" = !is.na(onet_dir))
onet_version <- str_extract(path_file(onet_dir), "\\d+_\\d+") |> str_replace("_", ".")
raw <- \(f) read_tsv(path(onet_dir, f), show_col_types = FALSE, na = c("", "n/a", "NA")) |>
  janitor::clean_names() |>
  mutate(soc = str_sub(o_net_soc_code, 1, 7))

riasec_types <- c("Realistic", "Investigative", "Artistic", "Social", "Enterprising", "Conventional")
value_names  <- c("Achievement", "Independence", "Recognition", "Relationships", "Support", "Working Conditions")
education_levels <- c("Less than high school", "High school diploma", "Post-secondary certificate",
                      "Some college", "Associate's degree", "Bachelor's degree",
                      "Post-baccalaureate certificate", "Master's degree", "Post-master's certificate",
                      "First professional degree", "Doctoral degree", "Post-doctoral training")

# Median of medians with the middle half, for the range charts
pay_summary <- function(df, group) {
  df |>
    filter(!is.na({{ group }})) |>
    group_by(group = {{ group }}) |>
    summarise(n = n(), p25 = quantile(median_wage, .25), median = median(median_wage),
              p75 = quantile(median_wage, .75), .groups = "drop")
}

# ---- 1. Overview of the database (detailed O*NET-SOC codes, as O*NET publishes them) -----------------------
catalog_files <- c("Abilities" = "Abilities.txt", "Knowledge" = "Knowledge.txt", "Skills" = "Skills.txt",
                   "Work activities" = "Work Activities.txt", "Work context" = "Work Context.txt",
                   "Work styles" = "Work Styles.txt", "Work values" = "Work Values.txt",
                   "Interests (RIASEC)" = "Interests.txt", "Technology skills" = "Technology Skills.txt",
                   "Task statements" = "Task Statements.txt")
catalog <- imap(catalog_files, \(file, domain) {
  df <- raw(file)
  if (domain == "Interests (RIASEC)") df <- filter(df, scale_id == "OI")   # drop the high-point summary rows
  if (domain == "Work values")        df <- filter(df, scale_id == "EX")
  # if/else rather than case_when(), which would evaluate every branch (and look up missing columns)
  descriptors <- if (domain == "Technology skills") n_distinct(df$commodity_title)
                 else if (domain == "Task statements") NA_integer_
                 else n_distinct(df$element_name)
  tibble(domain, file, descriptors, occupations = n_distinct(df$o_net_soc_code), rows = nrow(df))
}) |> list_rbind()

job_zones_detail <- raw("Job Zones.txt") |> select(o_net_soc_code, job_zone)

interests_wide <- raw("Interests.txt") |>
  filter(scale_id == "OI") |>
  select(o_net_soc_code, element_name, data_value) |>
  pivot_wider(names_from = element_name, values_from = data_value)
first_interest <- raw("Interests.txt") |>
  filter(scale_id == "IH", element_name == "First Interest High-Point") |>
  transmute(o_net_soc_code, first_interest = riasec_types[as.integer(data_value)])

education_detail <- raw("Education, Training, and Experience.txt") |>
  filter(scale_id == "RL") |>
  group_by(o_net_soc_code) |> slice_max(data_value, n = 1, with_ties = FALSE) |> ungroup() |>
  transmute(o_net_soc_code, education_level = as.integer(category),
            education = education_levels[as.integer(category)])

occupation_rows <- raw("Occupation Data.txt") |>
  select(code = o_net_soc_code, title) |>
  inner_join(interests_wide, by = c("code" = "o_net_soc_code")) |>
  left_join(first_interest, by = c("code" = "o_net_soc_code")) |>
  left_join(job_zones_detail, by = c("code" = "o_net_soc_code")) |>
  left_join(education_detail, by = c("code" = "o_net_soc_code")) |>
  mutate(across(all_of(riasec_types), \(x) round(x, 2))) |>
  arrange(title)

overview <- list(
  catalog       = catalog,
  zones         = job_zones_detail |> count(zone = job_zone, name = "occupations"),
  interests     = first_interest |> count(interest = first_interest, name = "occupations", sort = TRUE),
  interest_zone = first_interest |>
    inner_join(job_zones_detail, by = "o_net_soc_code") |>
    count(interest = first_interest, zone = job_zone, name = "occupations") |>
    complete(interest = riasec_types, zone = 1:5, fill = list(occupations = 0)),
  education     = education_detail |> count(level = education_level, education, name = "occupations"),
  skills        = raw("Skills.txt") |> filter(scale_id == "IM") |>
    group_by(skill = element_name) |> summarise(mean_importance = round(mean(data_value), 2), .groups = "drop") |>
    arrange(desc(mean_importance)),
  hot_tech      = raw("Technology Skills.txt") |> filter(hot_technology == "Y") |>
    distinct(o_net_soc_code, example) |> count(technology = example, name = "occupations", sort = TRUE) |>
    slice_head(n = 15)
)

# ---- 2. Pay (7-character SOC codes, the level BLS reports at) ------------------------------------------------
pay <- occ |>
  group_by(soc) |>
  summarise(title = first(title),
            median_wage = if (all(is.na(median_wage))) NA_real_ else first(na.omit(median_wage)),
            .groups = "drop") |>
  filter(!is.na(median_wage))

job_zones_soc <- raw("Job Zones.txt") |> group_by(soc) |> summarise(job_zone = round(mean(job_zone)), .groups = "drop")

interest_soc <- raw("Interests.txt") |>
  filter(scale_id == "OI") |>
  group_by(soc, element_name) |> summarise(v = mean(data_value), .groups = "drop") |>
  group_by(soc) |> slice_max(v, n = 1, with_ties = FALSE) |> ungroup() |>
  select(soc, first_interest = element_name)

education_group <- \(level) case_when(level == 1 ~ "Less than high school", level == 2 ~ "High school diploma",
                                      level %in% 3:4 ~ "Certificate or some college", level == 5 ~ "Associate's degree",
                                      level %in% 6:7 ~ "Bachelor's degree", level %in% 8:9 ~ "Master's degree",
                                      level >= 10 ~ "Doctoral or professional")
education_soc <- raw("Education, Training, and Experience.txt") |>
  filter(scale_id == "RL") |>
  group_by(soc, category) |> summarise(pct = mean(data_value), .groups = "drop") |>
  group_by(soc) |> slice_max(pct, n = 1, with_ties = FALSE) |> ungroup() |>
  transmute(soc, education = education_group(category))

pay_info <- pay |> left_join(job_zones_soc, by = "soc") |> left_join(interest_soc, by = "soc") |>
  left_join(education_soc, by = "soc")

ratings <- bind_rows(mutate(skills, type = "Skill"), mutate(knowledge, type = "Knowledge")) |>
  group_by(soc, type, element_name) |> summarise(importance = mean(importance, na.rm = TRUE), .groups = "drop")

pay_cor <- ratings |>
  inner_join(pay, by = "soc") |>
  group_by(type, feature = element_name) |>
  summarise(r = round(cor(importance, median_wage, method = "spearman", use = "complete.obs"), 3),
            .groups = "drop") |>
  arrange(desc(r))

skill_names <- sort(unique(skills$element_name))
skill_matrix <- ratings |> filter(type == "Skill") |>
  select(soc, element_name, importance) |>
  pivot_wider(names_from = element_name, values_from = importance)
pay_points <- pay |> inner_join(skill_matrix, by = "soc")

education_order <- c("Less than high school", "High school diploma", "Certificate or some college",
                     "Associate's degree", "Bachelor's degree", "Master's degree", "Doctoral or professional")

pay_section <- list(
  education = pay_summary(pay_info, education) |> arrange(match(group, education_order)),
  zone      = pay_summary(pay_info, job_zone),
  interest  = pay_summary(pay_info, first_interest) |> arrange(desc(median)),
  cor       = pay_cor,
  points    = list(
    skills = skill_names,
    # compact rows: title, median wage, then one importance per skill in `skills` order
    rows = pmap(pay_points, \(...) { r <- list(...); list(t = r$title, w = r$median_wage,
                                                         v = round(unlist(r[skill_names]), 2)) })
  )
)

# ---- 3. Work values against task count and pay ---------------------------------------------------------------
tasks <- raw("Task Statements.txt") |> count(o_net_soc_code, soc, name = "tasks") |>
  group_by(soc) |> summarise(tasks = round(mean(tasks), 1), .groups = "drop")
work_values <- raw("Work Values.txt") |> filter(scale_id == "EX") |>
  group_by(soc, element_name) |> summarise(score = mean(data_value), .groups = "drop") |>
  pivot_wider(names_from = element_name, values_from = score)
wv <- work_values |> inner_join(tasks, by = "soc") |>
  left_join(select(pay, soc, title, median_wage), by = "soc") |>
  left_join(job_zones_soc, by = "soc") |>
  left_join(raw("Occupation Data.txt") |> filter(str_ends(o_net_soc_code, "\\.00")) |>
              select(soc, onet_title = title), by = "soc") |>
  mutate(title = coalesce(title, onet_title))

values_section <- list(
  cor = map(value_names, \(v) list(
    value = v,
    with_tasks = round(cor(wv$tasks, wv[[v]], method = "spearman"), 3),
    with_pay = round(cor(wv$median_wage, wv[[v]], method = "spearman", use = "complete.obs"), 3))),
  zone = wv |> filter(!is.na(job_zone)) |>
    pivot_longer(all_of(value_names), names_to = "value", values_to = "score") |>
    group_by(value, zone = job_zone) |> summarise(mean = round(mean(score), 2), occupations = n(), .groups = "drop"),
  points = list(values = value_names,
                rows = pmap(wv, \(...) { r <- list(...); list(t = r$title, tasks = r$tasks,
                                                              v = round(unlist(r[value_names]), 2)) }))
)

# ---- Write -----------------------------------------------------------------------------------------------------
insights <- list(
  meta = list(onet = onet_version, bls = "May 2024", built = format(Sys.Date()),
              occupations_with_pay = nrow(pay), occupations_with_values = nrow(wv)),
  overview = overview,
  occupations = occupation_rows,
  pay = pay_section,
  values = values_section
)

json <- toJSON(insights, dataframe = "rows", auto_unbox = TRUE, digits = NA, na = "null", null = "null")
writeLines(c("// Generated by R/08_insights_page_data.R -- do not edit by hand; re-run the script instead.",
             paste0("window.INSIGHTS = ", json, ";")),
           here("app", "insights-data.js"), useBytes = TRUE)

message("Wrote app/insights-data.js (", round(file.size(here("app", "insights-data.js")) / 1024), " KB): ",
        nrow(pay), " occupations with pay, ", nrow(wv), " with work values")
