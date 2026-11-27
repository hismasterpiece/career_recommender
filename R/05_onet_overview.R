
# A descriptive tour of the O*NET database: what it contains and how occupations are spread
# across preparation levels, interests, education, skills and technologies.
#
# All files are read straight from the raw O*NET text files, so this script can run right after 01.

library(tidyverse)
library(here)
library(fs)
library(scales)

# ---- Locate and read the raw O*NET files ---------------------------------------------------------
# Same pattern as 02_tidy_onet.R: find the unzipped db_<version>_text folder in data/raw.
onet_dir <- dir_ls(here("data", "raw"), type = "directory", regexp = "db_.*_text$")[1]
stopifnot("Run 01_download_data.R first: no O*NET folder in data/raw" = !is.na(onet_dir))
onet_version <- str_extract(path_file(onet_dir), "\\d+_\\d+") |> str_replace("_", ".")
message("Using O*NET ", onet_version, " from ", onet_dir)

# O*NET text files are tab-separated; clean_names() turns "O*NET-SOC Code" into o_net_soc_code.
read_onet <- function(file) {
  read_tsv(path(onet_dir, file), show_col_types = FALSE, na = c("", "n/a", "NA")) |>
    janitor::clean_names()
}

occupations <- read_onet("Occupation Data.txt")
job_zones   <- read_onet("Job Zones.txt")
interests   <- read_onet("Interests.txt")
skills      <- read_onet("Skills.txt")
tech        <- read_onet("Technology Skills.txt")
education   <- read_onet("Education, Training, and Experience.txt")

dir_create(here("output", "figures"))
caption_src <- paste0("Source: O*NET ", onet_version, " database (onetcenter.org)")

# The six Holland (RIASEC) interest types, in their conventional order.
# In the IH scale, the "First Interest High-Point" value is a number 1-6 that indexes this vector.
riasec_types <- c("Realistic", "Investigative", "Artistic", "Social", "Enterprising", "Conventional")

# A shared, quiet theme so all figures look like one set
theme_overview <- theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(),
        plot.title.position = "plot",
        plot.caption = element_text(colour = "grey40"))

# ---- 1. What the database describes ----------------------------------------------------------------
# For each main table: how many descriptors (rated elements) and how many occupations it covers.
# This is the quickest answer to "what data does O*NET have?".
catalog_files <- c(
  "Abilities"          = "Abilities.txt",
  "Knowledge"          = "Knowledge.txt",
  "Skills"             = "Skills.txt",
  "Work activities"    = "Work Activities.txt",
  "Work context"       = "Work Context.txt",
  "Work styles"        = "Work Styles.txt",
  "Work values"        = "Work Values.txt",
  "Interests (RIASEC)" = "Interests.txt"
)

catalog <- imap(catalog_files, \(file, domain) {
  df <- read_onet(file)
  # Interests and Work Values also hold three "High-Point" rows (scale IH) that summarise the
  # real scores; keep only the scores themselves (OI for interests, EX for work values)
  if (domain == "Interests (RIASEC)") df <- filter(df, scale_id == "OI")
  if (domain == "Work values")        df <- filter(df, scale_id == "EX")
  tibble(domain      = domain,
         descriptors = n_distinct(df$element_name),
         occupations = n_distinct(df$o_net_soc_code),
         rows        = nrow(df))
}) |> list_rbind()

print(catalog)

p_catalog <- ggplot(catalog, aes(descriptors, fct_reorder(domain, descriptors))) +
  geom_col(fill = "#2b6c8f") +
  geom_text(aes(label = descriptors), hjust = -0.2, size = 3.5) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "What O*NET rates for every occupation",
       subtitle = "Number of descriptors in each domain",
       x = "Descriptors", y = NULL, caption = caption_src) +
  theme_overview

ggsave(here("output", "figures", "05a_catalog.png"), p_catalog, width = 8, height = 4.5, dpi = 200)

# ---- 2. Occupations by Job Zone --------------------------------------------------------------------
# Job Zone = how much preparation a job needs, 1 (little or none) to 5 (extensive, often graduate study).
zone_labels <- c("1" = "1 Little or none", "2" = "2 Some", "3" = "3 Medium",
                 "4" = "4 Considerable", "5" = "5 Extensive")

zone_counts <- job_zones |>
  count(job_zone, name = "occupations") |>
  mutate(label = zone_labels[as.character(job_zone)],
         share = occupations / sum(occupations))

p_zones <- ggplot(zone_counts, aes(occupations, fct_rev(label))) +
  geom_col(fill = "#2b6c8f") +
  geom_text(aes(label = paste0(occupations, " (", percent(share, 1), ")")), hjust = -0.1, size = 3.5) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(title = "How much preparation do occupations need?",
       x = "Occupations", y = "Job Zone", caption = caption_src) +
  theme_overview

ggsave(here("output", "figures", "05b_job_zones.png"), p_zones, width = 8, height = 4, dpi = 200)

# ---- 3. First interest (RIASEC) and its link to Job Zone ---------------------------------------------
# Each occupation's strongest interest type comes from the IH scale ("First Interest High-Point").
first_interest <- interests |>
  filter(scale_id == "IH", element_name == "First Interest High-Point") |>
  transmute(o_net_soc_code, interest = riasec_types[as.integer(data_value)])

interest_zone <- first_interest |>
  inner_join(select(job_zones, o_net_soc_code, job_zone), by = "o_net_soc_code") |>
  count(interest, job_zone, name = "occupations") |>
  # complete() adds zero rows so empty cells still appear in the heatmap
  complete(interest = riasec_types, job_zone = 1:5, fill = list(occupations = 0)) |>
  mutate(interest = factor(interest, levels = rev(riasec_types)))

p_interest <- first_interest |>
  count(interest, name = "occupations") |>
  ggplot(aes(occupations, fct_reorder(interest, occupations))) +
  geom_col(fill = "#2b6c8f") +
  geom_text(aes(label = occupations), hjust = -0.2, size = 3.5) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Most occupations are Realistic (hands-on) first",
       subtitle = "Occupations by their strongest Holland interest type",
       x = "Occupations", y = NULL, caption = caption_src) +
  theme_overview

ggsave(here("output", "figures", "05c_first_interest.png"), p_interest, width = 8, height = 4, dpi = 200)

p_heat <- ggplot(interest_zone, aes(factor(job_zone), interest, fill = occupations)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  geom_text(aes(label = occupations, colour = occupations > max(occupations) * 0.55), size = 3.5,
            show.legend = FALSE) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey15")) +
  scale_fill_gradient(low = "#eef4f8", high = "#1b4f6e") +
  labs(title = "Interest type shifts with preparation level",
       subtitle = "Realistic jobs cluster in low Job Zones; Investigative and Social jobs in Zone 5",
       x = "Job Zone", y = NULL, fill = "Occupations", caption = caption_src) +
  theme_minimal(base_size = 11) + theme(panel.grid = element_blank(), plot.title.position = "plot")

ggsave(here("output", "figures", "05d_interest_by_zone.png"), p_heat, width = 8, height = 4.5, dpi = 200)

# ---- 4. Typical required education ------------------------------------------------------------------
# The RL scale gives, for each occupation, the % of workers reporting each of 12 education levels.
# We take the level with the highest % as the occupation's "typical" requirement.
education_levels <- c("Less than high school", "High school diploma", "Post-secondary certificate",
                      "Some college", "Associate's degree", "Bachelor's degree",
                      "Post-baccalaureate certificate", "Master's degree", "Post-master's certificate",
                      "First professional degree", "Doctoral degree", "Post-doctoral training")

typical_education <- education |>
  filter(scale_id == "RL") |>
  group_by(o_net_soc_code) |>
  slice_max(data_value, n = 1, with_ties = FALSE) |>   # most-reported level per occupation
  ungroup() |>
  mutate(education = factor(education_levels[as.integer(category)], levels = education_levels))

p_edu <- typical_education |>
  count(education, name = "occupations") |>
  ggplot(aes(occupations, fct_rev(education))) +
  geom_col(fill = "#2b6c8f") +
  geom_text(aes(label = occupations), hjust = -0.2, size = 3.5) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "High school and bachelor's degrees are the most common requirements",
       subtitle = paste0("Most-reported education level, ", nrow(typical_education), " rated occupations"),
       x = "Occupations", y = NULL, caption = caption_src) +
  theme_overview

ggsave(here("output", "figures", "05e_education.png"), p_edu, width = 8, height = 5, dpi = 200)

# ---- 5. Which skills matter everywhere, and which separate occupations -------------------------------
# Mean importance (IM, 1-5) shows what is common; the standard deviation shows what varies.
# For a recommender, high-variation skills are the useful ones: they tell occupations apart.
skill_summary <- skills |>
  filter(scale_id == "IM") |>
  group_by(skill = element_name) |>
  summarise(mean_importance = mean(data_value, na.rm = TRUE),
            sd_importance   = sd(data_value, na.rm = TRUE),
            occupations     = n(), .groups = "drop")

p_skills <- ggplot(skill_summary, aes(mean_importance, sd_importance)) +
  geom_point(colour = "#2b6c8f", size = 2.5) +
  ggrepel::geom_text_repel(aes(label = skill), size = 3, max.overlaps = 20, colour = "grey20") +
  labs(title = "Communication skills matter everywhere; technical skills set jobs apart",
       subtitle = "Each point is one of the 35 O*NET skills, across all rated occupations",
       x = "Mean importance (1-5)", y = "Spread across occupations (SD)", caption = caption_src) +
  theme_minimal(base_size = 11) + theme(plot.title.position = "plot")

ggsave(here("output", "figures", "05f_skills.png"), p_skills, width = 10, height = 7, dpi = 200)

# ---- 6. Hot technologies ---------------------------------------------------------------------------------
# "Hot" technologies are the software most often named in employer job postings.
hot_tech <- tech |>
  filter(hot_technology == "Y") |>
  distinct(o_net_soc_code, example) |>              # count each occupation once per technology
  count(example, name = "occupations", sort = TRUE) |>
  slice_head(n = 15)

p_tech <- ggplot(hot_tech, aes(occupations, fct_reorder(example, occupations))) +
  geom_col(fill = "#2b6c8f") +
  geom_text(aes(label = occupations), hjust = -0.2, size = 3.5) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Office software is listed almost everywhere",
       subtitle = "Top 15 hot technologies by number of occupations that list them",
       x = "Occupations", y = NULL, caption = caption_src) +
  theme_overview

ggsave(here("output", "figures", "05g_hot_technologies.png"), p_tech, width = 8, height = 5, dpi = 200)

# ---- Save a one-row-per-occupation summary for later scripts or the write-up ----------------------------
overview <- occupations |>
  select(o_net_soc_code, title) |>
  left_join(select(job_zones, o_net_soc_code, job_zone), by = "o_net_soc_code") |>
  left_join(first_interest, by = "o_net_soc_code") |>
  left_join(select(typical_education, o_net_soc_code, education), by = "o_net_soc_code")

write_csv(overview, here("output", "onet_overview_summary.csv"))

# ---- Console summary --------------------------------------------------------------------------------------
cat("\nOccupations in O*NET", onet_version, ":", nrow(occupations),
    "\nWith a Job Zone:", nrow(job_zones),
    "\nWith interest ratings:", nrow(first_interest),
    "\nWith education ratings:", nrow(typical_education), "\n")
message("Saved figures 05a-05g in output/figures/ and output/onet_overview_summary.csv")
