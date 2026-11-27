# test-02-results.R
# Checks the results written by R/03 to R/07: files exist, values are in range, and the main findings hold.
# A failure here means a change in the data or the code moved a result the write-up relies on.

test_that("candidate options cover both pilot qualifications with valid similarity", {
  need_file("output", "candidate_options_all.csv")
  opts <- read_output("candidate_options_all.csv")

  expect_setequal(unique(opts$qualification), c("Computer Science", "Medicine"))
  expect_true(all(between(opts$similarity, -1, 1)))                  # cosine similarity
  expect_true(all(opts$job_zone >= 4))                               # min_job_zone in R/04
  expect_true(any(opts$in_field) && any(!opts$in_field))             # both in-field and beyond-field options
})

test_that("logistic model beats the similarity-only baseline on held-out users", {
  need_file("output", "model_comparison.csv")
  cmp <- read_output("model_comparison.csv")

  expect_equal(nrow(cmp), 3)
  expect_true(all(between(cmp$AUC, 0, 1)))
  auc <- set_names(cmp$AUC, str_extract(cmp$model, "^[ABC]"))
  # R/06 documents AUC about 0.65 (A) vs 0.72 (C); allow for random variation
  expect_gt(auc[["C"]], auc[["A"]])
  expect_gt(auc[["C"]], 0.6)
})

test_that("model coefficients are finite", {
  need_file("output", "model_coefficients.csv")
  coefs <- read_output("model_coefficients.csv")
  expect_true(all(is.finite(coefs$estimate)))
})

test_that("pay correlations: thinking skills lead, values are valid", {
  need_file("output", "pay_correlations.csv")
  cor_pay <- read_output("pay_correlations.csv")

  expect_equal(nrow(cor_pay), 35 + 33)                               # every skill and knowledge area
  expect_true(all(between(cor_pay$spearman_r, -1, 1)))
  top5 <- cor_pay |> slice_max(spearman_r, n = 5) |> pull(element_name)
  expect_true("Critical Thinking" %in% top5)                         # strongest link in May 2024 data (0.77)
})

test_that("work values: six values, pay links stronger than task links", {
  need_file("output", "work_value_correlations.csv")
  wv <- read_output("work_value_correlations.csv")

  expect_setequal(wv$value, c("Achievement", "Independence", "Recognition",
                              "Relationships", "Support", "Working Conditions"))
  expect_true(all(between(wv$with_tasks, -1, 1)) && all(between(wv$with_pay, -1, 1)))
  expect_true(all(abs(wv$with_tasks) < 0.4))                         # the "fewer tasks" link stays weak
  expect_gt(max(wv$with_pay), 0.6)
})

test_that("every expected figure was saved and is not empty", {
  figures <- c("01_work_context_pilot", "02_riasec_pilot", "03_contact_vs_pay", "04_candidate_options",
               "05a_catalog", "05b_job_zones", "05c_first_interest", "05d_interest_by_zone",
               "05e_education", "05f_skills", "05g_hot_technologies", "06_model_comparison",
               "07a_pay_by_education", "07b_pay_by_job_zone", "07c_pay_correlations",
               "07d_top_skill_vs_pay", "07e_tasks_vs_work_values", "07f_work_value_correlations")
  paths <- here("output", "figures", paste0(figures, ".png"))
  expect_true(all(file.exists(paths)), info = paste("Missing:", paste(basename(paths[!file.exists(paths)]), collapse = ", ")))
  expect_true(all(file.size(paths[file.exists(paths)]) > 10000))     # a real plot, not a blank file
})
