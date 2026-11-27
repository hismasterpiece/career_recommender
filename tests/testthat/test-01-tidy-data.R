# test-01-tidy-data.R
# Checks the tidy tables from R/02_tidy_onet.R: right shape, valid keys, values on the documented scales.
# These catch upstream changes (a renamed O*NET column, a new BLS file layout) the night they happen.

test_that("occupations have unique, well-formed codes", {
  need_file("data", "tidy", "occupations.csv")
  occ <- read_tidy("occupations.csv")

  expect_gt(nrow(occ), 900)                                          # O*NET 29.3 has 1,016
  expect_false(any(duplicated(occ$o_net_soc_code)))
  expect_true(all(str_detect(occ$o_net_soc_code, "^\\d{2}-\\d{4}\\.\\d{2}$")))   # e.g. 15-1252.00
  expect_true(all(str_detect(occ$soc, "^\\d{2}-\\d{4}$")))                       # e.g. 15-1252
})

test_that("skills cover all 35 O*NET skills on their documented scales", {
  need_file("data", "tidy", "skills_long.csv")
  skills <- read_tidy("skills_long.csv")

  expect_equal(n_distinct(skills$element_name), 35)
  expect_true(all(between(skills$importance, 1, 5), na.rm = TRUE))   # importance scale 1-5
  expect_true(all(between(skills$level, 0, 7), na.rm = TRUE))        # level scale 0-7
  # one row per occupation and skill (no duplicated joins)
  expect_equal(nrow(distinct(skills, o_net_soc_code, element_name)), nrow(skills))
})

test_that("knowledge covers all 33 areas", {
  need_file("data", "tidy", "knowledge_long.csv")
  knowledge <- read_tidy("knowledge_long.csv")
  expect_equal(n_distinct(knowledge$element_name), 33)
  expect_true(all(between(knowledge$importance, 1, 5), na.rm = TRUE))
})

test_that("RIASEC interests have all six types on a 1-7 scale", {
  need_file("data", "tidy", "riasec_long.csv")
  riasec <- read_tidy("riasec_long.csv")

  expect_setequal(unique(riasec$riasec),
                  c("Realistic", "Investigative", "Artistic", "Social", "Enterprising", "Conventional"))
  expect_true(all(between(riasec$interest, 1, 7)))
})

test_that("every selected work-context element was found", {
  need_file("data", "tidy", "work_context_long.csv")
  ctx <- read_tidy("work_context_long.csv")

  # 21 elements are listed in context_keep in R/02_tidy_onet.R; a missing one means O*NET renamed it
  expect_equal(n_distinct(ctx$element_name), 21)
  expect_true(all(between(ctx$context, 1, 5)))
})

test_that("BLS wages joined to most occupations with plausible values", {
  need_file("data", "tidy", "occupation_master.csv")
  master <- read_tidy("occupation_master.csv")

  expect_true("median_wage" %in% names(master))                      # absent if the BLS download failed
  expect_gt(mean(!is.na(master$median_wage)), 0.9)                   # 973 of 1,016 matched in May 2024 data
  wages <- na.omit(master$median_wage)
  expect_true(all(wages > 15000 & wages < 400000))                   # annual USD
  expect_true(all(master$wage_source %in% c("detailed", "broad", NA)))
})
