# test-04-insights-page.R
# Checks app/insights-data.js (built by R/08_insights_page_data.R) has everything app/insights.html draws,
# and that both pages link to each other.

read_insights <- function() {
  path <- need_file("app", "insights-data.js")
  line <- readLines(path, warn = FALSE, encoding = "UTF-8")
  line <- line[str_detect(line, "^window\\.INSIGHTS = ")]
  expect_length(line, 1)
  jsonlite::fromJSON(str_remove(str_remove(line, "^window\\.INSIGHTS = "), ";\\s*$"), simplifyVector = FALSE)
}

test_that("insights data has every section the page draws", {
  d <- read_insights()
  expect_true(all(c("meta", "overview", "occupations", "pay", "values") %in% names(d)))
  expect_true(all(c("catalog", "zones", "interests", "interest_zone", "education", "skills", "hot_tech") %in% names(d$overview)))
  expect_length(d$pay$education, 7)                                  # grouped education levels
  expect_length(d$pay$zone, 5)
  expect_length(d$pay$interest, 6)
  expect_length(d$pay$cor, 35 + 33)
  expect_length(d$values$cor, 6)
  expect_gt(length(d$occupations), 900)
})

test_that("scatter rows line up with their column lists", {
  d <- read_insights()
  n_skills <- length(d$pay$points$skills)
  expect_equal(n_skills, 35)
  expect_true(all(map_int(d$pay$points$rows, \(r) length(r$v)) == n_skills))
  expect_true(all(map_dbl(d$pay$points$rows, "w") > 15000))
  expect_true(all(map_int(d$values$points$rows, \(r) length(r$v)) == 6))
})

test_that("the two pages link to each other", {
  finder   <- paste(readLines(here("app", "index.html"), warn = FALSE), collapse = "\n")
  insights <- paste(readLines(here("app", "insights.html"), warn = FALSE), collapse = "\n")
  expect_match(finder, 'href="insights.html"', fixed = TRUE)
  expect_match(insights, 'href="index.html"', fixed = TRUE)
  expect_match(insights, 'src="insights-data.js"', fixed = TRUE)
})
