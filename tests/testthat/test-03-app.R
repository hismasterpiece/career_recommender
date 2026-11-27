# test-03-app.R
# Checks the data embedded in app/index.html (the Career Options Finder) is complete and well formed.
# This test needs no downloads, so it runs even if the pipeline fails.

read_app_data <- function() {
  html <- readLines(here("app", "index.html"), warn = FALSE, encoding = "UTF-8")
  line <- html[str_detect(html, "^\\s*const DATA = ")]
  expect_length(line, 1)                                             # exactly one embedded data object
  json <- str_remove(str_remove(line, "^\\s*const DATA = "), ";\\s*$")
  jsonlite::fromJSON(json, simplifyVector = FALSE)
}

test_that("app data has 68 features with matching means and SDs", {
  data <- read_app_data()
  expect_length(data$features, 68)                                   # 35 skills + 33 knowledge areas
  expect_length(data$mean, 68)
  expect_length(data$sd, 68)
  expect_true(all(unlist(data$sd) > 0))
})

test_that("every app occupation is complete", {
  data <- read_app_data()
  occs <- data$occs
  expect_gt(length(occs), 700)

  codes <- map_chr(occs, "s")
  expect_false(any(duplicated(codes)))
  expect_true(all(str_detect(codes, "^\\d{2}-\\d{4}$")))
  expect_true(all(map_int(occs, \(o) length(o$v)) == 68))            # one rating per feature
  expect_true(all(map_lgl(occs, \(o) all(between(unlist(o$v), 0, 5)))))

  wages <- unlist(map(occs, "w"))                                    # NULL where BLS gives no median
  expect_true(all(wages > 15000 & wages < 400000))
})
