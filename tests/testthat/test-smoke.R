testthat::local_edition(3)

test_that("the app builds and its server starts", {
  app <- shiny::shinyAppDir(test_path("..", ".."))
  expect_s3_class(app, "shiny.appobj")
  shiny::testServer(app, expect_true(TRUE))
})

test_that("the app page carries the readability stylesheet", {
  app <- shiny::shinyAppDir(test_path("..", ".."))
  page <- as.character(app$httpHandler(list(PATH_INFO = "/", REQUEST_METHOD = "GET",
                                            QUERY_STRING = "", rook.input = NULL))$content)
  expect_match(page, "line-height: 1.6", fixed = TRUE)
  expect_match(page, ".tab-content ol > li { margin-bottom: 10px; }", fixed = TRUE)
})

test_that("the list rules of the stylesheet leave the nav tabs alone", {
  rules <- regmatches(APP_CSS, gregexpr("[^{}]*\\{[^}]*margin-bottom: 10px;[^}]*\\}", APP_CSS))[[1]]
  selectors <- unlist(strsplit(sub("\\{.*", "", paste(rules, collapse = "")), ","))
  ul_selectors <- trimws(selectors[grepl("ul", selectors)])
  expect_gt(length(ul_selectors), 0)
  expect_true(all(grepl(":not(.nav)", ul_selectors, fixed = TRUE)))
  expect_match(APP_CSS, ".tab-content ul:not(.nav):not(.pagination),", fixed = TRUE)
})
