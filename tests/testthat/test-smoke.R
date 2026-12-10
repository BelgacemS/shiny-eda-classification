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
