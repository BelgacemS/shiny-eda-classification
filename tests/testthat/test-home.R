test_that("the home tab comes first and opens with the app", {
  app <- shiny::shinyAppDir(test_path("..", ".."))
  page <- as.character(app$httpHandler(list(PATH_INFO = "/", REQUEST_METHOD = "GET",
                                            QUERY_STRING = "", rook.input = NULL))$content)
  tabs <- regmatches(page, gregexpr('data-value="[^"]+"', page))[[1]]
  expect_equal(sub('data-value="([^"]+)"', "\\1", tabs[1]), "Accueil")
  expect_match(page, '<li class="active">\\s*<a href="#[^"]+" data-toggle="tab" data-bs-toggle="tab" data-value="Accueil"',
               perl = TRUE)
})

test_that("the home tab explains each tab in order and how to try the app", {
  html <- as.character(home_ui())
  steps <- c("Données :", "Prétraitement :", "Exploration :", "Modélisation :")
  at <- vapply(steps, function(s) regexpr(s, html, fixed = TRUE)[1], numeric(1))
  expect_true(all(at > 0))
  expect_false(is.unsorted(at))
  for (text in c("Pour commencer", "Charger l'échantillon BAAC", "Refaire les modèles dans l'app",
                 "Étude de cas", "Non supervisé", "sous-onglet Univariée", "« Entraîner »",
                 "« Évaluer sur le test »", "présente l'analyse de ces accidents")) {
    expect_match(html, text, fixed = TRUE)
  }
  h3 <- regmatches(html, gregexpr("(?<=<h3>)[^<]+(?=</h3>)", html, perl = TRUE))[[1]]
  expect_equal(h3, c("Les étapes, dans l'ordre des onglets", "Pour commencer", "L'étude de cas"))
})

test_that("tab 1 no longer carries the welcome block", {
  expect_false(grepl("Bienvenue", as.character(mod_data_ui("data")), fixed = TRUE))
  expect_false(exists("welcome_panel"))
})
