# Bonus B2: normed PCA in 1/n and k-means. Expected values are computed by
# hand or with formulas written here, never with the functions under test.

three_blobs <- function(sizes = c(50, 30, 20), seed = 3) {
  withr::local_seed(seed)
  centres <- rbind(c(0, 0, 0), c(10, 0, 5), c(0, 10, -5))
  truth <- rep(seq_along(sizes), sizes)
  x <- centres[truth, ] + matrix(rnorm(3 * sum(sizes), sd = 0.5), ncol = 3)
  colnames(x) <- c("a", "b", "c")
  list(x = x, truth = truth)
}

test_that("standardize_1n centres and reduces with the 1/n standard deviation", {
  x <- cbind(u = c(1, 2, 3, 4, 10), v = c(-2, 0, 0, 1, 6))
  z <- standardize_1n(x)
  expect_equal(colSums(z) / 5, c(u = 0, v = 0))
  expect_equal(colSums(z^2) / 5, c(u = 1, v = 1))
  # u: mean 4, 1/n variance (9 + 4 + 1 + 0 + 36) / 5 = 10.
  expect_equal(unname(z[1, "u"]), -3 / sqrt(10))
})

test_that("pca_1n matches a small example computed by hand", {
  # x = 1..4, y = (2, 1, 4, 3): 1/n variances 1.25, 1/n covariance 0.75, r = 0.6.
  # Eigenvalues of R: 1 + r = 1.6 and 1 - r = 0.4, inertia 80 % and 20 %.
  x <- cbind(x = c(1, 2, 3, 4), y = c(2, 1, 4, 3))
  pca <- pca_1n(x)
  expect_equal(pca$eigen$eigenvalue, c(1.6, 0.4))
  expect_equal(pca$eigen$inertia_pct, c(80, 20))
  expect_equal(pca$eigen$cumulative_pct, c(80, 100))
  # Axis 1 = (z_x + z_y) / sqrt(2) up to its sign; first row z = (-1.5, -0.5) / sqrt(1.25).
  expect_equal(abs(unname(pca$scores[1, 1])), 2 / sqrt(1.25) / sqrt(2))
  # Correlation of each variable with axis 1: sqrt((1 + r) / 2) = sqrt(0.8).
  expect_equal(abs(unname(pca$correlations[, 1])), rep(sqrt(0.8), 2))
})

test_that("pca_1n eigenvalues sum to p and the scores have the 1/n variance of their axis", {
  withr::local_seed(5)
  n <- 200
  x <- cbind(a = rnorm(n), b = rnorm(n), c = rnorm(n))
  x[, "b"] <- x[, "a"] + 0.5 * x[, "b"]
  pca <- pca_1n(x)
  expect_equal(sum(pca$eigen$eigenvalue), 3)
  expect_equal(sum(pca$eigen$inertia_pct), 100)
  expect_true(all(diff(pca$eigen$eigenvalue) <= 0))
  # Independent route: eigenvalues of the 1/n correlation matrix written by hand.
  centred <- sweep(x, 2, colMeans(x))
  z <- sweep(centred, 2, sqrt(colMeans(centred^2)), "/")
  expect_equal(pca$eigen$eigenvalue, eigen(crossprod(z) / n, symmetric = TRUE)$values)
  # Variance in 1/n of each score column equals its eigenvalue (fails with prcomp's n - 1 reduction).
  score_var <- colMeans(sweep(pca$scores, 2, colMeans(pca$scores))^2)
  expect_equal(unname(score_var), pca$eigen$eigenvalue)
  # The correlation circle holds the correlations of the variables with the axes.
  r <- function(u, v) sum((u - mean(u)) * (v - mean(v))) / sqrt(sum((u - mean(u))^2) * sum((v - mean(v))^2))
  for (j in 1:3) for (k in 1:3) {
    expect_equal(unname(pca$correlations[j, k]), r(x[, j], pca$scores[, k]))
  }
})

test_that("kmeans_fit finds separated groups, numbers them by size and keeps the shared seed", {
  blobs <- three_blobs()
  z <- standardize_1n(blobs$x)
  set.seed(42)
  before <- .Random.seed
  fit <- kmeans_fit(z, 3, nstart = 5, seed = 7)
  expect_identical(.Random.seed, before)
  # Each true blob is exactly one group, the largest blob being "Groupe 1".
  tab <- table(blobs$truth, fit$cluster)
  expect_equal(unname(diag(tab)), c(50, 30, 20))
  expect_equal(sum(tab), sum(diag(tab)))
  expect_identical(fit$cluster, kmeans_fit(z, 3, nstart = 5, seed = 7)$cluster)
  expect_equal(levels(fit$cluster), paste("Groupe", 1:3))
  expect_lt(fit$within_ss, fit$total_ss)
})

test_that("group labels do not depend on the seed when the partition is the same", {
  blobs <- three_blobs()
  z <- standardize_1n(blobs$x)
  # With several starts every seed reaches the same partition (with nstart = 1,
  # seeds 4 and 5 stop in a local optimum on these data).
  labels <- lapply(1:5, function(seed) kmeans_fit(z, 3, nstart = 10, seed = seed)$cluster)
  for (l in labels[-1]) expect_identical(l, labels[[1]])
  # The raw labels of kmeans() do change with the seed: the renumbering is what makes them stable.
  raw <- lapply(1:5, function(seed) withr::with_seed(seed, stats::kmeans(z, 3, nstart = 10)$cluster))
  expect_false(all(vapply(raw[-1], identical, logical(1), raw[[1]])))
})

test_that("choose_k gives the elbow and the silhouette, with a hand-computed silhouette", {
  # Points 0, 1, 10, 11 in two groups: s(0) = 1 - 1 / 10.5, s(1) = 1 - 1 / 9.5, symmetric.
  tiny <- choose_k(matrix(c(0, 1, 10, 11)), k_max = 2, nstart = 5)
  expect_equal(tiny$table$silhouette[2], mean(c(1 - 1 / 10.5, 1 - 1 / 9.5, 1 - 1 / 9.5, 1 - 1 / 10.5)))
  expect_true(is.na(tiny$table$silhouette[1]))
  expect_equal(tiny$table$within_pct[1], 100)

  blobs <- three_blobs()
  res <- choose_k(standardize_1n(blobs$x), k_max = 6, nstart = 5)
  expect_equal(res$table$k, 1:6)
  expect_equal(res$table$k[which.max(res$table$silhouette)], 3)
  expect_true(all(diff(res$table$within_pct) < 1e-8))
  expect_equal(res$n, 100)
})

test_that("choose_k works on a fixed sample of rows above the sample size", {
  withr::local_seed(9)
  z <- matrix(rnorm(3000 * 2), ncol = 2)
  a <- choose_k(z, k_max = 3, sample_size = 500, nstart = 2, seed = 4)
  b <- choose_k(z, k_max = 3, sample_size = 500, nstart = 2, seed = 4)
  expect_equal(a$n, 500)
  expect_identical(a$table, b$table)
  # k_max is capped by the number of distinct rows.
  expect_equal(nrow(choose_k(matrix(c(1, 1, 2, 2, 3)), k_max = 8, nstart = 2)$table), 2)
})

test_that("cluster_profiles gives sizes, shares and 1/n means of the analysis variables", {
  x <- cbind(q = c(1, 2, 3, 10, 20, 30), r = c(0, 0, 3, 1, 1, 1))
  cluster <- factor(c("Groupe 1", "Groupe 1", "Groupe 1", "Groupe 2", "Groupe 2", "Groupe 2"))
  prof <- cluster_profiles(x, cluster)
  expect_equal(prof$group, c("Groupe 1", "Groupe 2"))
  expect_equal(prof$n, c(3, 3))
  expect_equal(prof$share_pct, c(50, 50))
  expect_equal(prof$q, c(2, 20))
  expect_equal(prof$r, c(1, 1))
})

test_that("the default selection leaves out quanti columns with half of their values missing", {
  data <- data.frame(a = c(1, 2, 3, 4), b = c(1, NA, NA, 4), c = c(NA, NA, NA, 1), g = c("x", "y", "x", "y"))
  types <- c(a = "quanti", b = "quanti", c = "quanti", g = "quali")
  expect_equal(default_unsupervised_vars(data, types), "a")
})

test_that("a column that becomes quanti joins the selection, the user's choices stay", {
  data <- data.frame(a = c(1, 2, 3, 4), b = c(4, 3, 2, 1), c = c(1, 5, 2, 8),
                     d = c(NA, NA, NA, 1), g = c("x", "y", "x", "y"))
  before <- c(a = "quanti", b = "quanti", c = "quali", d = "quali", g = "quali")
  after <- c(a = "quanti", b = "quanti", c = "quanti", d = "quanti", g = "quali")
  # First update: the default rule.
  expect_equal(unsupervised_selection(NULL, NULL, data, before), c("a", "b"))
  # b left out by the user stays out; c, now quanti, joins; d, 75 % missing, does not.
  expect_equal(unsupervised_selection("a", c("a", "b"), data, after), c("a", "c"))
  # Same types: the selection is kept as is.
  expect_equal(unsupervised_selection("b", c("a", "b", "c", "d"), data, after), "b")
  # A selection that already holds a new column does not list it twice.
  expect_equal(unsupervised_selection("c", c("a", "b"), data, after), "c")
  # A column no longer quanti leaves the selection.
  expect_equal(unsupervised_selection(c("a", "c"), c("a", "b", "c", "d"), data, before), "a")
  # Nothing left: back to the default.
  expect_equal(unsupervised_selection(character(0), c("a", "b", "c", "d"), data, after), c("a", "b", "c"))
  expect_equal(unsupervised_selection("g", c("a", "b"), data, before), c("a", "b"))
})

test_that("the module adds a column that became quanti to the selection it sends", {
  sent <- list()
  testthat::local_mocked_bindings(
    updateSelectizeInput = function(session, inputId, ..., selected = NULL) {
      if (inputId == "vars") sent[[length(sent) + 1]] <<- selected
    },
    .package = "shiny"
  )
  data <- data.frame(a = c(1, 2, 3, 4), b = c(4, 3, 2, 1), v = c("1,5", "2,5", "0,5", "3,5"))
  ds <- shiny::reactiveVal(make_dataset(data, c(a = "quanti", b = "quanti", v = "quali")))
  shiny::testServer(mod_unsupervised_server, args = list(dataset_clean = ds), {
    session$flushReact()
    expect_equal(sent[[length(sent)]], c("a", "b"))
    session$setInputs(vars = "a")
    # Decimal mark switched to the comma in tab 1: v is read as a number.
    data$v <- c(1.5, 2.5, 0.5, 3.5)
    ds(make_dataset(data, c(a = "quanti", b = "quanti", v = "quanti")))
    session$flushReact()
    expect_equal(sent[[length(sent)]], c("a", "v"))
  })
})

test_that("unsupervised_data keeps the complete cases of non-constant quanti columns", {
  data <- data.frame(x = c(1, 2, NA, 4, 5), y = c(2, 2, 2, 2, 2), z = c(5, 3, 1, NA, 0),
                     g = factor(c("a", "b", "a", "b", "a")))
  types <- c(x = "quanti", y = "quanti", z = "quanti", g = "quali")
  u <- unsupervised_data(data, types, c("x", "y", "z", "g"))
  expect_equal(colnames(u$x), c("x", "z"))
  expect_equal(u$rows, c(1, 2, 5))
  expect_equal(u$dropped, "y")
  expect_equal(u$n_excluded, 2)
  expect_equal(u$missing_pct, c(x = 20, y = 0, z = 20))
  # No complete row: nothing is called constant.
  none <- unsupervised_data(data.frame(x = c(1, NA), z = c(NA, 2)), c(x = "quanti", z = "quanti"), c("x", "z"))
  expect_equal(nrow(none$x), 0)
  expect_equal(none$dropped, character(0))
})

test_that("the unsupervised module runs on a button, crosses groups and clears on new data", {
  blobs <- three_blobs()
  make <- function(x) make_dataset(
    data.frame(x, kind = factor(c("p", "q", "r")[blobs$truth]), noise = factor(rep(c("u", "v"), 50))),
    c(a = "quanti", b = "quanti", c = "quanti", kind = "quali", noise = "quali"))
  ds <- shiny::reactiveVal(make(blobs$x))
  shiny::testServer(mod_unsupervised_server, args = list(dataset_clean = ds), {
    session$setInputs(vars = c("a", "b", "c"), k = 3, nstart = 5, seed = 1)
    expect_null(result())
    session$setInputs(run = 1)
    expect_match(output$info, "100 lignes complètes sur 3 variables, 0 ligne exclue")
    expect_match(output$eigen, "Axe 3")
    session$setInputs(axis_x = "Axe 1", axis_y = "Axe 2", colour = CLUSTER_COLUMN, cross = "kind")
    expect_match(output$profiles, "Groupe 3")
    expect_false(grepl("kind", output$profiles))
    expect_match(output$cross_indices, "100 cas complets. χ² = 200,0, C de Cramér = 1,000.")
    session$setInputs(cross = "noise")
    expect_match(output$cross_indices, "C de Cramér")
    session$setInputs(cross = "a")
    expect_match(output$cross_indices, "Rapport de corrélation c = ")
    expect_match(output$elbow_note, "Silhouette la plus haute pour k = 3")
    for (plot in c("scree", "circle", "individuals", "elbow")) expect_false(is.null(output[[plot]]))
    session$setInputs(axis_y = "Axe 1")
    expect_error(output$circle, "deux axes différents")

    # One quanti variable: a planned message.
    session$setInputs(vars = "a", run = 2)
    expect_error(output$info, "au moins deux variables quantitatives")
    # The message is shown once: the other outputs stop silently.
    expect_error(output$eigen, class = "shiny.silent.error")
    # Too many groups for the distinct rows.
    session$setInputs(vars = c("a", "b"), k = 10, run = 3)
    expect_no_error(output$info)
    session$setInputs(k = 0, run = 4)
    expect_error(output$info, "Réglages invalides")

    # New data clear the groups of the previous file.
    session$setInputs(k = 3, run = 5)
    expect_no_error(output$info)
    ds(make(blobs$x + 1))
    session$flushReact()
    expect_null(result())
  })
})

test_that("the module says which variables leave no complete row", {
  data <- data.frame(a = c(1, 2, NA, NA), b = c(NA, NA, 3, 4), c = c(1, 2, 3, 4))
  ds <- make_dataset(data, c(a = "quanti", b = "quanti", c = "quanti"))
  shiny::testServer(mod_unsupervised_server, args = list(dataset_clean = shiny::reactive(ds)), {
    session$setInputs(vars = c("a", "b", "c"), k = 2, nstart = 1, seed = 1, run = 1)
    expect_error(output$info, "Aucune ligne n'est complète.*a 50 %, b 50 %, c 0 %")
  })
})

test_that("tab 4 holds the supervised and unsupervised sub-tabs", {
  html <- htmltools::renderTags(mod_model_ui("model"))$html
  expect_match(html, "Supervisé")
  expect_match(html, "Non supervisé")
  expect_match(html, 'id="model-unsupervised-run"')
  expect_match(html, 'id="model-train"')
})

blob_rows <- function(centres, sizes, seed = 3) {
  withr::local_seed(seed)
  truth <- rep(seq_along(sizes), sizes)
  x <- centres[truth, , drop = FALSE] + matrix(rnorm(ncol(centres) * sum(sizes), sd = 0.3), ncol = ncol(centres))
  colnames(x) <- letters[seq_len(ncol(x))]
  list(x = x, truth = truth)
}

test_that("tied groups are numbered by their first row, whatever the seed", {
  # Blob 1 (30 rows, first), blob 2 (40 rows), blob 3 (30 rows).
  b <- blob_rows(rbind(c(0, 0), c(10, 0), c(0, 10)), c(30, 40, 30))
  z <- standardize_1n(b$x)
  for (seed in 1:6) {
    fit <- kmeans_fit(z, 3, nstart = 5, seed = seed)
    expect_equal(as.character(fit$cluster[c(1, 31, 71)]), c("Groupe 2", "Groupe 1", "Groupe 3"))
  }
})

test_that("choose_k leaves the shared random state untouched", {
  withr::local_seed(1)
  z <- matrix(rnorm(600), ncol = 2)
  set.seed(42)
  before <- .Random.seed
  choose_k(z, k_max = 3, sample_size = 100, nstart = 2, seed = 4)
  expect_identical(.Random.seed, before)
})

test_that("the silhouette is a mean, checked on an asymmetric example", {
  # 0, 1, 2 | 10: s(0) = 1 - 1.5 / 10, s(1) = 1 - 1 / 9, s(2) = 1 - 1.5 / 8, s(10) = 0 (singleton).
  res <- choose_k(matrix(c(0, 1, 2, 10)), k_max = 2, nstart = 5)
  expect_equal(res$table$silhouette[2], mean(c(1 - 1.5 / 10, 1 - 1 / 9, 1 - 1.5 / 8, 0)))
})

test_that("the module computes the elbow for k = 1 to 8 on 2 000 rows and thins the plane to 3 000 points", {
  b <- blob_rows(rbind(c(0, 0, 0), c(10, 0, 5), c(0, 10, -5)), c(2000, 1000, 500))
  ds <- make_dataset(data.frame(b$x), c(a = "quanti", b = "quanti", c = "quanti"))
  shiny::testServer(mod_unsupervised_server, args = list(dataset_clean = shiny::reactive(ds)), {
    session$setInputs(vars = c("a", "b", "c"), k = 3, nstart = 2, seed = 1, run = 1)
    expect_equal(result()$elbow$table$k, 1:8)
    expect_match(output$elbow_note, "Calculés sur 2 000 lignes")
    session$setInputs(axis_x = "Axe 1", axis_y = "Axe 2", colour = CLUSTER_COLUMN)
    expect_no_error(output$individuals)
    expect_match(output$individuals_note, "Affichage de 3 000 lignes")
  })
})

test_that("profiles and crossing use the complete rows when some rows are excluded", {
  b <- blob_rows(rbind(c(0, 0, 0), c(10, 0, 5), c(0, 10, -5)), c(50, 30, 20))
  x <- b$x
  x[c(1:10, 51:55), "a"] <- NA
  data <- data.frame(x, kind = factor(c("p", "q", "r")[b$truth]))
  ds <- make_dataset(data, c(a = "quanti", b = "quanti", c = "quanti", kind = "quali"))
  shiny::testServer(mod_unsupervised_server, args = list(dataset_clean = shiny::reactive(ds)), {
    session$setInputs(vars = c("a", "b", "c"), k = 3, nstart = 5, seed = 1, run = 1)
    session$setInputs(axis_x = "Axe 1", axis_y = "Axe 2", colour = CLUSTER_COLUMN, cross = "kind")
    expect_match(output$cross_indices, "85 cas complets. χ² = 170,0, C de Cramér = 1,000.")
    keep <- stats::complete.cases(x)
    expect_equal(result()$profiles$b, as.vector(tapply(x[keep, "b"], b$truth[keep], function(v) sum(v) / length(v))))
    session$setInputs(cross = "b")
    expect_match(output$cross_table, "Moyenne")
    expect_match(output$cross_indices, "Rapport de corrélation c = ")
  })
})

test_that("too few distinct rows and out of range settings give a message", {
  data <- data.frame(a = rep(c(1, 2, 3), 10), b = rep(c(5, 1, 2), 10))
  ds <- make_dataset(data, c(a = "quanti", b = "quanti"))
  shiny::testServer(mod_unsupervised_server, args = list(dataset_clean = shiny::reactive(ds)), {
    session$setInputs(vars = c("a", "b"), k = 3, nstart = 2, seed = 1, run = 1)
    expect_error(output$info, "plus de 3 lignes distinctes")
    session$setInputs(k = 11, run = 2)
    expect_error(output$info, "Réglages invalides")
    # A valid run first, so that the message below cannot be the previous one.
    session$setInputs(k = 2, nstart = 2, run = 3)
    expect_no_error(output$info)
    session$setInputs(nstart = 0, run = 4)
    expect_error(output$info, "Réglages invalides")
  })
})

test_that("the module passes the chosen seed and nstart to the k-means", {
  withr::local_seed(11)
  x <- matrix(rnorm(400 * 3), ncol = 3, dimnames = list(NULL, c("a", "b", "c")))
  ds <- make_dataset(data.frame(x), c(a = "quanti", b = "quanti", c = "quanti"))
  z <- standardize_1n(x)
  shiny::testServer(mod_unsupervised_server, args = list(dataset_clean = shiny::reactive(ds)), {
    for (seed in c(2, 5)) {
      session$setInputs(vars = c("a", "b", "c"), k = 5, nstart = 1, seed = seed, run = seed)
      expect_identical(result()$km$cluster, kmeans_fit(z, 5, nstart = 1, seed = seed)$cluster)
    }
  })
})

test_that("plane_points keeps each point with the colour of its own row", {
  scores <- cbind(`Axe 1` = c(10, 20, 30, 40), `Axe 2` = c(1, 2, 3, 4))
  colour <- factor(c("a", "b", "c", "d"))
  p <- plane_points(scores, "Axe 2", "Axe 1", c(2, 4), colour)
  expect_equal(p$x, c(2, 4))
  expect_equal(p$y, c(20, 40))
  expect_equal(as.character(p$colour), c("b", "d"))
  expect_null(plane_points(scores, "Axe 1", "Axe 2", 1:2)$colour)
})

test_that("the elbow note says when nothing is sampled, and the elbow reaches the chosen k", {
  b <- blob_rows(rbind(c(0, 0), c(10, 0), c(0, 10)), c(30, 30, 30))
  x <- b$x
  x[1, "a"] <- NA
  ds <- make_dataset(data.frame(x), c(a = "quanti", b = "quanti"))
  shiny::testServer(mod_unsupervised_server, args = list(dataset_clean = shiny::reactive(ds)), {
    session$setInputs(vars = c("a", "b"), k = 10, nstart = 2, seed = 1, run = 1)
    expect_match(output$elbow_note, "Calculés sur les 89 lignes complètes.")
    expect_false(grepl("tirées", output$elbow_note))
    expect_equal(result()$elbow$table$k, 1:10)
    expect_match(output$info, "89 lignes complètes sur 2 variables, 1 ligne exclue")
  })
})
