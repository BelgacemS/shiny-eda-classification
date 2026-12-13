write_text <- function(text, ext = ".csv") {
  path <- tempfile(fileext = ext)
  writeBin(charToRaw(text), path)
  path
}

upload_file <- function(path) {
  data.frame(name = basename(path), size = file.size(path), type = "text/csv", datapath = path)
}

# --- Reading ---------------------------------------------------------------

test_that("guess_separator picks the most frequent candidate of the first line", {
  expect_equal(guess_separator("a,b,c"), ",")
  expect_equal(guess_separator(c("", "a;b;c")), ";")
  expect_equal(guess_separator("a\tb\tc"), "\t")
  expect_equal(guess_separator("a|b"), "|")
  expect_equal(guess_separator("a;b;c,d"), ";")
  expect_equal(guess_separator("single"), ",")
})

test_that("a TSV file is read with the automatic separator", {
  path <- write_text("x\tlabel\n1.5\tun\n2\tdeux\n", ".tsv")
  data <- read_table_file(path)
  expect_equal(names(data), c("x", "label"))
  expect_equal(data$x, c(1.5, 2))
  expect_equal(data$label, c("un", "deux"))
})

test_that("a semicolon file with decimal commas gives numeric columns", {
  path <- write_text("taille;poids;ville\n1,75;70,5;Paris\n1,62;58;Lyon\n")
  data <- read_table_file(path, dec = ",")
  expect_equal(data$taille, c(1.75, 1.62))
  expect_equal(data$poids, c(70.5, 58))
  expect_type(data$ville, "character")
})

test_that("a separator equal to the decimal mark is refused", {
  path <- write_text("a,b\n1,2\n")
  expect_error(read_table_file(path, sep = ",", dec = ","), "différents")
  expect_error(read_table_file(path, dec = ","), "différents")
})

test_that("header = FALSE keeps the first line as data", {
  path <- write_text("a,b\n1,2\n3,4\n")
  data <- read_table_file(path, header = FALSE)
  expect_equal(dim(data), c(3L, 2L))
  expect_equal(data$V1, c("a", "1", "3"))
})

test_that("a Windows-1252 file is read with the matching encoding", {
  path <- tempfile(fileext = ".csv")
  writeBin(c(charToRaw("x,ville\n1,Paris\n2,Orl"), as.raw(0xe9), charToRaw("ans\n")), path)
  expect_error(read_table_file(path), "UTF-8")
  data <- read_table_file(path, encoding = "CP1252")
  expect_equal(data$ville, c("Paris", "Orléans"))
  expect_true(all(validUTF8(data$ville)))
})

test_that("the encoding error says where to choose another encoding", {
  path <- tempfile(fileext = ".csv")
  writeBin(c(charToRaw("x,ville\n1,Orl"), as.raw(0xe9), charToRaw("ans\n")), path)
  expect_error(read_table_file(path), "choisir l'encodage Windows-1252", fixed = TRUE)
  expect_error(read_table_file(path), "dans les options avancées sous le choix du fichier", fixed = TRUE)
  # Bytes undefined in Windows-1252 (0x81): the advice is then UTF-8, with the label of the menu.
  undefined <- tempfile(fileext = ".csv")
  writeBin(c(charToRaw("x,v\n1,a"), as.raw(0x81), charToRaw("\n")), undefined)
  expect_error(read_table_file(undefined, encoding = "CP1252"),
               "n'est pas encodé en Windows-1252 : choisir l'encodage UTF-8", fixed = TRUE)
})

test_that("a successful read removes the notification of a failed one", {
  shown <- character(0)
  removed <- character(0)
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) {
      shown <<- c(shown, id %||% "")
      invisible(id)
    },
    removeNotification = function(id, session = NULL) removed <<- c(removed, id),
    .package = "shiny"
  )
  bad <- tempfile(fileext = ".csv")
  writeBin(c(charToRaw("x,ville\n1,Orl"), as.raw(0xe9), charToRaw("ans\n")), bad)
  shiny::testServer(mod_data_server, args = list(baac_sample = NULL), {
    session$setInputs(file = upload_file(bad))
    expect_null(session$returned())
    expect_equal(shown, READ_ERROR_ID)
    expect_length(removed, 0)
    session$setInputs(encoding = "CP1252")
    expect_equal(nrow(session$returned()$data), 1L)
    expect_equal(removed, READ_ERROR_ID)
  })
  # The sample button, the path the home tab suggests, clears it too.
  shown <- character(0)
  removed <- character(0)
  sample <- data.frame(y = factor(c("non", "oui", "non")), v = c(30, 50, 80))
  shiny::testServer(mod_data_server, args = list(baac_sample = sample), {
    session$setInputs(file = upload_file(bad))
    expect_null(session$returned())
    expect_equal(shown, READ_ERROR_ID)
    session$setInputs(baac = 1)
    expect_equal(nrow(session$returned()$data), 3L)
    expect_equal(removed, READ_ERROR_ID)
  })
})

test_that("infinite values are read as NA and counted", {
  data <- read_table_file(write_text("x,y\n1,a\nInf,b\n-inf,a\n4,b\n"))
  expect_equal(data$x, c(1, NA, NA, 4))
  expect_equal(attr(data, "n_infinite"), c(x = 2L))
})

test_that("an empty file is refused with a message", {
  expect_error(read_table_file(write_text("")), "vide")
})

# --- Missing codes ---------------------------------------------------------

# Repeated values, so that no column is typed id.
toy_codes <- "x,g,n\n1,a,0\n-1,N/A,5\n.,b,0\n1,,7\n.,a,5\n"

test_that("declared codes become NA and numeric columns stay numeric", {
  data <- read_table_file(write_text(toy_codes), na_codes = c("-1", "N/A", ".", ""))
  expect_equal(data$x, c(1, NA, NA, 1, NA))
  expect_equal(data$g, c("a", NA, "b", NA, "a"))
  expect_equal(data$n, c(0L, 5L, 0L, 7L, 5L))
})

test_that("codes restricted to some columns leave the others untouched", {
  data <- read_table_file(write_text(toy_codes), na_codes = c("-1", ".", "0"), na_cols = "x")
  expect_equal(data$x, c(1, NA, NA, 1, NA))
  expect_equal(data$n, c(0L, 5L, 0L, 7L, 5L))
  # Without codes, the empty cell stays an empty string in a text column.
  expect_equal(data$g, c("a", "N/A", "b", "", "a"))
})

test_that("NA and empty cells stay missing everywhere when codes are restricted", {
  path <- write_text("x,y,g\n1,2.5,a\n-1,NA,b\n3,4.1,\n-1,2.5,a\n")
  data <- read_table_file(path, na_codes = c("NA", "", "-1"), na_cols = "x")
  expect_equal(data$x, c(1L, NA, 3L, NA))
  expect_equal(data$y, c(2.5, NA, 4.1, 2.5))
  expect_equal(data$g, c("a", "b", NA, "a"))
})

test_that("codes match the cell text with surrounding spaces ignored", {
  data <- read_table_file(write_text("x,y\n1, -1\n2,3\n"), na_codes = "-1")
  expect_equal(data$y, c(NA, 3L))
})

test_that("unknown columns in na_cols are ignored", {
  data <- read_table_file(write_text(toy_codes), na_codes = ".", na_cols = c("x", "absent"))
  expect_equal(data$x, c(1L, -1L, NA, 1L, NA))
})

# --- Variables table -------------------------------------------------------

test_that("summarize_variables gives exact NA percentages and counts", {
  data <- data.frame(
    x = c(1.5, NA, 3, NA, 5, 6),
    g = c("a", "b", NA, "a", "b", "a"),
    row = 1:6
  )
  types <- detect_types(data)
  ds <- make_dataset(data, types)
  table <- summarize_variables(ds, types)
  expect_equal(table$variable, c("x", "g", "row"))
  expect_equal(table$pct_na, c(100 * 2 / 6, 100 / 6, 0))
  expect_equal(table$n_values, c(4L, 2L, 6L))
  expect_equal(table$class, c("numeric", "factor", "integer"))
  expect_equal(table$alert, c("", "", "identifiant possible"))
})

test_that("a quali column above the cardinality threshold is flagged", {
  data <- data.frame(city = rep(sprintf("V%02d", 1:25), 2), x = 1:50 %% 7)
  types <- detect_types(data)
  table <- summarize_variables(make_dataset(data, types), types)
  expect_equal(unname(types["city"]), "quali")
  expect_equal(table$alert, c("forte cardinalité", ""))
})

# --- Type changes ----------------------------------------------------------

test_that("change_types converts classes and rebuilds from the data as read", {
  data <- data.frame(x = c(1.5, 2, 3), code = c("1", "2", "z"), g = c("a", "b", "a"))
  types <- detect_types(data)
  to_quali <- change_types(data, types, "x", "quali")$dataset
  expect_s3_class(to_quali$data$x, "factor")
  expect_true(validate_dataset(to_quali))
  back <- change_types(data, to_quali$var_types, "x", "quanti")$dataset
  expect_identical(back$data$x, data$x)

  partial <- change_types(data, types, "code", "quanti")
  expect_equal(partial$dataset$data$code, c(1, 2, NA))
  expect_equal(partial$n_lost, c(code = 1L))
  expect_error(change_types(data, types, "g", "quanti"), "aucune valeur numérique")
  expect_error(change_types(data, types, "g", "texte"), "type inconnu")
})

# --- Module ----------------------------------------------------------------

test_that("a type change reaches dataset()$var_types and the column class", {
  path <- write_text("x,g\n1.5,a\n2,b\n3,a\n")
  shiny::testServer(mod_data_server, args = list(baac_sample = NULL), {
    session$setInputs(file = upload_file(path))
    expect_equal(unname(session$returned()$var_types), c("quanti", "quali"))

    session$setInputs(type_vars = "x", type_new = "quali", type_apply = 1)
    ds <- session$returned()
    expect_equal(unname(ds$var_types["x"]), "quali")
    expect_s3_class(ds$data$x, "factor")
    expect_true(validate_dataset(ds))

    session$setInputs(type_vars = "g", type_new = "quanti", type_apply = 2)
    expect_identical(session$returned(), ds)
  })
})

test_that("changing an import option re-reads the current file", {
  path <- write_text("a;b\n1,5;x\n2,25;y\n1,5;y\n")
  shiny::testServer(mod_data_server, args = list(baac_sample = NULL), {
    session$setInputs(file = upload_file(path))
    expect_equal(session$returned()$data$a, factor(c("1,5", "2,25", "1,5")))
    session$setInputs(dec = ",")
    expect_equal(session$returned()$data$a, c(1.5, 2.25, 1.5))
    session$setInputs(sep = "tab")
    expect_equal(dim(session$returned()$data), c(3L, 1L))
  })
})

test_that("a re-read keeps the types set by hand", {
  path <- write_text("a,b\n1,x\n2,y\n1,.\n2,x\n")
  shiny::testServer(mod_data_server, args = list(baac_sample = NULL), {
    session$setInputs(file = upload_file(path))
    session$setInputs(type_vars = "a", type_new = "quali", type_apply = 1)
    session$setInputs(na_codes = ".")
    ds <- session$returned()
    expect_equal(unname(ds$var_types), c("quali", "quali"))
    expect_s3_class(ds$data$a, "factor")
    expect_equal(ds$data$b, factor(c("x", "y", NA, "x")))
    # A new file starts again from the detected types.
    session$setInputs(file = upload_file(write_text("a,b\n1,x\n2,y\n1,y\n")))
    expect_equal(unname(session$returned()$var_types), c("quanti", "quali"))
  })
})

test_that("missing codes declared in the UI reach dataset()", {
  path <- write_text(toy_codes)
  shiny::testServer(mod_data_server, args = list(baac_sample = NULL), {
    session$setInputs(file = upload_file(path), na_empty = TRUE)
    expect_equal(unname(session$returned()$var_types["x"]), "quali")
    session$setInputs(na_codes = c("-1", "N/A", "."))
    ds <- session$returned()
    expect_equal(ds$data$x, c(1, NA, NA, 1, NA))
    expect_equal(ds$data$g, factor(c("a", NA, "b", NA, "a")))
  })
})

test_that("the BAAC button loads the sample, and is disabled without it", {
  sample <- data.frame(y = factor(c("non", "oui", "non")), v = c(30, 50, 80))
  shiny::testServer(mod_data_server, args = list(baac_sample = sample), {
    expect_no_match(output$baac_ui$html, "disabled")
    session$setInputs(baac = 1)
    ds <- session$returned()
    expect_true(validate_dataset(ds))
    expect_identical(ds$data, sample)
  })
  shiny::testServer(mod_data_server, args = list(baac_sample = NULL), {
    expect_match(output$baac_ui$html, "disabled")
    expect_match(output$baac_ui$html, "absent")
    session$setInputs(baac = 1)
    expect_null(session$returned())
  })
})

load_in_module <- function(path, ...) {
  out <- NULL
  shiny::testServer(mod_data_server, args = list(baac_sample = NULL), {
    # The defaults of the UI: testServer leaves the inputs NULL.
    session$setInputs(file = upload_file(path), na_codes = "NA", na_empty = TRUE, ...)
    out <<- session$returned()
  })
  out
}

test_that("the course files load without error", {
  for (name in c("students.csv", "chiens.csv")) {
    path <- test_path("fixtures", "course", name)
    skip_if_not(file.exists(path), "course CSV not available")
    ds <- load_in_module(path)
    expect_true(validate_dataset(ds))
    expect_equal(dim(ds$data), dim(read.csv(path)))
  }
})

test_that("a 10 MB synthetic CSV loads without error", {
  n <- 300000
  set.seed(1)
  data <- data.frame(
    id = sprintf("ID%07d", seq_len(n)),
    x = round(rnorm(n), 4),
    y = round(runif(n, 0, 1000), 2),
    g = sample(c("alpha", "beta", "gamma", "delta"), n, replace = TRUE),
    k = sample(0:9, n, replace = TRUE)
  )
  path <- tempfile(fileext = ".csv")
  write.csv(data, path, row.names = FALSE)
  expect_gt(file.size(path), 10e6)
  ds <- load_in_module(path)
  expect_true(validate_dataset(ds))
  expect_equal(dim(ds$data), c(n, 5L))
  expect_equal(unname(ds$var_types), c("id", "quanti", "quanti", "quali", "quanti"))
})

test_that("the deployed BAAC sample loads through the button", {
  path <- test_path("..", "..", "data", "accidents_sample.rds")
  skip_if_not(file.exists(path), "BAAC sample not available")
  sample <- readRDS(path)
  shiny::testServer(mod_data_server, args = list(baac_sample = sample), {
    session$setInputs(baac = 1)
    ds <- session$returned()
    expect_true(validate_dataset(ds))
    expect_equal(dim(ds$data), dim(sample))
  })
})

# --- Advanced options (E12c) ------------------------------------------------------

test_that("advanced_options is a details section closed at start", {
  html <- as.character(advanced_options(shiny::numericInput("n", "N", 1)))
  expect_match(html, "^<details")
  expect_false(grepl("<details[^>]* open", html))
  expect_match(html, "<summary[^>]*>Options avancées</summary>")
})

test_that("the import options of tab 1 are collapsed, the file input is not", {
  ui <- advanced_input_ids(mod_data_ui("d"))
  expect_length(ui$sections, 1)
  expect_false(grepl("<details[^>]* open", ui$sections))
  expect_true(all(paste0("d-", c("sep", "header", "encoding", "dec", "na_codes", "na_empty",
                                 "na_cols")) %in% ui$inside))
  expect_true(all(c("d-file", "d-baac_ui", "d-type_vars", "d-type_apply") %in% ui$outside))
})

# testServer has no DOM: this checks that a change of header re-reads the file;
# the same change made while the section is closed is checked in a browser.
test_that("a change of an import option re-reads the file", {
  path <- tempfile(fileext = ".csv")
  writeLines(c("x,g", "1,a", "2,b", "3,a"), path)
  upload <- data.frame(name = "toy.csv", size = file.size(path), type = "text/csv",
                       datapath = path)
  shiny::testServer(mod_data_server, args = list(baac_sample = NULL), {
    session$setInputs(file = upload)
    expect_equal(nrow(session$returned()$data), 3L)
    session$setInputs(header = FALSE)
    expect_equal(nrow(session$returned()$data), 4L)
  })
})

test_that("interactive tables are labelled in French, whatever their own options", {
  table <- DT::datatable(data.frame(a = 1:3), options = list(pageLength = 25))
  expect_equal(table$x$options$language$search, "Rechercher :")
  expect_equal(table$x$options$language$paginate$`next`, "Suivante")
  expect_equal(table$x$options$pageLength, 25)
  # No English default left among the labels shown under a table.
  labels <- unlist(DT_LANGUAGE_FR)
  expect_false(any(grepl("\\b(Show|Search|entries|Next|Previous|Showing)\\b", labels)))
})

test_that("the French labels use keys and placeholders of the bundled DataTables", {
  js <- paste(readLines(system.file("htmlwidgets", "lib", "datatables", "js", "jquery.dataTables.min.js",
                                    package = "DT"), warn = FALSE), collapse = "")
  defaults <- regmatches(js, regexpr("oLanguage:\\{oAria:.*?sZeroRecords:\"[^\"]*\"\\}", js))
  expect_length(defaults, 1)
  keys <- sub("^[so]([A-Z])", "\\L\\1", regmatches(defaults, gregexpr("\\b[so][A-Z][A-Za-z]*(?=:)", defaults, perl = TRUE))[[1]], perl = TRUE)
  expect_true(all(names(DT_LANGUAGE_FR) %in% keys))
  expect_true(all(names(DT_LANGUAGE_FR$paginate) %in% keys))
  expect_true(all(names(DT_LANGUAGE_FR$aria) %in% keys))
  expect_match(DT_LANGUAGE_FR$info, "_START_.*_END_.*_TOTAL_")
  expect_match(DT_LANGUAGE_FR$lengthMenu, "_MENU_", fixed = TRUE)
  expect_match(DT_LANGUAGE_FR$infoFiltered, "_MAX_", fixed = TRUE)
  expect_true(all(c("search", "lengthMenu", "info", "infoEmpty", "infoFiltered", "zeroRecords", "emptyTable") %in% names(DT_LANGUAGE_FR)))
})

test_that("type codes are displayed in full words", {
  expect_equal(type_label(c("quanti", "quali", "id", "ignore")),
               c("Quantitative", "Qualitative", "Identifiant", "Ignorée"))
  expect_equal(type_label(character(0)), character(0))
  expect_true(is.na(type_label("other")))
  # The menu offers the same words, and every internal code has one.
  expect_setequal(unname(TYPE_CHOICES), VAR_TYPES)
  expect_false(any(grepl("(", names(TYPE_CHOICES), fixed = TRUE)))
})

test_that("the type menu shows the labels and sends the internal codes", {
  ui <- as.character(mod_data_ui("data"))
  select <- regmatches(ui, regexpr('<select id="data-type_new".*?</select>', ui))
  values <- regmatches(select, gregexpr('(?<=value=")[^"]+', select, perl = TRUE))[[1]]
  labels <- regmatches(select, gregexpr('(?<=>)[^<]+(?=</option>)', select, perl = TRUE))[[1]]
  expect_equal(values, VAR_TYPES)
  expect_equal(labels, type_label(VAR_TYPES))
})

test_that("tabs 1 and 3 build their displayed tables with the full type labels", {
  # DT sends its data apart from the widget, out of reach of testServer.
  expect_true(grepl("variables_display(", paste(deparse(mod_data_server), collapse = " "), fixed = TRUE))
  expect_true(grepl("associations_display(", paste(deparse(mod_explore_bi_server), collapse = " "), fixed = TRUE))
})

test_that("the preview has a French filter under each column and one line per row", {
  data <- data.frame(age = c(20, 35, 80), catu = factor(c("Piéton", "Conducteur", "Piéton")),
                     id = c("u1", "u2", "u3"))
  w <- preview_table(data)
  expect_equal(w$x$filter, "top")
  # One filter cell per column: slider for numbers, levels for factors, text otherwise.
  expect_equal(lengths(regmatches(w$x$filterHTML, gregexpr('placeholder="Tout"', w$x$filterHTML, fixed = TRUE))), 3L)
  expect_false(grepl("All", w$x$filterHTML, fixed = TRUE))
  expect_equal(lengths(regmatches(w$x$filterHTML, gregexpr("<td", w$x$filterHTML, fixed = TRUE))), ncol(data))
  # The cross that removes a chosen level has a French tooltip.
  expect_equal(w$x$filterSettings$select$plugins$remove_button$title, "Retirer")
  expect_match(w$x$filterHTML, 'data-type="number"', fixed = TRUE)
  expect_match(w$x$filterHTML, 'data-type="factor"', fixed = TRUE)
  expect_match(w$x$filterHTML, "Conducteur", fixed = TRUE)
  expect_match(as.character(w$x$container), 'class="display nowrap preview-table"', fixed = TRUE)
  expect_match(APP_CSS, "table.preview-table thead td { min-width: 120px; }", fixed = TRUE)
  expect_equal(w$x$options$pageLength, 10)
  expect_true(w$x$options$scrollX)
  expect_equal(w$x$selection$mode, "none")
  expect_true(grepl("preview_table(", paste(deparse(mod_data_server), collapse = " "), fixed = TRUE))
  # Past MAX_QUALI_LEVELS levels a factor gets a text filter, not a list of every level.
  many <- data.frame(id = factor(sprintf("u%02d", seq_len(MAX_QUALI_LEVELS + 1))),
                     g = factor(rep(c("a", "b"), length.out = MAX_QUALI_LEVELS + 1)))
  types <- regmatches(preview_table(many)$x$filterHTML,
                      gregexpr('data-type="[a-z]+"', preview_table(many)$x$filterHTML))[[1]]
  expect_equal(types, c('data-type="character"', 'data-type="factor"'))
  at_cap <- data.frame(id = factor(sprintf("u%02d", seq_len(MAX_QUALI_LEVELS))))
  expect_match(preview_table(at_cap)$x$filterHTML, 'data-type="factor"', fixed = TRUE)
  html <- gsub("\\s+", " ", as.character(mod_data_ui("data")))
  expect_match(html, "Filtrer : une case sous chaque nom de colonne", fixed = TRUE)
  expect_match(html, "texte sinon ; un clic sur la case rouvre la liste). Les filtres se cumulent.", fixed = TRUE)
})

test_that("the variables table shows the detected and current types in full", {
  data <- data.frame(x = c(1.5, 2, 3), g = c("a", "b", "a"))
  ds <- make_dataset(data, c(x = "quali", g = "quali"))
  shown <- variables_display(ds, c(x = "quanti", g = "quali"))
  expect_equal(shown$detected, c("Quantitative", "Qualitative"))
  expect_equal(shown$type, c("Qualitative", "Qualitative"))
  expect_equal(shown$variable, c("x", "g"))
})

test_that("help_more shows a short line and folds the rest", {
  html <- as.character(help_more("Court.", "Long texte.", label = "Détails"))
  expect_match(sub("(?s).*<details", "", html, perl = TRUE), "Long texte.", fixed = TRUE)
  expect_match(html, '<span class="help-block">Court.</span>', fixed = TRUE)
  expect_match(html, '<details class="help-more">', fixed = TRUE)
  expect_match(html, "<summary>Détails</summary>", fixed = TRUE)
  # The short line stays outside the folded part.
  expect_false(grepl("Court.", sub("(?s).*<details", "", html, perl = TRUE), fixed = TRUE))
})

test_that("the file picker of tab 1 is labelled in French", {
  ui <- as.character(mod_data_ui("data"))
  expect_match(ui, "Parcourir...", fixed = TRUE)
  expect_match(ui, "Aucun fichier choisi", fixed = TRUE)
  expect_false(grepl("Browse", ui, fixed = TRUE))
})

test_that("no text shown to the user uses a type code", {
  files <- list.files(test_path("..", "..", "R"), pattern = "\\.R$", full.names = TRUE)
  strings <- unlist(lapply(files, function(f) {
    p <- utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"))
    p$text[p$token == "STR_CONST"]
  }))
  # Bare codes ("quanti") are internal; a string with a space is text for the user.
  text <- strings[grepl("[[:space:]]", strings)]
  expect_gt(length(text), 100)
  expect_false(any(grepl("\\b(quali|quanti|id|ignore)\\b", text, perl = TRUE)))
})

test_that("no table sets its own language, which would bring back English labels", {
  files <- setdiff(list.files(test_path("..", "..", "R"), pattern = "\\.R$", full.names = TRUE),
                   test_path("..", "..", "R", "utils_dt.R"))
  code <- unlist(lapply(files, readLines, encoding = "UTF-8"))
  expect_false(any(grepl("language\\s*=", code)))
})
