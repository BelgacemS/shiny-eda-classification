# Bonus B2: sub-tab "Non supervisé" of tab 4. Normed PCA and k-means on the
# quantitative variables of dataset_clean (complete cases), computed on a
# button; groups crossed with any variable using the functions of tab 3.

NO_COLOUR <- "(aucune)"
CLUSTER_COLUMN <- "Groupe (k-means)"
MAX_PCA_POINTS <- 3000

mod_unsupervised_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      selectizeInput(ns("vars"), "Variables quantitatives", choices = NULL, multiple = TRUE),
      help_more(paste("Cherche des groupes de lignes qui se ressemblent, sans variable à prédire :",
                      "ne pas y mettre la cible."),
                "Analyse en composantes principales (ACP) sur les variables quantitatives",
                "choisies, centrées et réduites (écart-type en 1/n), et k-means (méthode des k-moyennes) sur",
                "les mêmes variables. Les lignes où l'une d'elles manque",
                "sont exclues ; au départ, seules les variables à moins de 50 % de valeurs manquantes",
                "sont cochées."),
      numericInput(ns("k"), "Nombre de groupes k (k-means)", value = 3, min = 2, max = 10, step = 1),
      helpText("k entre 2 et 10."),
      advanced_options(
        label = "Options avancées : initialisations, graine",
        numericInput(ns("nstart"), "Nombre de départs au hasard du k-means (le meilleur est gardé)",
                     value = 10, min = 1, step = 1),
        numericInput(ns("seed"), "Graine", value = 1, min = 1, step = 1)
      ),
      actionButton(ns("run"), "Lancer l'analyse", class = "btn-primary"),
      width = 4
    ),
    mainPanel(
      textOutput(ns("info")),
      h4("Analyse en composantes principales (ACP)"),
      helpText("Chaque axe est une combinaison des variables réduites ; sa valeur propre λ est la",
               "variance qu'il porte (en 1/n). Les valeurs propres font en tout le nombre de",
               "variables p, et le pourcentage d'inertie d'un axe vaut 100 λ / p."),
      plotOutput(ns("scree"), height = "300px"),
      tableOutput(ns("eigen")),
      fluidRow(
        column(6, selectInput(ns("axis_x"), "Axe horizontal", choices = NULL)),
        column(6, selectInput(ns("axis_y"), "Axe vertical", choices = NULL))
      ),
      h4("Cercle des corrélations"),
      helpText("Coordonnée d'une variable sur un axe : sa corrélation avec cet axe. Une flèche proche",
               "du cercle est bien représentée sur le plan ; deux flèches proches du cercle et proches",
               "l'une de l'autre indiquent deux variables fortement corrélées. Une flèche courte se lit",
               "sur d'autres axes."),
      plotOutput(ns("circle"), height = "460px"),
      h4("Individus sur le plan factoriel"),
      selectInput(ns("colour"), "Couleur", choices = NULL),
      plotOutput(ns("individuals"), height = "460px"),
      textOutput(ns("individuals_note")),
      h4("k-means : choix du nombre de groupes"),
      helpText("Coude : part de la variance restée à l'intérieur des groupes (inertie intra / inertie",
               "totale), qui baisse en général quand k augmente (le k-means ne garantit pas la meilleure",
               "partition) ; on cherche le k après lequel elle baisse peu.",
               "Silhouette moyenne (entre −1 et 1) : proximité de chaque ligne à son groupe comparée",
               "au groupe voisin ; plus elle est haute, mieux les groupes sont séparés."),
      plotOutput(ns("elbow"), height = "300px"),
      textOutput(ns("elbow_note")),
      h4("Groupes"),
      tableOutput(ns("profiles")),
      helpText("Moyenne, dans chaque groupe, des variables qui ont servi à le former. Pour",
               "décrire les groupes par une autre variable, qualitative ou quantitative, utiliser le",
               "croisement ci-dessous."),
      h4("Croisement des groupes avec une variable"),
      selectInput(ns("cross"), "Variable", choices = NULL),
      tableOutput(ns("cross_table")),
      textOutput(ns("cross_indices")),
      width = 8
    )
  )
}

mod_unsupervised_server <- function(id, dataset_clean) {
  moduleServer(id, function(input, output, session) {
    types <- reactive({
      req(validate_dataset(dataset_clean()))
      dataset_clean()$var_types
    })

    # Quanti columns at the previous update, to tell the new ones apart.
    previous_quanti <- NULL
    observeEvent(types(), {
      quanti <- names(types())[types() == "quanti"]
      updateSelectizeInput(session, "vars", choices = quanti,
                           selected = unsupervised_selection(input$vars, previous_quanti,
                                                             dataset_clean()$data, types()))
      previous_quanti <<- quanti
    })

    # Results of the last click, cleared when the data change so that a new
    # file never shows the groups of the previous one.
    result <- reactiveVal(NULL)
    observeEvent(dataset_clean(), result(NULL))

    observeEvent(input$run, {
      ds <- dataset_clean()
      req(validate_dataset(ds))
      k <- as.integer(input$k)
      nstart <- as.integer(input$nstart)
      seed <- as.integer(input$seed)
      settings_ok <- length(k) == 1 && !is.na(k) && k >= 2 && k <= 10 &&
        length(nstart) == 1 && !is.na(nstart) && nstart >= 1 &&
        length(seed) == 1 && !is.na(seed)
      if (!settings_ok) {
        result(list(error = "Réglages invalides : k entre 2 et 10, au moins une initialisation, une graine entière."))
        return()
      }
      input_data <- unsupervised_data(ds$data, ds$var_types, input$vars)
      p <- ncol(input_data$x)
      n <- nrow(input_data$x)
      error <- if (n == 0 && length(input_data$missing_pct)) {
        worst <- utils::head(sort(input_data$missing_pct, decreasing = TRUE), 3)
        sprintf("Aucune ligne n'est complète sur les variables choisies. Valeurs manquantes : %s. Retirer les variables les plus manquantes.",
                paste(sprintf("%s %s %%", names(worst), format_number(worst, 0)), collapse = ", "))
      } else if (p < 2) {
        "Il faut au moins deux variables quantitatives non constantes pour l'ACP."
      } else if (n < 3) {
        "Il faut au moins trois lignes complètes."
      } else if (nrow(unique(input_data$x)) <= k) {
        sprintf("Il faut plus de %d lignes distinctes pour former %d groupes.", k, k)
      }
      if (!is.null(error)) {
        result(list(error = error))
        return()
      }
      withProgress(message = "Analyse non supervisée", value = 0, {
        pca <- pca_1n(input_data$x)
        incProgress(0.3)
        km <- kmeans_fit(pca$z, k, nstart = nstart, seed = seed)
        incProgress(0.4)
        elbow <- choose_k(pca$z, k_max = max(UNSUPERVISED_K_MAX, k), nstart = nstart, seed = seed)
        incProgress(0.3)
      })
      pca$z <- NULL
      # ds is kept by reference with the row indices: no copy of the data in the session.
      result(list(ds = ds, rows = input_data$rows, var_types = ds$var_types,
                  input = input_data[c("dropped", "n_excluded")], vars = colnames(input_data$x),
                  pca = pca, km = km, elbow = elbow, k = k,
                  profiles = cluster_profiles(input_data$x, km$cluster)))
    })

    # The message of a failed run is shown once, in output$info; the other
    # outputs wait silently.
    done <- reactive({
      res <- result()
      req(res, is.null(res$error))
      res
    })

    # Values of a column on the rows used by the analysis.
    column <- function(res, v) res$ds$data[[v]][res$rows]

    observeEvent(result(), {
      res <- result()
      if (is.null(res) || !is.null(res$error)) return()
      axes <- res$pca$eigen$axis
      updateSelectInput(session, "axis_x", choices = axes, selected = axes[1])
      updateSelectInput(session, "axis_y", choices = axes, selected = axes[2])
      others <- names(res$var_types)[res$var_types %in% c("quanti", "quali")]
      updateSelectInput(session, "colour", choices = c(CLUSTER_COLUMN, NO_COLOUR, others),
                        selected = CLUSTER_COLUMN)
      quali <- names(res$var_types)[res$var_types == "quali"]
      cross <- c(quali, setdiff(others, quali))
      updateSelectInput(session, "cross", choices = cross, selected = cross[1])
    })

    output$info <- renderText({
      res <- result()
      req(res)
      validate(need(is.null(res$error), res$error))
      dropped <- if (length(res$input$dropped)) {
        sprintf(" Variables constantes retirées : %s.", paste(res$input$dropped, collapse = ", "))
      } else ""
      count <- function(n, one, many) paste(format_count(n), if (n > 1) many else one)
      sprintf("%s sur %d variables, %s (valeur manquante).%s",
              count(length(res$rows), "ligne complète", "lignes complètes"), length(res$vars),
              count(res$input$n_excluded, "ligne exclue", "lignes exclues"), dropped)
    })

    output$eigen <- renderTable({
      e <- done()$pca$eigen
      data.frame(Axe = e$axis, `Valeur propre` = format_number(e$eigenvalue, 3),
                 `Inertie (%)` = format_number(e$inertia_pct, 1),
                 `Inertie cumulée (%)` = format_number(e$cumulative_pct, 1), check.names = FALSE)
    }, align = "lrrr")

    output$scree <- renderPlot({
      e <- done()$pca$eigen
      e$axis <- factor(e$axis, levels = e$axis)
      ggplot2::ggplot(e, ggplot2::aes(x = axis, y = inertia_pct)) +
        ggplot2::geom_col(fill = "steelblue4") +
        ggplot2::geom_line(ggplot2::aes(y = cumulative_pct, group = 1), colour = "firebrick") +
        ggplot2::geom_point(ggplot2::aes(y = cumulative_pct), colour = "firebrick") +
        ggplot2::labs(x = NULL, y = "Inertie (%)", title = "Éboulis des valeurs propres",
                      subtitle = "Barres : inertie de l'axe ; ligne : inertie cumulée") +
        ggplot2::theme_minimal(base_size = 14)
    })

    axes <- reactive({
      res <- done()
      available <- res$pca$eigen$axis
      req(input$axis_x %in% available, input$axis_y %in% available)
      validate(need(input$axis_x != input$axis_y, "Choisir deux axes différents."))
      pct <- stats::setNames(res$pca$eigen$inertia_pct, available)
      list(x = input$axis_x, y = input$axis_y,
           x_label = sprintf("%s (%s %%)", input$axis_x, format_number(pct[[input$axis_x]], 1)),
           y_label = sprintf("%s (%s %%)", input$axis_y, format_number(pct[[input$axis_y]], 1)))
    })

    output$circle <- renderPlot({
      res <- done()
      a <- axes()
      cor <- res$pca$correlations
      arrows <- data.frame(variable = rownames(cor), x = cor[, a$x], y = cor[, a$y])
      circle <- data.frame(x = cos(seq(0, 2 * pi, length.out = 200)), y = sin(seq(0, 2 * pi, length.out = 200)))
      ggplot2::ggplot() +
        ggplot2::geom_path(data = circle, ggplot2::aes(x = x, y = y), colour = "grey60") +
        ggplot2::geom_hline(yintercept = 0, colour = "grey80") +
        ggplot2::geom_vline(xintercept = 0, colour = "grey80") +
        ggplot2::geom_segment(data = arrows, ggplot2::aes(x = 0, y = 0, xend = x, yend = y),
                              arrow = grid::arrow(length = grid::unit(0.2, "cm")), colour = "steelblue4") +
        ggplot2::geom_text(data = arrows, ggplot2::aes(x = 1.1 * x, y = 1.1 * y, label = variable), size = 3.5) +
        ggplot2::coord_equal(xlim = c(-1.2, 1.2), ylim = c(-1.2, 1.2)) +
        ggplot2::labs(x = a$x_label, y = a$y_label) +
        ggplot2::theme_minimal(base_size = 14)
    })

    shown <- reactive(thin_indices(length(done()$rows), MAX_PCA_POINTS))

    output$individuals <- renderPlot({
      res <- done()
      a <- axes()
      req(input$colour %in% c(CLUSTER_COLUMN, NO_COLOUR, names(res$var_types)))
      colour <- if (input$colour == CLUSTER_COLUMN) res$km$cluster
                else if (input$colour != NO_COLOUR) column(res, input$colour)
      points <- plane_points(res$pca$scores, a$x, a$y, shown(), colour)
      plot <- if (input$colour == NO_COLOUR) {
        ggplot2::ggplot(points, ggplot2::aes(x = x, y = y)) +
          ggplot2::geom_point(alpha = 0.5, colour = "steelblue4")
      } else {
        ggplot2::ggplot(points, ggplot2::aes(x = x, y = y, colour = colour)) +
          ggplot2::geom_point(alpha = 0.6)
      }
      plot +
        ggplot2::geom_hline(yintercept = 0, colour = "grey80") +
        ggplot2::geom_vline(xintercept = 0, colour = "grey80") +
        ggplot2::labs(x = a$x_label, y = a$y_label, colour = input$colour) +
        ggplot2::theme_minimal(base_size = 14)
    })

    output$individuals_note <- renderText({
      n <- length(done()$rows)
      if (length(shown()) == n) return("")
      sprintf("Affichage de %s lignes prises à intervalles réguliers sur %s ; l'ACP et les groupes utilisent toutes les lignes complètes.",
              format_count(length(shown())), format_count(n))
    })

    output$elbow <- renderPlot({
      res <- done()
      validate(need(!is.null(res$elbow), "Pas assez de lignes distinctes pour le coude et la silhouette."))
      t <- res$elbow$table
      long <- rbind(
        data.frame(k = t$k, value = t$within_pct, panel = "Inertie intra / totale (%)"),
        data.frame(k = t$k, value = t$silhouette, panel = "Silhouette moyenne")
      )
      long <- long[!is.na(long$value), ]
      ggplot2::ggplot(long, ggplot2::aes(x = k, y = value)) +
        ggplot2::geom_line(colour = "steelblue4") +
        ggplot2::geom_point(colour = "steelblue4") +
        ggplot2::geom_vline(xintercept = res$k, colour = "firebrick", linetype = "dashed") +
        ggplot2::facet_wrap(~panel, scales = "free_y") +
        ggplot2::scale_x_continuous(breaks = t$k) +
        ggplot2::labs(x = "Nombre de groupes k", y = NULL) +
        ggplot2::theme_minimal(base_size = 14)
    })

    output$elbow_note <- renderText({
      res <- done()
      req(res$elbow)
      t <- res$elbow$table
      best <- t$k[which.max(t$silhouette)]
      on <- if (res$elbow$n < length(res$rows)) {
        sprintf("Calculés sur %s lignes tirées avec la graine choisie parmi %s.",
                format_count(res$elbow$n), format_count(length(res$rows)))
      } else {
        sprintf("Calculés sur les %s lignes complètes.", format_count(res$elbow$n))
      }
      sprintf("%s Silhouette la plus haute pour k = %d ; trait rouge : k choisi (%d).", on, best, res$k)
    })

    output$profiles <- renderTable({
      res <- done()
      prof <- res$profiles
      out <- data.frame(Groupe = prof$group, Lignes = format_count(prof$n),
                        `Part (%)` = format_number(prof$share_pct, 1), check.names = FALSE)
      for (v in res$vars) out[[v]] <- format_number(prof[[v]], 2)
      out
    })

    crossed <- reactive({
      res <- done()
      req(input$cross %in% names(res$var_types))
      list(values = column(res, input$cross), type = res$var_types[[input$cross]], groups = res$km$cluster)
    })

    output$cross_table <- renderTable({
      c <- crossed()
      if (c$type == "quali") {
        tab <- contingency_table(c$groups, c$values)
        validate(need(sum(tab) > 0, "Aucune ligne où la variable est renseignée."))
        out <- as.data.frame.matrix(tab)
        out <- cbind(Groupe = rownames(tab), as.data.frame(lapply(out, format_count), check.names = FALSE))
        out
      } else {
        r <- correlation_ratio(c$values, c$groups)
        validate(need(!is.null(r), "Aucune ligne où la variable est renseignée."))
        data.frame(Groupe = r$groups$level, Lignes = format_count(r$groups$n),
                   Moyenne = format_number(r$groups$mean, 2),
                   `Écart-type (1/n)` = format_number(r$groups$sd, 2), check.names = FALSE)
      }
    })

    output$cross_indices <- renderText({
      c <- crossed()
      if (c$type == "quali") {
        s <- chi2_indices(contingency_table(c$groups, c$values))
        req(s)
        sprintf("%s cas complets. χ² = %s, C de Cramér = %s.", format_count(s$n),
                format_number(s$chi2, 1), format_number(s$cramer, 3))
      } else {
        r <- correlation_ratio(c$values, c$groups)
        req(r)
        sprintf("%s cas complets. Rapport de corrélation c = %s.", format_count(r$n), format_number(r$c, 3))
      }
    })
  })
}
