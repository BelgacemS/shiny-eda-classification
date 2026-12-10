# Home tab: what the app does and in which order to use the tabs, readable at
# any time. Static text, no server part. Like tabs 1 to 4, it names no column
# of a particular dataset.

home_ui <- function() {
  div(
    class = "welcome", style = "margin: 0 auto;",
    h2("Exploration et classification de données"),
    p("Cette application prend un fichier de données (CSV ou TSV), aide à le nettoyer et à le comprendre,",
      "puis entraîne des modèles qui prédisent une variable qualitative, par exemple « oui » ou « non »."),
    h3("Les étapes, dans l'ordre des onglets"),
    tags$ol(
      tags$li(tags$strong("Données :"), "charger un fichier et vérifier le type de chaque variable",
              "(quantitative, qualitative, identifiant ou ignorée)."),
      tags$li(tags$strong("Prétraitement :"), "retirer des colonnes ou des lignes, remplacer les valeurs",
              "manquantes, préparer les variables pour les modèles."),
      tags$li(tags$strong("Exploration :"), "statistiques et graphiques d'une variable, puis du lien entre",
              "deux variables."),
      tags$li(tags$strong("Modélisation :"), "choisir la variable à prédire et les variables explicatives,",
              "entraîner trois modèles (régression logistique, forêt aléatoire, arbre de décision), puis",
              "les évaluer sur des données mises de côté. Le sous-onglet « Non supervisé » cherche des",
              "groupes sans variable à prédire (analyse en composantes principales et k-means).")
    ),
    h3("Essayer en une minute"),
    tags$ol(
      tags$li(tags$strong("Données :"), "« Charger l'échantillon BAAC », un échantillon des accidents",
              "corporels de la circulation routière en France, de 2019 à 2024."),
      tags$li(tags$strong("Exploration :"), "choisir une variable dans le sous-onglet Univariée."),
      tags$li(tags$strong("Modélisation :"), "choisir la variable à prédire, puis « Entraîner » et",
              "« Évaluer sur le test ». Les réglages exacts pour l'échantillon sont dans l'onglet",
              "Étude de cas, sous-onglet Modèles, « Refaire les modèles dans l'app ».")
    ),
    h3("L'étude de cas"),
    p("L'onglet « Étude de cas » présente l'analyse de ces accidents faite avec cette application : la",
      "question, la démarche, les résultats et leurs limites. Sous chaque figure, il donne les réglages",
      "pour la refaire dans les autres onglets."),
    p("Les termes techniques sont expliqués là où ils apparaissent ; les explications détaillées se",
      "déplient en cliquant sur les liens bleus (« En savoir plus », « Formules », « Détail du calcul »).",
      class = "help-block")
  )
}
