# French labels of the interactive tables. DT::datatable() merges its options
# with getOption("DT.options"), so this covers every table of the app; keys
# of DataTables 1.13, the version bundled with DT 0.34.
DT_LANGUAGE_FR <- list(
  search = "Rechercher :",
  lengthMenu = "Afficher _MENU_ lignes",
  info = "Lignes _START_ à _END_ sur _TOTAL_",
  infoEmpty = "Aucune ligne",
  infoFiltered = "(filtrées parmi _MAX_)",
  zeroRecords = "Aucune ligne ne correspond à la recherche",
  emptyTable = "Tableau vide",
  loadingRecords = "Chargement...",
  thousands = " ",
  paginate = list(first = "Première", last = "Dernière", `next` = "Suivante", previous = "Précédente")
)

options(DT.options = utils::modifyList(getOption("DT.options", list()), list(language = DT_LANGUAGE_FR)))
