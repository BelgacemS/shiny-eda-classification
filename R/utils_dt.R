# French labels of the interactive tables. DT::datatable() merges its options
# with getOption("DT.options"), so this covers every table of the app; keys
# of DataTables 1.13, the version bundled with DT 0.34.
DT_LANGUAGE_FR <- list(
  search = "Rechercher :",
  lengthMenu = "Afficher _MENU_ par page",
  info = "_START_ à _END_ sur _TOTAL_",
  infoEmpty = "0 sur 0",
  infoFiltered = "(sur _MAX_ au total)",
  zeroRecords = "Aucun résultat pour cette recherche",
  emptyTable = "Tableau vide",
  loadingRecords = "Chargement...",
  thousands = " ",
  paginate = list(first = "Première", last = "Dernière", `next` = "Suivante", previous = "Précédente"),
  # Read by screen readers after the column name.
  aria = list(sortAscending = " : trier par ordre croissant", sortDescending = " : trier par ordre décroissant")
)

options(DT.options = utils::modifyList(getOption("DT.options", list()), list(language = DT_LANGUAGE_FR)))
