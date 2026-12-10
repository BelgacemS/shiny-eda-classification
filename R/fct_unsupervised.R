# Bonus B2: normed PCA and k-means on the quantitative variables, with the 1/n
# convention of the course. Descriptive analysis on the cleaned data: no
# train / test split, nothing is predicted.

UNSUPERVISED_K_MAX <- 8L
UNSUPERVISED_SAMPLE <- 2000L
# Columns preselected in the interface: quanti with less than this share of NA,
# so that the default selection leaves complete rows.
UNSUPERVISED_MAX_MISSING_PCT <- 50

default_unsupervised_vars <- function(data, var_types) {
  quanti <- names(var_types)[var_types == "quanti"]
  quanti[vapply(quanti, function(v) 100 * mean(is.na(data[[v]])) < UNSUPERVISED_MAX_MISSING_PCT, logical(1))]
}

# Selection after the types or the data change. The user's choices on the
# columns already quanti are kept; a column that has just become quanti (decimal
# mark, type changed in tab 1, new file) joins by the default rule, and so does
# a column dropped in tab 2 then restored. Falls back to the default when
# nothing would be selected.
unsupervised_selection <- function(selected, previous_quanti, data, var_types) {
  quanti <- names(var_types)[var_types == "quanti"]
  default <- default_unsupervised_vars(data, var_types)
  kept <- intersect(selected, quanti)
  added <- setdiff(intersect(default, setdiff(quanti, previous_quanti)), kept)
  out <- c(kept, added)
  if (length(out)) out else default
}

# Selected quanti columns, constant ones dropped, complete cases only.
# Returns list(x = numeric matrix (n, p), rows = row indices in data,
# dropped = constant columns, n_excluded = incomplete rows, missing_pct = share
# of NA of each selected column).
unsupervised_data <- function(data, var_types, vars) {
  vars <- intersect(vars, names(var_types)[var_types == "quanti"])
  x <- as.matrix(data[, vars, drop = FALSE])
  storage.mode(x) <- "double"
  complete <- if (length(vars)) stats::complete.cases(x) else rep(FALSE, nrow(data))
  missing_pct <- if (length(vars)) 100 * colMeans(is.na(x)) else numeric(0)
  x <- x[complete, , drop = FALSE]
  constant <- if (nrow(x)) vapply(vars, function(v) is_constant(x[, v]), logical(1)) else rep(FALSE, length(vars))
  list(
    x = x[, !constant, drop = FALSE],
    rows = which(complete),
    dropped = vars[constant],
    n_excluded = sum(!complete),
    missing_pct = missing_pct
  )
}

# Centred and reduced columns, mean and standard deviation in 1/n. x: (n, p).
standardize_1n <- function(x) {
  means <- apply(x, 2, mean_1n)
  sds <- apply(x, 2, sd_1n)
  sweep(sweep(x, 2, means, "-"), 2, sds, "/")
}

# Normed PCA. With Z the reduced data, the eigenvalues are those of the 1/n
# correlation matrix R = Z'Z / n, so they sum to p. prcomp() divides by n - 1:
# its sdev^2 are rescaled by (n - 1) / n. Scores F = Z V, (n, p); correlation
# of variable j with axis k: v_jk sqrt(lambda_k), since cov_1n(z_j, F_k) =
# lambda_k v_jk and var_1n(F_k) = lambda_k.
pca_1n <- function(x) {
  n <- nrow(x)
  z <- standardize_1n(x)
  fit <- stats::prcomp(z, center = FALSE, scale. = FALSE)
  eigenvalues <- fit$sdev^2 * (n - 1) / n
  axes <- paste0("Axe ", seq_along(eigenvalues))
  loadings <- fit$rotation  # (p, p)
  colnames(loadings) <- axes
  correlations <- sweep(loadings, 2, sqrt(eigenvalues), "*")
  scores <- fit$x  # (n, p)
  colnames(scores) <- axes
  list(
    eigen = data.frame(axis = axes, eigenvalue = eigenvalues,
                       inertia_pct = 100 * eigenvalues / sum(eigenvalues),
                       cumulative_pct = 100 * cumsum(eigenvalues) / sum(eigenvalues)),
    correlations = correlations,
    scores = scores,
    z = z
  )
}

# k-means on z (n, p) with a fixed seed that leaves the shared random state
# untouched. Groups are renumbered by decreasing size (ties by first row), so
# that the labels do not depend on the random start.
kmeans_fit <- function(z, k, nstart = 10L, seed = 1L) {
  fit <- with_seed(seed, stats::kmeans(z, centers = k, nstart = nstart, iter.max = 50L))
  sizes <- tabulate(fit$cluster, nbins = k)
  first <- vapply(seq_len(k), function(g) match(g, fit$cluster), integer(1))
  new_id <- integer(k)
  new_id[order(-sizes, first)] <- seq_len(k)
  list(
    cluster = factor(paste("Groupe", new_id[fit$cluster]), levels = paste("Groupe", seq_len(k))),
    within_ss = fit$tot.withinss,
    total_ss = fit$totss
  )
}

# Elbow and silhouette for k = 1..k_max on a sample of rows of z.
# within_pct: within-group sum of squares as a share of the total.
choose_k <- function(z, k_max = UNSUPERVISED_K_MAX, sample_size = UNSUPERVISED_SAMPLE,
                     nstart = 10L, seed = 1L) {
  n <- nrow(z)
  rows <- if (n > sample_size) sort(with_seed(seed, sample.int(n, sample_size))) else seq_len(n)
  zs <- z[rows, , drop = FALSE]
  k_max <- min(k_max, nrow(unique(zs)) - 1L)
  if (k_max < 1L) {
    return(NULL)
  }
  d <- stats::dist(zs)
  rows_k <- lapply(seq_len(k_max), function(k) {
    fit <- with_seed(seed, stats::kmeans(zs, centers = k, nstart = nstart, iter.max = 50L))
    sil <- if (k >= 2L) mean(cluster::silhouette(fit$cluster, d)[, "sil_width"]) else NA_real_
    data.frame(k = k, within_ss = fit$tot.withinss, within_pct = 100 * fit$tot.withinss / fit$totss,
               silhouette = sil)
  })
  list(table = do.call(rbind, rows_k), n = length(rows))
}

# Points of the factorial plane: scores of the two axes and the colour value
# of the same rows (rows index the complete cases).
plane_points <- function(scores, x_axis, y_axis, rows, colour = NULL) {
  points <- data.frame(x = scores[rows, x_axis], y = scores[rows, y_axis])
  if (!is.null(colour)) points$colour <- colour[rows]
  points
}

# One row per group: size, share and 1/n mean of each column of x (n, p), the
# variables that define the groups.
cluster_profiles <- function(x, cluster) {
  groups <- levels(cluster)
  rows <- lapply(groups, function(g) {
    in_g <- cluster == g
    row <- data.frame(group = g, n = sum(in_g), share_pct = 100 * mean(in_g))
    for (v in colnames(x)) {
      row[[v]] <- mean_1n(x[in_g, v])
    }
    row
  })
  do.call(rbind, rows)
}
