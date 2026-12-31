#' Laplacian spectral embedding
#'
#' `r lifecycle::badge("experimental")`
#'
#' Embeds the industries of the domestic production network into a
#' low-dimensional space by minimizing the graph Dirichlet energy
#'
#' \deqn{\sum_{ij} w_{ij} (h_i - h_j)^2 = h^\top \Lambda h,}
#'
#' where \eqn{\Lambda = \mathrm{diag}(u) - (W + W^\top)} is the symmetric graph
#' Laplacian and `u` is the total weight (in plus out) of each node.
#'
#' By default (`normalized = TRUE`), the energy is minimized subject to
#' \eqn{\sum_i u_i h_i = 0} and \eqn{\sum_i u_i h_i^2 = 1}, i.e. the
#' constraints are weighted by `u`. The minimizers solve the generalized
#' eigenproblem \eqn{\Lambda h = \lambda \, \mathrm{diag}(u) \, h}, whose
#' eigenvalues lie in `[0, 2]`. This is the normalized Laplacian used by
#' Laplacian eigenmaps (Belkin and Niyogi, 2003) and normalized cuts (Shi and
#' Malik, 2000). It prevents the embedding from concentrating on industries
#' with little intermediate trade. `u` is the same weight that centers
#' [io_trophic_level()].
#'
#' With `normalized = FALSE`, `h` is instead constrained to be orthonormal and
#' orthogonal to the constant vector, and the minimizers are the eigenvectors
#' of \eqn{\Lambda} itself.
#'
#' In both cases the eigenvectors associated with the smallest non-zero
#' eigenvalues are returned. With `dims = 1` this is the **Fiedler vector** of
#' a connected network. A disconnected network (treating each transaction as an
#' undirected link) has one zero eigenvalue per part, which are skipped, so
#' each eigenvector is generally non-zero on only one part. An industry without
#' transactions with any other industry (e.g. with zero output in a regional
#' table) forms a part of its own and has no position: it gets `NA` in every
#' component.
#'
#' Like [io_trophic_level()], the table is first converted to a noncompetitive
#' import type table with [io_table_to_noncompetitive_import()] so that the
#' industry-by-industry block holds purely domestic intermediate transactions,
#' which are treated as the edge weights `w[i, j]`.
#'
#' The embedding is **undirected**: it uses only the symmetrized weights
#' `W + Wt` and therefore captures industry clusters but not the direction of
#' production. It is complementary to the directed [io_trophic_level()]; pairing
#' the two gives a map of the production network with a clustering coordinate
#' (this function) and a flow level ([io_trophic_level()]).
#'
#' The sign of each eigenvector is arbitrary, so it is fixed deterministically
#' by orienting each component to make its largest-magnitude entry positive.
#' This doesn't orient the tables of different regions alike. To compare
#' tables, pass the embedding of one of them (e.g. the national table) as
#' `reference`: the first component is then flipped if its Spearman
#' correlation with `reference`, over the industries that both have a value
#' for, is negative. To flip the components by hand, negate the result, e.g.
#' `-io_spectral_embedding(data)`.
#'
#' @param data An `econ_io_table` object.
#' @param dims A scalar positive integer giving the number of embedding
#' dimensions (the number of smallest non-zero Laplacian eigenvectors to
#' return). By default, `1`, i.e. the Fiedler vector.
#' @param normalized A scalar logical. If `TRUE` (the default), use the
#' normalized Laplacian, weighting the constraints by the total weight of each
#' industry. If `FALSE`, use the unnormalized Laplacian.
#' @param paths A scalar character. `"direct"` (the default) weights the network by the
#' direct domestic intermediate transactions. `"all"` (experimental) weights it
#' by all direct and indirect transactions, \eqn{(L - I) \mathrm{diag}(x)};
#' see the "Direct and indirect paths" section of [io_trophic_level()].
#' @param path_ends A scalar character. `"none"` (the default) uses all paths.
#' `"input"`, `"output"` and `"both"` (experimental) restrict the network to
#' the paths that start from value added and imports, end at final demand and
#' exports, or both; see the "Path ends" section of [io_trophic_level()].
#' @param reference `NULL` (the default) or a `dibble` with one value per
#' industry, e.g. from `io_spectral_embedding()` on another table whose
#' industries have the same names. The first component is oriented to
#' correlate positively with it (Spearman) over the industries that both have
#' a value for.
#'
#' @return A `dibble`. With `dims = 1`, one value per industry. With
#' `dims > 1`, an `industry` by `component` array.
#'
#' @references
#' Belkin, M. and Niyogi, P. (2003). Laplacian eigenmaps for dimensionality
#' reduction and data representation. *Neural Computation*, 15(6), 1373-1396.
#'
#' Shi, J. and Malik, J. (2000). Normalized cuts and image segmentation. *IEEE
#' Transactions on Pattern Analysis and Machine Intelligence*, 22(8), 888-905.
#'
#' @seealso [io_spectral_cluster()] to group industries, [io_trophic_level()]
#'
#' @examples
#' \dontrun{
#' io_spectral_embedding(iotable)
#' io_spectral_embedding(iotable, dims = 2)
#' io_spectral_embedding(iotable, normalized = FALSE)
#'
#' # Orient a regional table like the national one.
#' io_spectral_embedding(
#'   iotable_region,
#'   reference = io_spectral_embedding(iotable_nation)
#' )
#' }
#'
#' @export
io_spectral_embedding <- function(
  data,
  dims = 1,
  normalized = TRUE,
  paths = c("direct", "all"),
  path_ends = c("none", "input", "output", "both"),
  reference = NULL
) {
  rlang::check_bool(normalized)

  network <- io_network(data, paths, path_ends)

  # With `normalized = TRUE`, solve the generalized problem
  # `Λ h = λ diag(u) h` via the symmetric matrix
  # `diag(u)^(-1/2) Λ diag(u)^(-1/2)`, then back-transform.
  decomposition <- io_laplacian_eigen(network, normalized = normalized)
  n_nonzero <- sum(!decomposition$zero)

  rlang::check_number_whole(dims, min = 1, max = as.double(n_nonzero))

  eigenvectors <- io_spectral_vectors(network, decomposition, dims)
  if (!is.null(reference)) {
    eigenvectors[, 1] <- eigenvectors[, 1] *
      io_reference_sign(eigenvectors[, 1], network, reference)
  }
  eigenvectors[!io_is_linked(network), ] <- NA

  if (dims == 1) {
    dibble::dibble(
      as.vector(eigenvectors),
      .dim_names = list(industry = network$dim_name)
    )
  } else {
    dibble::dibble(
      as.vector(eigenvectors),
      .dim_names = list(
        industry = network$dim_name,
        component = seq_len(dims)
      )
    )
  }
}

#' Spectral clustering of industries
#'
#' `r lifecycle::badge("experimental")`
#'
#' Groups the industries of the domestic production network into `k` groups
#' by normalized spectral clustering (Ng, Jordan and Weiss, 2002), using Ward's
#' hierarchical clustering instead of k-means, so that the result is
#' deterministic.
#'
#' The industries are embedded with the `k` eigenvectors of the smallest
#' eigenvalues of the symmetric normalized Laplacian
#' \eqn{\mathrm{diag}(u)^{-1/2} \Lambda \mathrm{diag}(u)^{-1/2}} (see
#' [io_spectral_embedding()]): the trivial one, \eqn{\sqrt{u / U}} with
#' \eqn{U = \sum_i u_i}, and the `k - 1` that [io_spectral_embedding()] returns
#' with `dims = k - 1`. Each industry's row of the embedding is scaled to unit
#' length, and the rows are clustered with [stats::hclust()] (`"ward.D2"`) and
#' cut into `k` groups with [stats::cutree()].
#'
#' Scaling the rows to unit length is the step that distinguishes the method
#' of Ng, Jordan and Weiss (2002) from that of Shi and Malik (2000), which
#' clusters the rows of [io_spectral_embedding()] as they are. It removes the
#' differences in the lengths of the rows, which depend on the total weight of
#' each industry, so that industries are grouped by their direction alone.
#'
#' The groups are numbered from 1 to `k` in increasing order of their mean
#' Fiedler vector, i.e. of [io_spectral_embedding()] with `dims = 1` and the
#' same `reference`. To reverse the numbering, use
#' `k + 1 - io_spectral_cluster(data, k)`. An industry without transactions
#' with any other industry gets no group (`NA`).
#'
#' @inheritParams io_spectral_embedding
#' @param k A scalar whole number of at least 2 giving the number of groups.
#'
#' @return A `dibble` with one group (an integer from 1 to `k`, or `NA`) per
#' industry.
#'
#' @references
#' Ng, A. Y., Jordan, M. I. and Weiss, Y. (2002). On spectral clustering:
#' Analysis and an algorithm. *Advances in Neural Information Processing
#' Systems*, 14, 849-856.
#'
#' Shi, J. and Malik, J. (2000). Normalized cuts and image segmentation. *IEEE
#' Transactions on Pattern Analysis and Machine Intelligence*, 22(8), 888-905.
#'
#' von Luxburg, U. (2007). A tutorial on spectral clustering. *Statistics and
#' Computing*, 17(4), 395-416.
#'
#' @seealso [io_spectral_embedding()]
#'
#' @examples
#' \dontrun{
#' io_spectral_cluster(iotable, k = 8)
#' io_spectral_cluster(iotable, k = 8, paths = "all")
#' }
#'
#' @export
io_spectral_cluster <- function(
  data,
  k,
  paths = c("direct", "all"),
  path_ends = c("none", "input", "output", "both"),
  reference = NULL
) {
  network <- io_network(data, paths, path_ends)
  decomposition <- io_laplacian_eigen(network)
  n_nonzero <- sum(!decomposition$zero)
  is_linked <- io_is_linked(network)

  rlang::check_number_whole(
    k,
    min = 2,
    max = as.double(min(n_nonzero + 1, sum(is_linked)))
  )

  # Back-transformed eigenvectors `h = diag(u)^(-1/2) v` differ from the
  # eigenvectors `v` of the symmetric normalized Laplacian by a factor in each
  # row, which scaling the rows to unit length removes. The trivial `v` is
  # `sqrt(u / U)`, i.e. a constant `h`.
  eigenvectors <- io_spectral_vectors(network, decomposition, k - 1)
  if (!is.null(reference)) {
    eigenvectors[, 1] <- eigenvectors[, 1] *
      io_reference_sign(eigenvectors[, 1], network, reference)
  }
  total_weight <- sum(network$total_weight[is_linked])
  embedding <- cbind(1 / sqrt(total_weight), eigenvectors)
  embedding <- embedding[is_linked, , drop = FALSE]
  embedding <- embedding / sqrt(rowSums(embedding^2))

  tree <- stats::hclust(stats::dist(embedding), method = "ward.D2")
  cluster <- stats::cutree(tree, k = k)

  # Number the groups by their mean Fiedler vector.
  fiedler_mean <- tapply(eigenvectors[is_linked, 1], cluster, mean)
  group <- rep(NA_integer_, length(is_linked))
  group_number <- rank(fiedler_mean, ties.method = "first")
  group[is_linked] <- as.integer(group_number[cluster])

  dibble::dibble(group, .dim_names = list(industry = network$dim_name))
}

# Whether each industry has transactions with any other industry, i.e. a
# non-zero diagonal of the Laplacian. Transactions of an industry with itself
# cancel out of the Laplacian.
io_is_linked <- function(network) {
  diag(network$laplacian) > 0
}

# The `dims` eigenvectors of the smallest non-zero eigenvalues, the Fiedler
# vector first, back-transformed to `h`. The sign of an eigenvector is
# arbitrary; orient each to make its largest-magnitude entry positive.
io_spectral_vectors <- function(network, decomposition, dims) {
  n_nonzero <- sum(!decomposition$zero)
  # Eigenvalues are returned in decreasing order.
  columns <- seq.int(n_nonzero, n_nonzero - dims + 1)
  eigenvectors <- decomposition$vectors[, columns, drop = FALSE] *
    decomposition$scale

  signs <- apply(
    eigenvectors,
    2,
    function(column) sign(column[which.max(abs(column))])
  )
  sweep(eigenvectors, 2, signs, `*`)
}

# -1 if `x`, a value per industry of `network`, correlates negatively with
# `reference` (Spearman) over the linked industries that `reference` has a
# value for, and 1 otherwise.
io_reference_sign <- function(
  x,
  network,
  reference,
  call = rlang::caller_env()
) {
  reference_names <- dimnames(reference)
  if (
    length(reference_names) != 1L ||
      !identical(names(reference_names[[1L]]), names(network$dim_name))
  ) {
    cli::cli_abort(
      "{.arg reference} must be a dibble with one value per industry.",
      call = call
    )
  }

  index <- vctrs::vec_match(network$dim_name, reference_names[[1L]])
  reference <- as.vector(reference)[index]
  is_shared <- io_is_linked(network) & !is.na(reference)
  if (sum(is_shared) < 2L) {
    cli::cli_abort(
      "{.arg reference} must have a value for at least 2 industries with links.",
      call = call
    )
  }

  correlation <- stats::cor(
    x[is_shared],
    reference[is_shared],
    method = "spearman"
  )
  if (isTRUE(correlation < 0)) -1 else 1
}
