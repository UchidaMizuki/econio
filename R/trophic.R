#' Trophic levels and trophic incoherence
#'
#' Network measures of where each industry sits in the domestic production
#' hierarchy, following the directed-network trophic level of MacKay, Johnson
#' and Sansom (2020).
#'
#' The table is first converted to a noncompetitive import type table with
#' [io_table_to_noncompetitive_import()] so that the industry-by-industry block
#' holds purely domestic intermediate transactions. These transactions are
#' treated as a weighted directed network `w[i, j]` (the flow from industry `i`
#' to industry `j`), and the trophic level `h` solves the Laplacian system
#'
#' \deqn{(\mathrm{diag}(u) - (W + W^\top))\,h = v,}
#'
#' where `u` is the total weight (in plus out) of each node and `v` is its
#' imbalance (in minus out). The Laplacian is singular, so the levels are only
#' determined up to an additive constant; they are centered so that their
#' weighted mean is 0, \eqn{\sum_i u_i h_i = 0}. A negative level means an
#' industry sits upstream of the weighted average, and a positive level means
#' it sits downstream. Because `u` includes transactions within an industry,
#' merging industries with equal levels leaves `u`'s total and therefore the
#' levels of the other industries unchanged.
#'
#' If the network (treating each transaction as an undirected link) has
#' separate parts, the levels are centered within each part, and levels in
#' different parts are not comparable. An industry without transactions with
#' any other industry (e.g. with zero output in a regional table) forms a part
#' of its own, with level 0. The trophic incoherence doesn't depend on the
#' centering, so it covers all parts.
#'
#' Value-added and final-demand sectors are not nodes and do not receive a
#' trophic level, but they are **not** ignored: because the table balances, an
#' industry's imbalance equals `(final demand + exports) - (value added +
#' imports)`. Primary, value-added-heavy industries therefore receive low
#' trophic levels and final-demand-facing industries receive high ones (the
#' level increases with distance from primary inputs).
#'
#' `io_trophic_incoherence()` returns the trophic incoherence
#'
#' \deqn{F_0 = \frac{\sum_{ij} w_{ij} (h_j - h_i - 1)^2}{\sum_{ij} w_{ij}},}
#'
#' a scalar in `[0, 1]`-ish range that is 0 when the network is perfectly
#' coherent (every edge spans exactly one level) and larger when production
#' contains more cycles and feedback.
#'
#' @section Direct and indirect paths:
#' `r lifecycle::badge("experimental")`
#'
#' With `paths = "all"`, indirect transactions are included as well, using the
#' extension of MacKay, Johnson and Sansom (2020, section 7) to arbitrary
#' target level differences \eqn{\tau_{ij}}:
#'
#' \deqn{F_0 = \min_h \frac{\sum_{ij} w_{ij} (h_j - h_i - \tau_{ij})^2}
#' {\sum_{ij} w_{ij} \tau_{ij}^2}.}
#'
#' Let \eqn{Z_n = A^n \mathrm{diag}(x)} be the transactions along paths of
#' length `n`, where `A` is the domestic input coefficient matrix and `x` the
#' domestic output. The edge weights are all direct and indirect transactions,
#' \eqn{W = \sum_{n \ge 1} Z_n = (L - I) \mathrm{diag}(x)}, where `L` is the
#' Leontief inverse, and the targets are the average propagation lengths
#' \eqn{\tau_{ij} = \sum_n n (Z_n)_{ij} / W_{ij} = [L (L - I)]_{ij} / (L -
#' I)_{ij}} (Dietzenbacher, Romero Luna and Bosma, 2005). With `paths =
#' "direct"`, \eqn{W} is the direct transactions and \eqn{\tau_{ij} = 1}, which
#' gives the definitions above. The levels also minimize the sum over paths
#' \eqn{\sum_n \sum_{ij} (Z_n)_{ij} (h_j - h_i - n)^2}, i.e. each path of length
#' `n` targets a level difference of `n`. The problem is equivalent to the
#' Helmholtz-Hodge decomposition of the flows \eqn{W_{ij} \tau_{ij}} with
#' conductivities \eqn{W_{ij}} (Kichikawa et al., 2019; MacKay, Johnson and
#' Sansom, 2020, appendix A.14).
#'
#' Merging industries with equal levels leaves the other levels unchanged only
#' if `W` and \eqn{W_{ij} \tau_{ij}} are computed from the disaggregated table
#' and then summed: the Leontief inverse of an aggregated table is not the
#' aggregate of the disaggregated one.
#'
#' The sums over paths converge only if the spectral radius of `A` is less
#' than 1, which holds when every industry has positive value added plus
#' imports. Otherwise, the functions abort.
#'
#' @section Path ends:
#' `r lifecycle::badge("experimental")`
#'
#' `path_ends` restricts the network to the paths that start from value added
#' and imports, end at final demand and exports, or both. Under the
#' proportionality assumption, this multiplies the weights by the shares of
#' value added plus imports `v` in total input and of final demand plus exports
#' `f` in total output, \eqn{\mathrm{diag}(v / x) \, W \, \mathrm{diag}(f /
#' x)}, where the share of an unrestricted end is 1. The target level
#' differences are unchanged. The imbalances then no longer equal `f - v`, as
#' value added and final demand only enter through the weights.
#'
#' The functions abort if `v` or `f` is negative at a restricted end, e.g.
#' with a large decrease in inventories, since the weights would be negative.
#'
#' @param data An `econ_io_table` object.
#' @param paths A scalar character. `"direct"` (the default) uses the direct
#' domestic intermediate transactions, each targeting a level difference of 1.
#' `"all"` (experimental) uses all direct and indirect transactions, each
#' targeting its average propagation length.
#' @param path_ends A scalar character. `"none"` (the default) uses all paths.
#' `"input"`, `"output"` and `"both"` (experimental) restrict the network to
#' the paths that start from value added and imports, end at final demand and
#' exports, or both; see the "Path ends" section.
#'
#' @return
#' * `io_trophic_level()`: a `dibble` with one trophic level per industry.
#' * `io_trophic_incoherence()`: a scalar numeric.
#'
#' @references
#' Dietzenbacher, E., Romero Luna, I. and Bosma, N. S. (2005). Using average
#' propagation lengths to identify production chains in the Andalusian economy.
#' *Estudios de Economía Aplicada*, 23(2), 405-422.
#'
#' Kichikawa, Y., Iyetomi, H., Iino, T. and Inoue, H. (2019). Community
#' structure based on circular flow in a large-scale transaction network.
#' *Applied Network Science*, 4, 92.
#'
#' MacKay, R. S., Johnson, S. and Sansom, B. (2020). How directed is a directed
#' network? *Royal Society Open Science*, 7(9), 201138.
#'
#' @examples
#' \dontrun{
#' io_trophic_level(iotable)
#' io_trophic_incoherence(iotable)
#' io_trophic_level(iotable, paths = "all")
#' io_trophic_level(iotable, path_ends = "both")
#' }
#'
#' @name io_trophic
NULL

#' @rdname io_trophic
#' @export
io_trophic_level <- function(
  data,
  paths = c("direct", "all"),
  path_ends = c("none", "input", "output", "both")
) {
  trophic <- io_trophic(io_network(data, paths, path_ends))
  dibble::dibble(trophic$level, .dim_names = list(industry = trophic$dim_name))
}

#' @rdname io_trophic
#' @export
io_trophic_incoherence <- function(
  data,
  paths = c("direct", "all"),
  path_ends = c("none", "input", "output", "both")
) {
  network <- io_network(data, paths, path_ends)
  level <- io_trophic(network)$level
  level_diff <- outer(level, level, \(from, to) to - from)
  sum(network$weight * (level_diff - network$path_length)^2) /
    sum(network$weight * network$path_length^2)
}

io_trophic <- function(network) {
  # `v` in `Λ h = v`, which is in minus out for direct transactions.
  length_weight <- network$weight * network$path_length
  imbalance <- colSums(length_weight) - rowSums(length_weight)

  # The Laplacian is singular, with one zero eigenvalue per connected part of
  # the network, so the levels are only defined up to an additive constant in
  # each part. The solution minimizing `h' D h` with `D = diag(u)` satisfies
  # `sum(u * h) = 0` in each part. With `g = D^(1/2) h`, it is the
  # minimum-norm solution of `N g = D^(-1/2) v` for the normalized Laplacian
  # `N`, i.e. `h = D^(-1/2) N⁺ D^(-1/2) v` with its pseudo-inverse `N⁺`.
  decomposition <- io_laplacian_eigen(network)
  scale <- decomposition$scale
  nonzero <- !decomposition$zero
  vectors <- decomposition$vectors[, nonzero, drop = FALSE]
  values <- decomposition$values[nonzero]
  level <- scale *
    (vectors %*% (crossprod(vectors, scale * imbalance) / values))

  list(
    dim_name = network$dim_name,
    level = as.vector(level)
  )
}
