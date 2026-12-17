test_that("io_trophic_level is centered to a weighted mean of 0", {
  for (name in c(
    "regional_noncompetitive_import",
    "regional_competitive_import",
    "multiregional_competitive_import"
  )) {
    iotable <- read_iotable_dummy(name)
    network <- suppressMessages(io_network(iotable))
    total_weight <- network$total_weight

    actual <- suppressMessages(as.numeric(as.matrix(io_trophic_level(iotable))))
    expect_equal(sum(total_weight * actual), 0)
    expect_all_true(is.finite(actual))
  }
})

test_that("io_trophic_incoherence is a scalar in [0, 1]", {
  for (name in c(
    "regional_noncompetitive_import",
    "regional_competitive_import"
  )) {
    iotable <- suppressMessages(read_iotable_dummy(name))
    for (paths in c("direct", "all")) {
      f0 <- suppressMessages(io_trophic_incoherence(iotable, paths = paths))
      expect_length(f0, 1L)
      expect_gte(f0, 0)
      expect_lte(f0, 1)
    }
  }
})

test_that("io_trophic_level solves the Laplacian system", {
  for (name in c(
    "regional_noncompetitive_import",
    "multiregional_competitive_import"
  )) {
    iotable <- suppressMessages(read_iotable_dummy(name))
    network <- suppressMessages(io_network(iotable))
    imbalance <- colSums(network$weight) - rowSums(network$weight)

    level <- io_trophic(network)$level
    expect_equal(as.vector(network$laplacian %*% level), imbalance)
  }
})

test_that("io_trophic_level matches the pseudo-inverse solution", {
  iotable <- read_iotable_dummy("multiregional_competitive_import")
  network <- suppressMessages(io_network(iotable))
  imbalance <- colSums(network$weight) - rowSums(network$weight)

  decomposition <- eigen(network$laplacian, symmetric = TRUE)
  values <- decomposition$values
  inverse_values <- ifelse(values > 1e-8 * max(values), 1 / values, 0)
  expected <- decomposition$vectors %*%
    (inverse_values * crossprod(decomposition$vectors, imbalance))
  total_weight <- network$total_weight
  expected <- as.vector(
    expected - sum(total_weight * expected) / sum(total_weight)
  )

  actual <- suppressMessages(as.numeric(as.matrix(io_trophic_level(iotable))))
  expect_equal(actual, expected)
})

test_that("io_trophic gives exact levels for a coherent chain", {
  weight <- rbind(c(0, 5, 0), c(0, 0, 5), c(0, 0, 0))
  network <- io_network(get_iotable_weight(weight))
  # u = (5, 10, 5), so the weighted mean of (0, 1, 2) is 1.
  expect_equal(io_trophic(network)$level, c(-1, 0, 1))
})

test_that("io_trophic matches the two-industry closed form", {
  weight <- rbind(c(4, 3), c(1, 7))
  network <- io_network(get_iotable_weight(weight))
  # h_2 - h_1 = (3 - 1) / (3 + 1) = 0.5, centered with u = (12, 18).
  expect_equal(io_trophic(network)$level, c(-0.3, 0.2))
})

test_that("io_trophic leaves other levels unchanged when merging industries with equal levels", {
  # Industries 2 and 3 are symmetric, so they have equal levels.
  weight <- rbind(
    c(0, 1, 1, 0),
    c(0, 0, 1, 1),
    c(0, 1, 0, 1),
    c(0, 0, 0, 0)
  )
  network <- io_network(get_iotable_weight(weight))
  level <- io_trophic(network)$level
  expect_equal(level[[2]], level[[3]])

  # Merging them turns their mutual transactions into a self-loop.
  merge <- rbind(c(1, 0, 0, 0), c(0, 1, 1, 0), c(0, 0, 0, 1))
  weight_merged <- merge %*% weight %*% t(merge)
  network_merged <- io_network(get_iotable_weight(weight_merged))
  expect_equal(io_trophic(network_merged)$level, level[c(1, 2, 4)])
})

test_that("io_trophic returns 0 for a single industry", {
  network <- io_network(get_iotable_weight(matrix(3)))
  expect_equal(io_trophic(network)$level, 0)
})

test_that("io_trophic is invariant to the unit of the table", {
  iotable <- read_iotable_dummy("multiregional_competitive_import")
  network <- suppressMessages(io_network(iotable))
  expected <- io_trophic(network)$level

  for (unit in c(1e-6, 1e9)) {
    network_scaled <- io_network_weight(
      network$weight * unit,
      path_length = 1,
      dim_name = network$dim_name
    )
    expect_equal(io_trophic(network_scaled)$level, expected)
  }
})

test_that("io_trophic agrees with the bordered system on connected networks", {
  # The levels solve `Λ h = v` subject to `sum(u * h) = 0`.
  for (type in c(
    "regional_noncompetitive_import",
    "multiregional_competitive_import"
  )) {
    iotable <- read_iotable_dummy(type)
    for (paths in c("direct", "all")) {
      network <- io_network(iotable, paths)
      length_weight <- network$weight * network$path_length
      imbalance <- colSums(length_weight) - rowSums(length_weight)
      u <- network$total_weight
      n <- length(u)
      bordered <- rbind(cbind(network$laplacian, u), c(u, 0))
      expected <- solve(bordered, c(imbalance, 0))[seq_len(n)]
      expect_equal(io_trophic(network)$level, unname(expected))
    }
  }
})

test_that("io_trophic_level gives 0 to an industry with no links to others", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  # Industry 1 keeps its own transactions.
  iotable[1, 2:3] <- 0
  iotable[2:3, 1] <- 0
  weight <- as.matrix(io_inter_industry(iotable))
  network <- io_network(get_iotable_weight(weight[-1, -1]))
  level <- c(0, io_trophic(network)$level)
  level_diff <- outer(level, level, \(from, to) to - from)

  expect_equal(as.vector(as.matrix(io_trophic_level(iotable))), level)
  expect_equal(
    io_trophic_incoherence(iotable),
    sum(weight * (level_diff - 1)^2) / sum(weight)
  )
})

test_that("io_trophic centers the levels within each part of a disconnected network", {
  weight <- rbind(
    c(0, 1, 0, 0),
    c(1, 0, 0, 0),
    c(0, 0, 0, 2),
    c(0, 0, 0, 0)
  )
  network <- io_network(get_iotable_weight(weight))
  expect_equal(io_trophic(network)$level, c(0, 0, -0.5, 0.5))
})

test_that("io_trophic_level agrees with numerically minimizing the trophic objective", {
  iotable <- read_iotable_dummy("multiregional_competitive_import")
  weight <- suppressMessages(io_network(iotable))$weight

  objective <- function(level) {
    sum(weight * (outer(level, level, \(from, to) to - from) - 1)^2)
  }
  optimum <- optim(
    rep(0, nrow(weight)),
    objective,
    method = "BFGS",
    control = list(reltol = 1e-14)
  )
  total_weight <- rowSums(weight) + colSums(weight)
  expected <- optimum$par -
    sum(total_weight * optimum$par) / sum(total_weight)

  actual <- suppressMessages(as.numeric(as.matrix(io_trophic_level(iotable))))
  # `optim()` stops once the objective barely changes, so its solution is only
  # accurate to about 1e-5.
  expect_equal(actual, expected, tolerance = 1e-4)
  # The objective is convex, so a zero gradient means a minimum.
  residual <- weight * (outer(actual, actual, \(from, to) to - from) - 1)
  expect_equal(colSums(residual), rowSums(residual))
  expect_equal(
    center_within_parts(actual, total_weight, rep(1, length(actual))),
    actual
  )
  # Allow for rounding: the analytic solution must not be worse than optim().
  expect_lte(objective(actual), optimum$value * (1 + sqrt(.Machine$double.eps)))
  expect_equal(
    suppressMessages(io_trophic_incoherence(iotable)),
    optimum$value / sum(weight)
  )
})

test_that("io_trophic_level agrees with numerically minimizing the trophic objective on a disconnected network", {
  disconnected <- get_iotable_disconnected()
  network <- io_network(disconnected$iotable)
  weight <- network$weight

  objective <- function(level) {
    sum(weight * (outer(level, level, \(from, to) to - from) - 1)^2)
  }
  optimum <- optim(
    rep(0, nrow(weight)),
    objective,
    method = "BFGS",
    control = list(reltol = 1e-14)
  )
  expected <- center_within_parts(
    optimum$par,
    network$total_weight,
    disconnected$part
  )

  actual <- as.numeric(as.matrix(io_trophic_level(disconnected$iotable)))
  expect_equal(actual, expected, tolerance = 1e-4)
  residual <- weight * (outer(actual, actual, \(from, to) to - from) - 1)
  expect_equal(colSums(residual), rowSums(residual))
  expect_equal(
    center_within_parts(actual, network$total_weight, disconnected$part),
    actual
  )
  expect_lte(objective(actual), optimum$value * (1 + sqrt(.Machine$double.eps)))
  expect_equal(
    io_trophic_incoherence(disconnected$iotable),
    optimum$value / sum(weight)
  )
})

test_that("io_trophic_incoherence with paths = \"direct\" is F_0", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  weight <- io_network(iotable)$weight
  level <- as.numeric(as.matrix(io_trophic_level(iotable)))
  level_diff <- outer(level, level, \(from, to) to - from)

  expect_equal(
    io_trophic_incoherence(iotable, paths = "direct"),
    sum(weight * (level_diff - 1)^2) / sum(weight)
  )
})

test_that("io_trophic matches the two-industry closed form with path lengths", {
  weight <- rbind(c(4, 3), c(1, 7))
  path_length <- rbind(c(1.25, 2), c(3, 9 / 7))
  network <- io_network_weight(
    weight,
    path_length = path_length,
    dim_name = tibble::tibble(sector = 1:2)
  )
  # h_2 - h_1 = (3 * 2 - 1 * 3) / (3 + 1) = 0.75, centered with u = (12, 18).
  expect_equal(io_trophic(network)$level, c(-0.45, 0.3))
})

test_that("io_trophic with paths = \"all\" leaves other levels unchanged when merging path weights", {
  weight <- rbind(
    c(0, 1, 1, 0),
    c(0, 0, 1, 1),
    c(0, 1, 0, 1),
    c(0, 0, 0, 0)
  )
  iotable <- get_iotable_weight(weight, c(3, 4, 4, 4))
  network <- io_network(iotable, paths = "all")
  level <- io_trophic(network)$level
  expect_equal(level[[2]], level[[3]])

  merge <- rbind(c(1, 0, 0, 0), c(0, 1, 1, 0), c(0, 0, 0, 1))
  aggregate <- \(x) merge %*% x %*% t(merge)
  weight_merged <- aggregate(network$weight)
  path_length_merged <- aggregate(network$weight * network$path_length) /
    weight_merged
  path_length_merged[weight_merged == 0] <- 0
  network_merged <- io_network_weight(
    weight_merged,
    path_length = path_length_merged,
    dim_name = tibble::tibble(sector = 1:3)
  )
  expect_equal(io_trophic(network_merged)$level, level[c(1, 2, 4)])
})

test_that("io_trophic with paths = \"all\" agrees with numerically minimizing the path and target objectives", {
  iotable <- read_iotable_dummy("multiregional_noncompetitive_import")
  transactions <- get_path_transactions(iotable, 100)
  weight <- Reduce(`+`, transactions)
  path_length <- Reduce(`+`, Map(`*`, seq_along(transactions), transactions)) /
    weight
  level_diff <- \(level) outer(level, level, \(from, to) to - from)

  # Each path of length `n` targets a level difference of `n`.
  path_objective <- function(level) {
    sum(purrr::imap_dbl(
      transactions,
      \(z, n) sum(z * (level_diff(level) - n)^2)
    ))
  }
  # Each edge targets its average propagation length (MacKay et al., 2020,
  # section 7).
  target_objective <- function(level) {
    sum(weight * (level_diff(level) - path_length)^2)
  }
  total_weight <- rowSums(weight) + colSums(weight)
  actual <- as.numeric(as.matrix(io_trophic_level(iotable, paths = "all")))
  # Both objectives have the gradient of the target objective.
  residual <- weight * (level_diff(actual) - path_length)
  expect_equal(colSums(residual), rowSums(residual))
  expect_equal(
    center_within_parts(actual, total_weight, rep(1, length(actual))),
    actual
  )

  for (objective in list(path_objective, target_objective)) {
    optimum <- optim(
      rep(0, nrow(weight)),
      objective,
      method = "BFGS",
      control = list(reltol = 1e-14)
    )
    expected <- optimum$par -
      sum(total_weight * optimum$par) / sum(total_weight)
    expect_equal(actual, expected, tolerance = 1e-4)
    expect_lte(
      objective(actual),
      optimum$value * (1 + sqrt(.Machine$double.eps))
    )
  }
  # `optimum` is now the minimum of the target objective.
  expect_equal(
    io_trophic_incoherence(iotable, paths = "all"),
    optimum$value / sum(weight * path_length^2)
  )
})

test_that("io_trophic_incoherence satisfies 1 - F_0 = sum(W tau dh) / sum(W tau^2)", {
  iotable <- read_iotable_dummy("multiregional_competitive_import")
  for (paths in c("direct", "all")) {
    for (path_ends in c("none", "both")) {
      network <- io_network(iotable, paths = paths, path_ends = path_ends)
      level <- io_trophic(network)$level
      level_diff <- outer(level, level, \(from, to) to - from)
      length_weight <- network$weight * network$path_length

      expect_equal(
        1 -
          io_trophic_incoherence(iotable, paths = paths, path_ends = path_ends),
        sum(length_weight * level_diff) /
          sum(length_weight * network$path_length)
      )
    }
  }
})

test_that("io_trophic_level uses the network restricted to path ends", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  expect_equal(
    as.vector(as.matrix(io_trophic_level(iotable, path_ends = "both"))),
    io_trophic(io_network(iotable, path_ends = "both"))$level
  )
})

test_that("io_trophic_level validates paths", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  expect_snapshot(io_trophic_level(iotable, paths = "indirect"), error = TRUE)
})

test_that("io_trophic_level validates path_ends", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  expect_snapshot(io_trophic_level(iotable, path_ends = "start"), error = TRUE)
})
