test_that("io_spectral_embedding with normalized = FALSE returns the Fiedler vector", {
  for (name in c(
    "regional_noncompetitive_import",
    "regional_competitive_import"
  )) {
    iotable <- read_iotable_dummy(name)

    embedding <- io_spectral_embedding(iotable, normalized = FALSE)
    h <- as.numeric(as.matrix(embedding))

    expect_true(all(is.finite(h)))
    # The Fiedler vector is orthogonal to the constant vector.
    expect_equal(sum(h), 0)

    laplacian <- io_network(iotable)$laplacian
    eigenvalues <- sort(eigen(laplacian, symmetric = TRUE)$values)
    # A unit eigenvector's Dirichlet energy equals its eigenvalue; the Fiedler
    # vector attains the smallest non-zero one.
    expect_equal(as.numeric(t(h) %*% laplacian %*% h), eigenvalues[[2]])
  }
})

test_that("io_spectral_embedding solves the normalized generalized eigenproblem", {
  for (name in c(
    "regional_noncompetitive_import",
    "multiregional_competitive_import"
  )) {
    iotable <- suppressMessages(read_iotable_dummy(name))
    network <- suppressMessages(io_network(iotable))
    total_weight <- network$total_weight

    embedding <- suppressMessages(io_spectral_embedding(iotable, dims = 2))
    h <- matrix(as.numeric(as.matrix(embedding)), ncol = 2)

    expect_equal(as.vector(crossprod(total_weight, h)), c(0, 0))
    expect_equal(crossprod(h, total_weight * h), diag(2))

    eigenvalue <- diag(crossprod(h, network$laplacian %*% h))
    expect_equal(
      network$laplacian %*% h,
      total_weight * h %*% diag(eigenvalue)
    )

    eigenvalues <- sort(Re(
      eigen(
        network$laplacian / total_weight,
        only.values = TRUE
      )$values
    ))
    expect_equal(eigenvalue, eigenvalues[2:3])
    expect_gte(min(eigenvalues), -1e-12)
    expect_lte(max(eigenvalues), 2)
  }
})

test_that("io_spectral_embedding gives NA to an industry with no links to others", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  iotable_isolated <- iotable
  iotable_isolated[1, 1:3] <- 0
  iotable_isolated[1:3, 1] <- 0
  # Industry 1 keeps its own transactions, which don't affect the others.
  iotable_self_loop <- iotable
  iotable_self_loop[1, 2:3] <- 0
  iotable_self_loop[2:3, 1] <- 0

  for (normalized in c(TRUE, FALSE)) {
    h <- as.vector(as.matrix(
      io_spectral_embedding(iotable_isolated, normalized = normalized)
    ))
    expect_equal(h[[1]], NA_real_)
    expect_all_true(is.finite(h[-1]))
    expect_equal(
      as.vector(as.matrix(
        io_spectral_embedding(iotable_self_loop, normalized = normalized)
      )),
      h
    )
  }
})

test_that("io_spectral_embedding is non-zero on one part of a disconnected network", {
  iotable <- read_iotable_dummy("multiregional_noncompetitive_import")
  # No intermediate transactions between region 1 and the other regions.
  iotable[1:3, c(7:9, 13:15)] <- 0
  iotable[c(7:9, 13:15), 1:3] <- 0
  h <- as.vector(as.matrix(io_spectral_embedding(iotable)))
  region_1 <- 1:3
  expect_lt(min(max(abs(h[region_1])), max(abs(h[-region_1]))), 1e-12)
})

test_that("io_spectral_embedding validates normalized", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  expect_snapshot(
    io_spectral_embedding(iotable, normalized = "yes"),
    error = TRUE
  )
})

test_that("io_spectral_embedding returns an industry by component array", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  embedding <- io_spectral_embedding(iotable, dims = 2)
  dim_names <- dimnames(embedding)
  expect_equal(names(dim_names), c("industry", "component"))
  expect_length(dim_names$component, 2)
})

test_that("io_spectral_embedding runs on multiregional tables", {
  iotable <- read_iotable_dummy("multiregional_competitive_import")
  h <- as.numeric(as.matrix(io_spectral_embedding(iotable)))
  expect_true(all(is.finite(h)))
})

test_that("io_spectral_embedding validates dims", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  expect_snapshot(io_spectral_embedding(iotable, dims = 0), error = TRUE)
})

test_that("io_spectral_embedding agrees with numerically minimizing the Dirichlet energy", {
  iotable <- read_iotable_dummy("multiregional_competitive_import")
  for (paths in c("direct", "all")) {
    network <- suppressMessages(io_network(iotable, paths = paths))
    laplacian <- network$laplacian
    total_weight <- network$total_weight

    for (normalized in c(TRUE, FALSE)) {
      constraint_weight <- if (normalized) {
        total_weight
      } else {
        rep(1, nrow(laplacian))
      }

      # Minimize the Rayleigh quotient h' L h / h' D h over h orthogonal to the
      # constant vector in the D inner product.
      project <- function(z) {
        z - sum(constraint_weight * z) / sum(constraint_weight)
      }
      quotient <- function(z) {
        h <- project(z)
        sum(h * (laplacian %*% h)) / sum(constraint_weight * h^2)
      }
      gradient <- function(z) {
        h <- project(z)
        norm <- sum(constraint_weight * h^2)
        grad_h <- 2 *
          (as.vector(laplacian %*% h) - quotient(z) * constraint_weight * h) /
          norm
        grad_h - sum(grad_h) * constraint_weight / sum(constraint_weight)
      }
      set.seed(1)
      optimum <- optim(
        rnorm(nrow(laplacian)),
        quotient,
        gradient,
        method = "BFGS",
        control = list(reltol = 1e-16, maxit = 1000)
      )
      actual <- suppressMessages(as.numeric(as.matrix(io_spectral_embedding(
        iotable,
        normalized = normalized,
        paths = paths
      ))))
      expected <- project(optimum$par)
      expected <- expected / sqrt(sum(constraint_weight * expected^2))
      expected <- expected * sign(expected[which.max(abs(expected))])

      expect_equal(sum(actual * (laplacian %*% actual)), optimum$value)
      # `optim()` stops once the quotient barely changes, so its solution is
      # only accurate to about 1e-5.
      expect_equal(actual, expected, tolerance = 1e-4)
      # A stationary point of the quotient solves `L h = lambda D h`.
      expect_equal(
        as.vector(laplacian %*% actual),
        optimum$value * constraint_weight * actual
      )
      expect_equal(project(actual), actual)
      expect_equal(sum(constraint_weight * actual^2), 1)
      expect_gt(actual[which.max(abs(actual))], 0)
    }
  }
})

test_that("io_spectral_embedding agrees with numerically minimizing the Dirichlet energy on a disconnected network", {
  disconnected <- get_iotable_disconnected()
  network <- io_network(disconnected$iotable)
  laplacian <- network$laplacian

  for (normalized in c(TRUE, FALSE)) {
    constraint_weight <- if (normalized) {
      network$total_weight
    } else {
      rep(1, nrow(laplacian))
    }

    # Minimize the Rayleigh quotient over h orthogonal to the constant vector
    # of each part in the D inner product.
    project <- function(z) {
      center_within_parts(z, constraint_weight, disconnected$part)
    }
    quotient <- function(z) {
      h <- project(z)
      sum(h * (laplacian %*% h)) / sum(constraint_weight * h^2)
    }
    set.seed(1)
    optimum <- optim(
      rnorm(nrow(laplacian)),
      quotient,
      method = "BFGS",
      control = list(reltol = 1e-16, maxit = 2000)
    )
    actual <- as.numeric(as.matrix(io_spectral_embedding(
      disconnected$iotable,
      normalized = normalized
    )))
    # The industry without links has no position.
    is_isolated <- disconnected$part == 2
    expect_all_true(is.na(actual[is_isolated]))
    actual[is_isolated] <- 0
    expected <- project(optimum$par)
    expected <- expected / sqrt(sum(constraint_weight * expected^2))
    expected <- expected * sign(expected[which.max(abs(expected))])

    expect_equal(sum(actual * (laplacian %*% actual)), optimum$value)
    expect_equal(actual, expected, tolerance = 1e-4)
    expect_equal(
      as.vector(laplacian %*% actual),
      optimum$value * constraint_weight * actual
    )
    expect_equal(project(actual), actual)
    expect_equal(sum(constraint_weight * actual^2), 1)
    expect_gt(actual[which.max(abs(actual))], 0)
  }
})

test_that("io_spectral_embedding uses the network restricted to path ends", {
  iotable <- read_iotable_dummy("multiregional_noncompetitive_import")
  total_weight <- io_network(iotable, path_ends = "both")$total_weight

  h <- as.numeric(as.matrix(io_spectral_embedding(iotable, path_ends = "both")))
  expect_equal(sum(total_weight * h), 0)
  expect_equal(sum(total_weight * h^2), 1)
})

test_that("io_spectral_embedding with paths = \"all\" uses the all-path Laplacian", {
  iotable <- read_iotable_dummy("multiregional_noncompetitive_import")
  network <- io_network(iotable, paths = "all")
  total_weight <- network$total_weight

  h <- as.numeric(as.matrix(io_spectral_embedding(iotable, paths = "all")))
  expect_equal(sum(total_weight * h), 0)
  expect_equal(sum(total_weight * h^2), 1)

  eigenvalue <- sum(h * (network$laplacian %*% h))
  expect_equal(
    as.vector(network$laplacian %*% h),
    eigenvalue * total_weight * h
  )
  eigenvalues <- sort(Re(
    eigen(network$laplacian / total_weight, only.values = TRUE)$values
  ))
  expect_equal(eigenvalue, eigenvalues[[2]])
})

test_that("io_spectral_embedding orients the first component like `reference`", {
  iotable <- read_iotable_dummy("multiregional_noncompetitive_import")
  embedding <- io_spectral_embedding(iotable, dims = 2)
  fiedler <- io_spectral_embedding(iotable)
  h <- matrix(as.numeric(as.matrix(embedding)), ncol = 2)

  as_numeric <- \(x) as.numeric(as.matrix(x))
  expect_equal(
    as_numeric(io_spectral_embedding(iotable, reference = fiedler)),
    h[, 1]
  )
  expect_equal(
    as_numeric(io_spectral_embedding(iotable, reference = -fiedler)),
    -h[, 1]
  )
  flipped <- io_spectral_embedding(iotable, dims = 2, reference = -fiedler)
  expect_equal(
    matrix(as.numeric(as.matrix(flipped)), ncol = 2),
    cbind(-h[, 1], h[, 2])
  )
})

test_that("io_spectral_embedding validates `reference`", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  other <- io_spectral_embedding(
    read_iotable_dummy("multiregional_noncompetitive_import")
  )
  expect_error(
    io_spectral_embedding(iotable, reference = other),
    class = "rlang_error"
  )
  expect_error(
    io_spectral_embedding(iotable, reference = 1),
    class = "rlang_error"
  )
  # A reference without values for the industries of `iotable`.
  missing <- io_spectral_embedding(iotable) * NA
  expect_error(
    io_spectral_embedding(iotable, reference = missing),
    class = "rlang_error"
  )
})

test_that("io_spectral_cluster numbers k groups by their mean Fiedler vector", {
  iotable <- read_iotable_dummy("multiregional_noncompetitive_import")
  group <- io_spectral_cluster(iotable, k = 3)
  expect_equal(
    dimnames(group),
    dimnames(io_spectral_embedding(iotable))
  )

  group <- as.integer(as.matrix(group))
  expect_equal(sort(unique(group)), 1:3)
  fiedler <- as.numeric(as.matrix(io_spectral_embedding(iotable)))
  expect_equal(order(tapply(fiedler, group, mean)), 1:3)

  reversed <- io_spectral_cluster(
    iotable,
    k = 3,
    reference = -io_spectral_embedding(iotable)
  )
  expect_equal(as.integer(as.matrix(reversed)), 4L - group)
})

test_that("io_spectral_cluster clusters the unit rows of the k smallest eigenvectors", {
  iotable <- read_iotable_dummy("multiregional_noncompetitive_import")
  k <- 3
  network <- io_network(iotable)
  total_weight <- network$total_weight

  # The eigenvectors of the symmetric normalized Laplacian, the trivial one
  # `sqrt(u / U)` included (Ng, Jordan and Weiss, 2002).
  scale <- 1 / sqrt(total_weight)
  decomposition <- eigen(
    network$laplacian * (scale %o% scale),
    symmetric = TRUE
  )
  n <- nrow(network$laplacian)
  embedding <- decomposition$vectors[, seq.int(n, n - k + 1)]
  embedding <- embedding / sqrt(rowSums(embedding^2))
  expected <- stats::cutree(
    stats::hclust(stats::dist(embedding), method = "ward.D2"),
    k = k
  )

  actual <- as.integer(as.matrix(io_spectral_cluster(iotable, k = k)))
  # The same partition, up to the numbering of the groups.
  expect_equal(nrow(unique(data.frame(actual, expected))), k)
})

test_that("io_spectral_cluster gives no group to an industry with no links to others", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  iotable[1, 1:3] <- 0
  iotable[1:3, 1] <- 0
  group <- as.integer(as.matrix(io_spectral_cluster(iotable, k = 2)))
  expect_equal(group[[1]], NA_integer_)
  expect_equal(sort(unique(group[-1])), 1:2)
})

test_that("io_spectral_cluster validates k", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  expect_error(io_spectral_cluster(iotable, k = 1), class = "rlang_error")
  expect_error(io_spectral_cluster(iotable, k = 100), class = "rlang_error")
})
