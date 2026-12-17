test_that("io_network() converts competitive import type tables silently", {
  iotable <- read_iotable_dummy("regional_competitive_import")
  expect_no_message(io_network(iotable))
})

test_that("io_network() aborts on negative transactions", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  iotable_negative <- iotable
  iotable_negative[1, 1] <- -99

  expect_snapshot(io_network(iotable_negative), error = TRUE)
})

test_that("io_network(paths = \"all\") gives all-path weights and average propagation lengths", {
  iotable <- read_iotable_dummy("multiregional_noncompetitive_import")
  network <- io_network(iotable, paths = "all")

  transactions <- get_path_transactions(iotable, 200)
  weight <- Reduce(`+`, transactions)
  expect_equal(network$weight, weight)
  expect_equal(
    network$path_length,
    Reduce(`+`, Map(`*`, seq_along(transactions), transactions)) / weight
  )
})

test_that("io_network() weights paths by the shares at their ends", {
  weight <- rbind(c(1, 2), c(3, 4))
  iotable <- get_iotable_weight(weight, c(10, 20))
  # v = x - colSums(Z) = (6, 14) and f = x - rowSums(Z) = (7, 13).
  input_share <- diag(c(6 / 10, 14 / 20))
  output_share <- diag(c(7 / 10, 13 / 20))

  for (paths in c("direct", "all")) {
    network <- io_network(iotable, paths = paths)
    expect_equal(
      io_network(iotable, paths = paths, path_ends = "input")$weight,
      input_share %*% network$weight
    )
    expect_equal(
      io_network(iotable, paths = paths, path_ends = "output")$weight,
      network$weight %*% output_share
    )
    network_both <- io_network(iotable, paths = paths, path_ends = "both")
    expect_equal(
      network_both$weight,
      input_share %*% network$weight %*% output_share
    )
    expect_equal(network_both$path_length, network$path_length)
  }
})

test_that("io_network() gives zero shares to industries with zero output", {
  weight <- rbind(c(1, 2, 0), c(3, 4, 0), c(0, 0, 0))
  iotable <- get_iotable_weight(weight, c(10, 20, 0))
  expect_equal(
    io_network(iotable, path_ends = "both")$weight,
    diag(c(6 / 10, 14 / 20, 0)) %*% weight %*% diag(c(7 / 10, 13 / 20, 0))
  )
})

test_that("io_network() aborts on negative totals at restricted path ends", {
  # f_2 = 6.5 - 7 is negative, while v_2 = 6.5 - 6 is not.
  iotable <- get_iotable_weight(rbind(c(1, 2), c(3, 4)), c(10, 6.5))
  expect_snapshot(io_network(iotable, path_ends = "output"), error = TRUE)
  expect_no_error(io_network(iotable, path_ends = "input"))

  # Transposed, v_2 is negative, while f_2 is not.
  iotable <- get_iotable_weight(rbind(c(1, 3), c(2, 4)), c(10, 6.5))
  expect_snapshot(io_network(iotable, path_ends = "input"), error = TRUE)
  expect_no_error(io_network(iotable, path_ends = "output"))
})

test_that("io_network(paths = \"all\") aborts when the sums over paths diverge", {
  iotable <- get_iotable_weight(rbind(c(0, 2), c(2, 0)), c(1, 1))
  expect_snapshot(
    io_network(iotable, paths = "all"),
    error = TRUE
  )
})
