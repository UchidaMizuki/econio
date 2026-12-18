test_that("io_table_transfer_byproduct() returns data unchanged when there are no negative transactions", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  expect_identical(io_table_transfer_byproduct(iotable), iotable)
})

test_that("io_table_transfer_byproduct() transfers a negative transaction to the reverse cell", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  iotable_negative <- iotable
  iotable_negative[1, 3] <- -10

  weight <- io_table_transfer_byproduct(iotable_negative) |>
    io_inter_industry() |>
    as.matrix()

  expect_equal(sum(weight < 0), 0)
  expect_equal(weight[1, 3], 0)
  expect_equal(weight[3, 1], 13)
})

test_that("io_table_transfer_byproduct() handles negative transactions in both directions", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  iotable_negative <- iotable
  iotable_negative[1, 3] <- -10
  iotable_negative[3, 1] <- -4

  weight <- io_table_transfer_byproduct(iotable_negative) |>
    io_inter_industry() |>
    as.matrix()

  expect_equal(sum(weight < 0), 0)
  expect_equal(weight[1, 3], 4)
  expect_equal(weight[3, 1], 10)
})

test_that("io_table_transfer_negative_end() returns data unchanged without negative totals", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  expect_identical(io_table_transfer_negative_end(iotable), iotable)
})

test_that("io_table_transfer_negative_end() transfers negative totals to the opposite end", {
  # For industry 2, (v, f) is (-1, 0), (0, -1) or (-1, -1).
  for (weight in list(
    rbind(c(1, 3), c(2, 4)),
    rbind(c(1, 2), c(3, 4)),
    rbind(c(1, 3), c(3, 4))
  )) {
    iotable <- get_iotable_weight(weight, c(10, 6))
    v <- as.vector(io_total_input(iotable) - colSums(weight))
    f <- as.vector(io_total_output(iotable) - rowSums(weight))
    transfer <- pmax(-v, 0) + pmax(-f, 0)

    actual <- io_table_transfer_negative_end(iotable)
    expect_equal(as.vector(io_total_input(actual)), c(10, 6) + transfer)
    expect_equal(as.vector(io_total_output(actual)), c(10, 6) + transfer)
    expect_equal(
      as.vector(io_total_input(
        actual,
        input_sector_type = c("value_added", "import")
      )),
      pmax(v, 0) + pmax(-f, 0)
    )
    expect_equal(
      as.vector(io_total_output(
        actual,
        output_sector_type = c("final_demand", "export")
      )),
      pmax(f, 0) + pmax(-v, 0)
    )
    expect_equal(as.matrix(io_inter_industry(actual)), weight)
    expect_no_error(io_network(actual, paths = "all", path_ends = "both"))
  }
})

test_that("io_table_transfer_negative_end() adds end sectors within each region", {
  iotable <- read_iotable_dummy("multiregional_noncompetitive_import")
  final_demand <- which(
    io_sector_type(dimnames(iotable)$output$sector) == "final_demand"
  )[[1]]
  iotable[1, final_demand] <- -1000

  actual <- io_table_transfer_negative_end(
    iotable,
    transfer_sector_name = "end"
  )
  is_end <- io_sector_name(dimnames(actual)$input$sector) == "end"
  expect_equal(dimnames(actual)$input$region[is_end], io_region(iotable))
  end <- as.matrix(actual)[is_end, ]
  expect_equal(sum(end > 0), 1)
  expect_gt(end[1, 1], 0)
  expect_identical(io_table_transfer_negative_end(actual), actual)
})

test_that("io_table_transfer_negative_end() aborts on competitive import type tables", {
  iotable <- read_iotable_dummy("regional_competitive_import")
  expect_snapshot(io_table_transfer_negative_end(iotable), error = TRUE)
})

test_that("io_table_remove_reexport() removes re-exports from imports and exports", {
  iotable <- get_iotable_reexport()
  actual <- io_table_remove_reexport(iotable)

  # The excess of 5 is split 3:1 over the export and import columns.
  expected <- get_iotable_reexport(
    export_1 = c(export = 26.25, outflow = 8.75),
    import_1 = c(import = -26.25, inflow = -8.75)
  )
  expect_equal(actual, expected)
  expect_equal(io_total_output(actual), io_total_output(iotable))

  domestic <- io_table_to_noncompetitive_import(actual) |>
    get_data_regional_demand() |>
    as.matrix()
  expect_all_equal(domestic[1, ], 0)
})

test_that("io_table_remove_reexport() returns data unchanged without re-exports", {
  for (name in c(
    "regional_competitive_import",
    "multiregional_competitive_import"
  )) {
    iotable <- read_iotable_dummy(name)
    expect_identical(io_table_remove_reexport(iotable), iotable)
  }
})

test_that("io_table_remove_reexport() leaves sectors with negative regional demand unchanged", {
  iotable <- get_iotable_negative_demand()
  expect_identical(io_table_remove_reexport(iotable), iotable)
})

test_that("io_table_remove_reexport() doesn't warn when imports don't exceed regional demand", {
  # Imports of 10 fall short of regional demand by 25, which is still above
  # the exports of -50.
  iotable <- get_iotable_reexport(
    export_1 = c(export = -50, outflow = 0),
    import_1 = c(import = -10, inflow = 0)
  )
  expect_no_warning(actual <- io_table_remove_reexport(iotable))
  expect_identical(actual, iotable)
})

test_that("io_table_remove_reexport() doesn't warn about an excess from rounding error without exports", {
  iotable <- get_iotable_reexport()
  iotable[1, 4:7] <- c(0, 0, -35 * (1 + 1e-12), 0)
  expect_no_warning(io_table_remove_reexport(iotable))
})

test_that("io_table_remove_reexport() counts only positive uses with exclude_negative = TRUE", {
  iotable <- get_iotable_negative_demand()
  actual <- io_table_remove_reexport(iotable, exclude_negative = TRUE)

  # Imports of 20 exceed the positive uses of 15 by 5, split 3:1.
  expected <- get_iotable_reexport(
    export_1 = c(export = 41.25, outflow = 13.75),
    import_1 = c(import = -11.25, inflow = -3.75),
    final_demand_1 = -20
  )
  expect_equal(actual, expected)
})

test_that("io_table_remove_reexport() removes all imports without positive uses with exclude_negative = TRUE", {
  iotable <- get_iotable_no_positive_demand()
  actual <- io_table_remove_reexport(iotable, exclude_negative = TRUE)

  expected <- get_iotable_no_positive_demand(
    export_1 = c(export = 26.25, outflow = 8.75),
    import_1 = c(import = 0, inflow = 0)
  )
  expect_equal(actual, expected)
})

test_that("io_table_remove_reexport() removes all exports when re-exports equal exports", {
  iotable <- get_iotable_reexport(export_1 = c(export = 3.75, outflow = 1.25))
  export <- io_table_remove_reexport(iotable) |>
    io_total_output(output_sector_type = "export")
  expect_equal(as.vector(export)[[1]], 0)
})

test_that("io_table_remove_reexport() warns and removes up to the exports when the excess exceeds them", {
  iotable <- get_iotable_reexport(export_1 = c(export = 1, outflow = 1))
  expect_snapshot(actual <- io_table_remove_reexport(iotable))

  # Only 2 of the excess of 5 is removed, split 3:1 over the import columns.
  expected <- get_iotable_reexport(
    export_1 = c(export = 0, outflow = 0),
    import_1 = c(import = -28.5, inflow = -9.5)
  )
  expect_equal(actual, expected)
})

test_that("io_table_remove_reexport() errors for noncompetitive import type tables", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  expect_snapshot(io_table_remove_reexport(iotable), error = TRUE)
})

test_that("io_table_remove_reexport() validates exclude_negative", {
  iotable <- get_iotable_reexport()
  expect_snapshot(
    io_table_remove_reexport(iotable, exclude_negative = "yes"),
    error = TRUE
  )
})
