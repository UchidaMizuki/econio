test_that("io_table_to_competitive_import() works", {
  names <- c(
    "regional_noncompetitive_import",
    "regional_competitive_import",
    "multiregional_noncompetitive_import",
    "multiregional_competitive_import"
  )

  for (name in names) {
    iotable_dummy <- read_iotable_dummy(name)
    iotable_dummy_competitive_import <- io_table_to_competitive_import(
      iotable_dummy
    )

    expect_s3_class(
      iotable_dummy_competitive_import,
      "econ_io_table_competitive_import"
    )
    expect_true(all(dplyr::near(
      io_total_output(iotable_dummy_competitive_import),
      io_total_output(iotable_dummy)
    )))
    expect_true(all(dplyr::near(
      io_total_input(iotable_dummy_competitive_import),
      io_total_input(iotable_dummy)
    )))
  }
})

test_that("io_table_to_noncompetitive_import() works", {
  names <- c(
    "regional_noncompetitive_import",
    "regional_competitive_import",
    "multiregional_noncompetitive_import",
    "multiregional_competitive_import"
  )

  for (name in names) {
    iotable_dummy <- read_iotable_dummy(name)
    iotable_dummy_noncompetitive_import <- io_table_to_noncompetitive_import(
      iotable_dummy
    )

    expect_s3_class(
      iotable_dummy_noncompetitive_import,
      "econ_io_table_noncompetitive_import"
    )
    expect_true(all(dplyr::near(
      io_total_output(iotable_dummy_noncompetitive_import),
      io_total_output(iotable_dummy)
    )))
    expect_true(all(dplyr::near(
      io_total_input(iotable_dummy_noncompetitive_import),
      io_total_input(iotable_dummy)
    )))
    expect_length(
      which(
        io_sector_type(
          dimnames(iotable_dummy_noncompetitive_import)$output$sector
        ) ==
          "import"
      ),
      0
    )
  }
})

test_that("io_table_to_competitive_import() keeps imports within their region for multiregional tables", {
  raw <- read_iotable_dummy_raw("multiregional_noncompetitive_import")
  iotable <- read_iotable_dummy("multiregional_noncompetitive_import")

  import <- io_table_to_competitive_import(iotable) |>
    as_long_tibble() |>
    dplyr::filter(output_sector_type == "import")
  expect_all_equal(
    import |>
      dplyr::filter(input_region != output_region) |>
      dplyr::pull(value),
    0
  )
  expect_equal(
    import |>
      dplyr::summarise(value = -sum(value), .by = "output_region"),
    raw |>
      dplyr::filter(
        input_sector_type == "import",
        output_sector_type %in% c("industry", "final_demand")
      ) |>
      dplyr::summarise(value = sum(value), .by = "input_region") |>
      dplyr::rename(output_region = "input_region")
  )
})

test_that("io_table_to_noncompetitive_import() keeps imports within their region for multiregional tables", {
  raw <- read_iotable_dummy_raw("multiregional_competitive_import")
  iotable <- read_iotable_dummy("multiregional_competitive_import")

  import <- io_table_to_noncompetitive_import(iotable) |>
    as_long_tibble() |>
    dplyr::filter(input_sector_type == "import")
  expect_all_equal(
    import |>
      dplyr::filter(input_region != output_region) |>
      dplyr::pull(value),
    0
  )
  expect_equal(
    import |>
      dplyr::summarise(value = sum(value), .by = "input_region"),
    raw |>
      dplyr::filter(
        input_sector_type == "industry",
        output_sector_type == "import"
      ) |>
      dplyr::summarise(value = -sum(value), .by = "output_region") |>
      dplyr::rename(input_region = "output_region")
  )
})

test_that("io_table_to_*() accept data_import for multiregional tables", {
  for (name in c(
    "multiregional_noncompetitive_import",
    "multiregional_competitive_import"
  )) {
    iotable <- read_iotable_dummy(name)
    if (name == "multiregional_noncompetitive_import") {
      io_table_to <- io_table_to_competitive_import
      axis <- "output"
    } else {
      io_table_to <- io_table_to_noncompetitive_import
      axis <- "input"
    }

    regional_demand <- iotable |>
      dplyr::filter(
        io_sector_type(.data$input) == "industry",
        io_sector_type(.data$output) %in% c("industry", "final_demand")
      )
    data_import <- dibble::broadcast(
      regional_demand *
        io_same_region(regional_demand) *
        io_import_coef(iotable, axis = axis),
      dim_names = c("input", "output")
    )

    expect_equal(
      io_table_to(iotable, data_import = data_import),
      io_table_to(iotable)
    )
    expect_snapshot(
      io_table_to(iotable, data_import = data_import * 2),
      error = TRUE
    )
  }
})

test_that("io_table_to_noncompetitive_import() uses data_import", {
  for (name in c(
    "regional_competitive_import",
    "multiregional_competitive_import"
  )) {
    iotable <- read_iotable_dummy(name)
    iotable_noncompetitive_import <- io_table_to_noncompetitive_import(iotable)
    import <- get_data_regional_demand(iotable) -
      get_data_regional_demand(iotable_noncompetitive_import)
    expect_equal(
      io_table_to_noncompetitive_import(iotable, data_import = import),
      iotable_noncompetitive_import
    )

    import_uniform <- get_data_import_uniform(import)
    actual <- io_table_to_noncompetitive_import(
      iotable,
      data_import = import_uniform
    )
    expect_equal(
      get_data_regional_demand(actual),
      get_data_regional_demand(iotable) - import_uniform
    )
  }
})

test_that("io_table_to_noncompetitive_import() checks import totals relative to total imports", {
  # Amounts in yen are large, so their floating-point errors are too.
  iotable <- read_iotable_dummy("regional_competitive_import") * 1e10
  import <- get_data_regional_demand(iotable) -
    get_data_regional_demand(io_table_to_noncompetitive_import(iotable))
  expect_s3_class(
    io_table_to_noncompetitive_import(
      iotable,
      data_import = import * (1 + 1e-12)
    ),
    "econ_io_table_noncompetitive_import"
  )
  expect_snapshot(
    io_table_to_noncompetitive_import(iotable, data_import = import * 1.01),
    error = TRUE
  )
})

test_that("io_table_to_noncompetitive_import() rejects data_import with totals that aren't finite", {
  iotable <- read_iotable_dummy("regional_competitive_import")
  import <- get_data_regional_demand(iotable) -
    get_data_regional_demand(io_table_to_noncompetitive_import(iotable))
  import[1, 1] <- NaN
  expect_snapshot(
    io_table_to_noncompetitive_import(iotable, data_import = import),
    error = TRUE
  )
})

test_that("io_table_to_noncompetitive_import() warns but converts when import coefficients are above 1", {
  iotable <- get_iotable_reexport()
  expect_snapshot(out <- io_table_to_noncompetitive_import(iotable))

  # The import coefficient of industry_1 is 40 / 35.
  domestic <- get_data_regional_demand(out) |> as.matrix()
  expect_equal(domestic[1, ], c(10, 5, 20) * (1 - 40 / 35), ignore_attr = TRUE)
  expect_equal(
    as.vector(io_total_output(out)),
    as.vector(io_total_output(iotable))
  )
})

test_that("io_table_to_noncompetitive_import() shows import coefficients just above 1 with enough digits", {
  iotable <- get_iotable_reexport(
    export_1 = c(export = 25.00035, outflow = 10),
    import_1 = c(import = -25.00035, inflow = -10)
  )
  expect_snapshot(out <- io_table_to_noncompetitive_import(iotable))
})

test_that("io_table_to_noncompetitive_import() warns but converts when import coefficients are negative", {
  iotable <- get_iotable_negative_demand()
  expect_snapshot(out <- io_table_to_noncompetitive_import(iotable))

  # The import coefficient of industry_1 is 20 / -5.
  domestic <- get_data_regional_demand(out) |> as.matrix()
  expect_equal(domestic[1, ], c(10, 5, -20) * (1 + 4), ignore_attr = TRUE)
  expect_equal(
    as.vector(io_total_output(out)),
    as.vector(io_total_output(iotable))
  )
})

test_that("io_table_to_noncompetitive_import() warns when both imports and regional demand are negative", {
  iotable <- get_iotable_reexport(
    export_1 = c(export = 24, outflow = 10),
    import_1 = c(import = 4.5, inflow = 1.5),
    final_demand_1 = -20
  )
  expect_snapshot(out <- io_table_to_noncompetitive_import(iotable))

  # The import coefficient of industry_1 is -6 / -5.
  domestic <- get_data_regional_demand(out) |> as.matrix()
  expect_equal(domestic[1, ], c(10, 5, -20) * (1 - 6 / 5), ignore_attr = TRUE)
})

test_that("io_table_to_noncompetitive_import() errors when imports have zero regional demand", {
  iotable <- get_iotable_reexport(
    export_1 = c(export = 45, outflow = 15),
    import_1 = c(import = -20, inflow = -5),
    final_demand_1 = -15
  )
  expect_snapshot(io_table_to_noncompetitive_import(iotable), error = TRUE)
})

test_that("io_table_to_noncompetitive_import() allocates imports to positive uses only with exclude_negative = TRUE", {
  # Imports of 15 equal the positive uses of industry_1, and its byproduct of
  # -20 generated by final demand stays domestic.
  iotable <- get_iotable_reexport(
    export_1 = c(export = 41.25, outflow = 13.75),
    import_1 = c(import = -11.25, inflow = -3.75),
    final_demand_1 = -20
  )
  expect_no_warning(
    out <- io_table_to_noncompetitive_import(
      iotable,
      exclude_negative = TRUE
    )
  )

  domestic <- get_data_regional_demand(out) |> as.matrix()
  expect_equal(domestic[1, ], c(0, 0, -20), ignore_attr = TRUE)
  import <- out |>
    dplyr::filter(
      io_sector_type(.data$input) == "import",
      io_sector_type(.data$output) %in% c("industry", "final_demand")
    ) |>
    as.matrix()
  # industry_2 adds its imports of 15 over its uses of 4, 6 and 30.
  expect_equal(
    import[1, ],
    c(10 + 1.5, 5 + 2.25, 11.25),
    ignore_attr = TRUE
  )
  expect_equal(
    as.vector(io_total_output(out)),
    as.vector(io_total_output(iotable))
  )
})

test_that("io_table_to_noncompetitive_import() warns when byproducts leave import coefficients above 1 with exclude_negative = TRUE", {
  iotable <- get_iotable_negative_demand()
  expect_snapshot(
    out <- io_table_to_noncompetitive_import(
      iotable,
      exclude_negative = TRUE
    )
  )

  # The import coefficient of industry_1 is 20 / 15.
  domestic <- get_data_regional_demand(out) |> as.matrix()
  expect_equal(
    domestic[1, ],
    c(c(10, 5) * (1 - 20 / 15), -20),
    ignore_attr = TRUE
  )
})

test_that("io_table_to_noncompetitive_import() errors when imports have no positive regional demand with exclude_negative = TRUE", {
  iotable <- get_iotable_no_positive_demand()
  expect_snapshot(
    io_table_to_noncompetitive_import(iotable, exclude_negative = TRUE),
    error = TRUE
  )
})

test_that("io_table_to_competitive_import() with data_import inverts io_table_to_noncompetitive_import()", {
  for (name in c(
    "regional_competitive_import",
    "multiregional_competitive_import"
  )) {
    iotable <- read_iotable_dummy(name)
    import <- get_data_regional_demand(iotable) -
      get_data_regional_demand(io_table_to_noncompetitive_import(iotable))
    import <- get_data_import_uniform(import)

    actual <- iotable |>
      io_table_to_noncompetitive_import(data_import = import) |>
      io_table_to_competitive_import(data_import = import)
    expect_equal(
      as.vector(as.matrix(get_data_regional_demand(actual))),
      as.vector(as.matrix(get_data_regional_demand(iotable)))
    )
    expect_equal(
      as.vector(io_total_output(actual, output_sector_type = "import")),
      as.vector(io_total_output(iotable, output_sector_type = "import"))
    )
  }
})

test_that("io_table_to_regional() works", {
  names <- c(
    "multiregional_noncompetitive_import",
    "multiregional_competitive_import"
  )

  for (name in names) {
    iotable_dummy <- read_iotable_dummy(name)
    total_output <- io_total_output(iotable_dummy) |>
      tibble::as_tibble()
    total_input <- io_total_input(iotable_dummy) |>
      tibble::as_tibble()

    iotable_dummy_regional <- io_table_to_regional(iotable_dummy)
    total_output_regional <- iotable_dummy_regional |>
      purrr::imap(function(iotable, region_name) {
        io_total_output(iotable) |>
          tibble::as_tibble() |>
          dplyr::mutate(
            input = input |>
              tibble::add_column(region = region_name, .before = 1)
          )
      }) |>
      dplyr::bind_rows()
    total_input_regional <- iotable_dummy_regional |>
      purrr::imap(function(iotable, region_name) {
        io_total_input(iotable) |>
          tibble::as_tibble() |>
          dplyr::mutate(
            output = output |>
              tibble::add_column(region = region_name, .before = 1)
          )
      }) |>
      dplyr::bind_rows()

    expect_equal(total_output_regional, total_output)
    expect_equal(total_input_regional, total_input)
  }
})

test_that("io_table_to_regional() records inter-regional flows for noncompetitive import tables", {
  raw <- read_iotable_dummy_raw("multiregional_noncompetitive_import")
  regional <- read_iotable_dummy("multiregional_noncompetitive_import") |>
    io_table_to_regional(
      export_sector_name = "outflow",
      import_sector_name = "inflow"
    )
  expect_named(regional, c("region_1", "region_2", "region_3"))
  expect_s3_class(regional$region_1, "econ_io_table_regional")
  expect_s3_class(regional$region_1, "econ_io_table_noncompetitive_import")

  region_1 <- as_long_tibble(regional$region_1)
  regional_demand <- raw |>
    dplyr::filter(
      input_sector_type == "industry",
      output_sector_type %in% c("industry", "final_demand")
    )

  expect_equal(
    region_1 |>
      dplyr::filter(
        input_sector_type == "industry",
        output_sector_type %in% c("industry", "final_demand")
      ) |>
      dplyr::select("input_sector_name", "output_sector_name", "value"),
    regional_demand |>
      dplyr::filter(input_region == "region_1", output_region == "region_1") |>
      dplyr::select("input_sector_name", "output_sector_name", "value")
  )
  expect_equal(
    region_1 |>
      dplyr::filter(
        input_sector_name %in% "inflow",
        output_sector_type %in% c("industry", "final_demand")
      ) |>
      dplyr::select("output_sector_name", "value"),
    regional_demand |>
      dplyr::filter(input_region != "region_1", output_region == "region_1") |>
      dplyr::summarise(value = sum(value), .by = "output_sector_name")
  )
  expect_equal(
    region_1 |>
      dplyr::filter(
        input_sector_type == "industry",
        output_sector_name %in% "outflow"
      ) |>
      dplyr::select("input_sector_name", "value"),
    regional_demand |>
      dplyr::filter(input_region == "region_1", output_region != "region_1") |>
      dplyr::summarise(value = sum(value), .by = "input_sector_name")
  )
  expect_equal(
    region_1 |>
      dplyr::filter(
        input_sector_name %in% "import_1",
        output_sector_type %in% c("industry", "final_demand")
      ) |>
      dplyr::select("output_sector_name", "value"),
    raw |>
      dplyr::filter(
        input_region == "region_1",
        input_sector_type == "import",
        output_region == "region_1",
        output_sector_type %in% c("industry", "final_demand")
      ) |>
      dplyr::select("output_sector_name", "value")
  )
})

test_that("io_table_to_regional() records inter-regional flows for competitive import tables", {
  raw <- read_iotable_dummy_raw("multiregional_competitive_import")
  regional <- read_iotable_dummy("multiregional_competitive_import") |>
    io_table_to_regional(
      export_sector_name = "outflow",
      import_sector_name = "inflow"
    )
  expect_named(regional, c("region_1", "region_2", "region_3"))
  expect_s3_class(regional$region_1, "econ_io_table_regional")
  expect_s3_class(regional$region_1, "econ_io_table_competitive_import")

  region_1 <- as_long_tibble(regional$region_1)
  regional_demand <- raw |>
    dplyr::filter(
      input_sector_type == "industry",
      output_sector_type %in% c("industry", "final_demand")
    )

  expect_equal(
    region_1 |>
      dplyr::filter(
        input_sector_type == "industry",
        output_sector_type %in% c("industry", "final_demand")
      ) |>
      dplyr::select("input_sector_name", "output_sector_name", "value"),
    regional_demand |>
      dplyr::filter(output_region == "region_1") |>
      dplyr::summarise(
        value = sum(value),
        .by = c("input_sector_name", "output_sector_name")
      )
  )
  expect_equal(
    region_1 |>
      dplyr::filter(
        input_sector_type == "industry",
        output_sector_name %in% "inflow"
      ) |>
      dplyr::select("input_sector_name", "value"),
    regional_demand |>
      dplyr::filter(input_region != "region_1", output_region == "region_1") |>
      dplyr::summarise(value = -sum(value), .by = "input_sector_name")
  )
  expect_equal(
    region_1 |>
      dplyr::filter(
        input_sector_type == "industry",
        output_sector_name %in% "outflow"
      ) |>
      dplyr::select("input_sector_name", "value"),
    regional_demand |>
      dplyr::filter(input_region == "region_1", output_region != "region_1") |>
      dplyr::summarise(value = sum(value), .by = "input_sector_name")
  )
  expect_equal(
    region_1 |>
      dplyr::filter(
        input_sector_type == "industry",
        output_sector_name %in% "import_1"
      ) |>
      dplyr::select("input_sector_name", "value"),
    raw |>
      dplyr::filter(
        input_region == "region_1",
        input_sector_type == "industry",
        output_region == "region_1",
        output_sector_type == "import"
      ) |>
      dplyr::select("input_sector_name", "value")
  )
})

test_that("io_table_to_regional() errors for regional tables", {
  iotable <- read_iotable_dummy("regional_competitive_import")
  expect_snapshot(io_table_to_regional(iotable), error = TRUE)
})

test_that("io_table_to_*() validate their scalar arguments", {
  iotable <- read_iotable_dummy("regional_noncompetitive_import")
  expect_snapshot(
    io_table_to_competitive_import(iotable, import_sector_name = 5),
    error = TRUE
  )
  expect_snapshot(
    io_table_to_noncompetitive_import(iotable, import_total_tolerance = "x"),
    error = TRUE
  )
})
