new_io_table <- function(data, ..., class = character()) {
  class(data) <- c(class, "econ_io_table", class(data))
  data
}

#' Create a regional input-output table
#'
#' @param data A data frame.
#' @param input_cols <[`tidy-select`][dplyr_tidy_select]> Input sector type and name
#' columns.
#' @param output_cols <[`tidy-select`][dplyr_tidy_select]> Output sector type and
#' name columns.
#' @param import_type A scalar character, either `"competitive_import"` or
#' `"noncompetitive_import"`. By default, `NULL`, which infers the type from
#' whether `"import"` appears in the input or output sector type column of
#' `data`.
#' @param total_tolerance A numeric. The tolerance for the total check, as a
#' fraction of the sum of the totals, i.e. total output. Each total may differ
#' from the sum of its components by up to this fraction of total output, so
#' that the check doesn't depend on the units of the table. By default,
#' `.Machine$double.eps^0.5`, which allows only floating-point rounding error.
#' @param check_axes A scalar logical. If `TRUE`, the input and output axes are
#' checked to be identical. By default, `TRUE`.
#'
#' @return An `econ_io_table` object.
#'
#' @export
io_table_regional <- function(
  data,
  input_cols = c("input_sector_type", "input_sector_name"),
  output_cols = c("output_sector_type", "output_sector_name"),
  import_type = NULL,
  total_tolerance = .Machine$double.eps^0.5,
  check_axes = TRUE
) {
  rlang::check_number_decimal(total_tolerance, min = 0)
  rlang::check_bool(check_axes)

  input_names <- names(tidyselect::eval_select(rlang::enquo(input_cols), data))
  output_names <- names(tidyselect::eval_select(
    rlang::enquo(output_cols),
    data
  ))
  vctrs::vec_check_size(input_names, 2)
  vctrs::vec_check_size(output_names, 2)

  import_type <- io_import_type(
    data,
    input_sector_type = input_names[[1]],
    output_sector_type = output_names[[1]],
    import_type = import_type
  )

  data <- data |>
    io_add_sector(
      "input",
      sector_type = !!rlang::sym(input_names[[1]]),
      sector_name = !!rlang::sym(input_names[[2]]),
      import_type = import_type
    ) |>
    io_add_sector(
      "output",
      sector_type = !!rlang::sym(output_names[[1]]),
      sector_name = !!rlang::sym(output_names[[2]]),
      import_type = import_type
    ) |>
    dibble::dibble_by(
      input = "input_sector",
      output = "output_sector",
      .names_sep = "_"
    ) |>
    io_check_totals(
      total_tolerance = total_tolerance
    )

  if (check_axes) {
    io_check_axes(data)
  }
  new_io_table(
    data,
    class = c(
      stringr::str_c("econ_io_table_", import_type),
      "econ_io_table_regional"
    )
  )
}

#' Create a multi-regional input-output table
#'
#' @param data A data frame.
#' @param input_cols <[`tidy-select`][dplyr_tidy_select]> Input region, sector type
#' and name columns.
#' @param output_cols <[`tidy-select`][dplyr_tidy_select]> Output region, sector type
#' and name columns.
#' @param import_type A scalar character, either `"competitive_import"` or
#' `"noncompetitive_import"`. By default, `NULL`, which infers the type from
#' whether `"import"` appears in the input or output sector type column of
#' `data`.
#' @param total_tolerance A numeric. The tolerance for the total check, as a
#' fraction of the sum of the totals, i.e. total output. Each total may differ
#' from the sum of its components by up to this fraction of total output, so
#' that the check doesn't depend on the units of the table. By default,
#' `.Machine$double.eps^0.5`, which allows only floating-point rounding error.
#' @param check_axes A scalar logical. If `TRUE`, the input and output axes are
#' checked to be identical. By default, `TRUE`.
#'
#' @return An `econ_io_table` object.
#'
#' @export
io_table_multiregional <- function(
  data,
  input_cols = c("input_region", "input_sector_type", "input_sector_name"),
  output_cols = c("output_region", "output_sector_type", "output_sector_name"),
  import_type = NULL,
  total_tolerance = .Machine$double.eps^0.5,
  check_axes = TRUE
) {
  rlang::check_number_decimal(total_tolerance, min = 0)
  rlang::check_bool(check_axes)

  input_names <- names(tidyselect::eval_select(rlang::enquo(input_cols), data))
  output_names <- names(tidyselect::eval_select(
    rlang::enquo(output_cols),
    data
  ))
  vctrs::vec_check_size(input_names, 3)
  vctrs::vec_check_size(output_names, 3)

  import_type <- io_import_type(
    data,
    input_sector_type = input_names[[2]],
    output_sector_type = output_names[[2]],
    import_type = import_type
  )

  data <- data |>
    io_add_sector(
      "input",
      sector_type = !!rlang::sym(input_names[[2]]),
      sector_name = !!rlang::sym(input_names[[3]]),
      import_type = import_type
    ) |>
    io_add_region("input", region = !!rlang::sym(input_names[[1]])) |>
    io_add_sector(
      "output",
      sector_type = !!rlang::sym(output_names[[2]]),
      sector_name = !!rlang::sym(output_names[[3]]),
      import_type = import_type
    ) |>
    io_add_region("output", region = !!rlang::sym(output_names[[1]])) |>
    dibble::dibble_by(
      input = c("input_region", "input_sector"),
      output = c("output_region", "output_sector"),
      .names_sep = "_"
    ) |>
    io_check_totals(
      total_tolerance = total_tolerance
    )

  if (check_axes) {
    io_check_axes(data)
  }
  new_io_table(
    data,
    class = c(
      stringr::str_c("econ_io_table_", import_type),
      "econ_io_table_multiregional"
    )
  )
}

io_import_type <- function(
  data,
  input_sector_type,
  output_sector_type,
  import_type,
  arg = rlang::caller_arg(import_type),
  call = rlang::caller_env()
) {
  if (is.null(import_type)) {
    input_sector_type <- data |>
      dplyr::pull({{ input_sector_type }})
    output_sector_type <- data |>
      dplyr::pull({{ output_sector_type }})

    if ("import" %in% input_sector_type && "import" %in% output_sector_type) {
      cli::cli_abort(
        '{.code "import"} must not be in both input and output sector types.'
      )
    } else if ("import" %in% input_sector_type) {
      import_type <- "noncompetitive_import"
    } else if ("import" %in% output_sector_type) {
      import_type <- "competitive_import"
    } else {
      cli::cli_abort(
        '{.code "import"} must be in either input or output sector types.'
      )
    }
    cli::cli_inform(
      'Assuming {.code import_type = "{import_type}"}.'
    )
  }

  rlang::arg_match(
    import_type,
    c("competitive_import", "noncompetitive_import"),
    error_arg = arg,
    error_call = call
  )
}

io_add_sector <- function(
  data,
  axis,
  sector_type,
  sector_name,
  import_type
) {
  sector_column <- switch(
    axis,
    input = "input_sector",
    output = "output_sector"
  )
  sector_function <- switch(
    axis,
    input = io_input_sector,
    output = io_output_sector
  )
  data |>
    dplyr::mutate(
      !!sector_column := sector_function(
        {{ sector_type }},
        {{ sector_name }},
        import_type = import_type
      ),
      .keep = "unused",
      .before = {{ sector_type }}
    )
}

io_add_region <- function(data, axis, region) {
  region_column <- switch(
    axis,
    input = "input_region",
    output = "output_region"
  )
  sector_column <- switch(
    axis,
    input = "input_sector",
    output = "output_sector"
  )
  data |>
    dplyr::rename(!!region_column := {{ region }}) |>
    dplyr::relocate(!!region_column, .before = !!sector_column)
}

#' Check input-output table totals
#'
#' @param data An input-output table.
#' @param total_tolerance A numeric. The tolerance for the total check, as a
#' fraction of the sum of the totals, i.e. total output. Each total may differ
#' from the sum of its components by up to this fraction of total output, so
#' that the check doesn't depend on the units of the table. By default,
#' `.Machine$double.eps^0.5`, which allows only floating-point rounding error.
#'
#' @return An `econ_io_table` object.
#'
#' @export
io_check_totals <- function(data, total_tolerance = .Machine$double.eps^0.5) {
  rlang::check_number_decimal(total_tolerance, min = 0)

  if (dibble::ncol(data) != 1) {
    cli::cli_abort(
      "An input-output table must have only one column of amounts."
    )
  }
  data <- data[[1]]

  for (axis in c("input", "output")) {
    axis_other <- switch(
      axis,
      input = "output",
      output = "input"
    )
    data_total_expected <- data |>
      dplyr::filter(
        io_sector_type(.data[[axis_other]]) == "industry",
        io_sector_type(.data[[axis]]) == "total"
      )

    if (!vctrs::vec_is_empty(dimnames(data_total_expected)[[axis]])) {
      sector_type <- switch(
        axis,
        input = c("industry", "import", "value_added"),
        output = c("industry", "final_demand", "export", "import")
      )
      data_total_actual <- data |>
        dplyr::filter(
          io_sector_type(.data[[axis_other]]) == "industry",
          io_sector_type(.data[[axis]]) %in% sector_type
        ) |>
        dibble::apply(axis_other, sum, na.rm = TRUE)
      data_total_expected <- data_total_expected |>
        dibble::apply(axis_other, sum)
      data_total <- dibble::dibble(
        total_actual = data_total_actual,
        total_expected = data_total_expected,
      ) |>
        tibble::as_tibble() |>
        # Sectors without a recorded total can't be checked, so drop them too.
        dplyr::filter_out(
          is.na(.data$total_expected) |
            nearly_equal_totals(
              .data$total_actual,
              .data$total_expected,
              tolerance = .env$total_tolerance
            )
        )

      if (!vctrs::vec_is_empty(data_total)) {
        cli::cli_abort(
          c(
            "The total {axis} values do not match.",
            glue::glue(
              "{io_axis_label(data_total[[axis_other]])}: {format_number(data_total$total_actual, compare_to = data_total$total_expected)} (`actual`) not nearly equal to {format_number(data_total$total_expected, compare_to = data_total$total_actual)} (`expected`)."
            ) |>
              rlang::set_names("x")
          )
        )
      }
    }
  }

  data |>
    dplyr::filter(
      io_sector_type(.data$input) %in% c("industry", "import", "value_added"),
      io_sector_type(.data$output) %in%
        c("industry", "final_demand", "export", "import")
    ) |>
    tidyr::replace_na(0)
}

#' Check input-output table axes
#'
#' @param data An input-output table.
#'
#' @return An `econ_io_table` object.
#'
#' @export
io_check_axes <- function(data) {
  dim_names <- dimnames(data)

  data_input <- dim_names$input |>
    dplyr::filter(
      io_sector_type(.data$sector) == "industry"
    ) |>
    dplyr::mutate(
      dplyr::across("sector", io_sector_name)
    )
  data_output <- dim_names$output |>
    dplyr::filter(
      io_sector_type(.data$sector) == "industry"
    ) |>
    dplyr::mutate(
      dplyr::across("sector", io_sector_name)
    )

  data_input_mismatch <- data_input |>
    dplyr::anti_join(data_output, by = names(data_input))
  data_output_mismatch <- data_output |>
    dplyr::anti_join(data_input, by = names(data_output))

  if (
    !vctrs::vec_is_empty(vctrs::vec_c(
      data_input_mismatch,
      data_output_mismatch
    ))
  ) {
    input_mismatch <- io_axis_label(data_input_mismatch)
    output_mismatch <- io_axis_label(data_output_mismatch)
    cli::cli_abort(
      c(
        "The input and output axes do not match.",
        "x" = if (length(input_mismatch) > 0) {
          "Input axis mismatch: {input_mismatch}"
        },
        "x" = if (length(output_mismatch) > 0) {
          "Output axis mismatch: {output_mismatch}"
        }
      )
    )
  }
  data
}

io_axis_label <- function(x) {
  label <- x$sector
  if (inherits(label, "econ_io_sector")) {
    label <- io_sector_name(label)
  }
  if ("region" %in% names(x)) {
    label <- stringr::str_c(x$region, "/", label)
  }
  label
}

io_inter_industry <- function(data) {
  data |>
    dplyr::filter(
      io_sector_type(.data$input) == "industry",
      io_sector_type(.data$output) == "industry"
    )
}

#' @export
tbl_format_setup.econ_io_table_multiregional <- function(x, ...) {
  setup <- NextMethod()

  dim_names <- dimnames(x)
  names_dim_names <- names(dim_names)

  if ("input" %in% names_dim_names) {
    count_input_region <- vctrs::vec_unique_count(dim_names$input$region)
    count_input_industry <- vctrs::vec_unique_count(dim_names$input$sector[
      io_sector_type(dim_names$input$sector) == "industry"
    ])
    tbl_sum_input <- c(
      "Input" = cli::pluralize(
        "{count_input_region} region{?s}, {count_input_industry} industr{?y/ies}"
      )
    )
  } else {
    tbl_sum_input <- character()
  }

  if ("output" %in% names_dim_names) {
    count_output_region <- vctrs::vec_unique_count(dim_names$output$region)
    count_output_industry <- vctrs::vec_unique_count(dim_names$output$sector[
      io_sector_type(dim_names$output$sector) == "industry"
    ])
    tbl_sum_output <- c(
      "Output" = cli::pluralize(
        "{count_output_region} region{?s}, {count_output_industry} industr{?y/ies}"
      )
    )
  } else {
    tbl_sum_output <- character()
  }

  tbl_sum <- setup$tbl_sum
  names(tbl_sum)[1] <- "Input-output table"
  tbl_sum[1] <- "multi-regional"
  tbl_sum <- c(tbl_sum, tbl_sum_input, tbl_sum_output)

  setup$tbl_sum <- tbl_sum
  setup
}

#' @export
tbl_format_setup.econ_io_table_regional <- function(x, ...) {
  setup <- NextMethod()

  dim_names <- dimnames(x)
  names_dim_names <- names(dim_names)

  if ("input" %in% names_dim_names) {
    count_input_sector <- vctrs::vec_unique_count(dim_names$input$sector)
    tbl_sum_input <- c(
      "Input" = cli::pluralize("{count_input_sector} sector{?s}")
    )
  } else {
    tbl_sum_input <- character()
  }

  if ("output" %in% names_dim_names) {
    count_output_sector <- vctrs::vec_unique_count(dim_names$output$sector)
    tbl_sum_output <- c(
      "Output" = cli::pluralize("{count_output_sector} sector{?s}")
    )
  } else {
    tbl_sum_output <- character()
  }

  tbl_sum <- setup$tbl_sum
  names(tbl_sum)[1] <- "Input-output table"
  tbl_sum[1] <- "regional"
  tbl_sum <- c(tbl_sum, tbl_sum_input, tbl_sum_output)

  setup$tbl_sum <- tbl_sum
  setup
}

#' @export
tbl_format_setup.econ_io_table_noncompetitive_import <- function(x, ...) {
  setup <- NextMethod()

  tbl_sum <- c(setup$tbl_sum, "Import type" = "noncompetitive")

  setup$tbl_sum <- tbl_sum
  setup
}

#' @export
tbl_format_setup.econ_io_table_competitive_import <- function(x, ...) {
  setup <- NextMethod()

  tbl_sum <- c(setup$tbl_sum, "Import type" = "competitive")

  setup$tbl_sum <- tbl_sum
  setup
}
