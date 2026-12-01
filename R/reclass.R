#' Reclassify an input-output table
#'
#' @param data An input-output table.
#' @param input_region_data,input_sector_data,output_region_data,output_sector_data
#' Data frames used to reclassify the input and output regions and sectors.
#' If `NULL`, no reclassification is performed for that axis. By default,
#' `NULL`.
#' @param from_col,to_col,weight_col Names of the columns in the
#' reclassification data. Defaults are `"from"`, `"to"`, and `"weight"`.
#' @param weight_tolerance Tolerance for checking that weights sum to 1.
#' By default, `.Machine$double.eps^0.5`.
#' @param check_axes A scalar logical. If `TRUE`, the input and output axes are
#' checked to be identical. By default, `TRUE`.
#' @param extra_from What to do when the reclassification data has `from`
#' values that aren't in the table, e.g. from typos or from data for another
#' table: `"error"` (the default), `"warn"`, or `"ignore"`. Values of the table
#' that aren't in the reclassification data are always kept as they are.
#'
#' @return A reclassified input-output table.
#'
#' @export
io_reclass <- function(
  data,
  input_region_data = NULL,
  input_sector_data = NULL,
  output_region_data = NULL,
  output_sector_data = NULL,
  from_col = "from",
  to_col = "to",
  weight_col = "weight",
  weight_tolerance = .Machine$double.eps^0.5,
  check_axes = TRUE,
  extra_from = c("error", "warn", "ignore")
) {
  rlang::check_string(from_col)
  rlang::check_string(to_col)
  rlang::check_string(weight_col)
  rlang::check_number_decimal(weight_tolerance, min = 0)
  rlang::check_bool(check_axes)
  extra_from <- rlang::arg_match(extra_from)

  dim_names <- dimnames(data)
  dim_name_input <- dim_names$input
  dim_name_output <- dim_names$output

  input_sector_data <- io_reclass_axis_data(
    axis_data = input_sector_data,
    dim_name = dim_name_input,
    type = "sector",
    from_col = {{ from_col }},
    to_col = {{ to_col }},
    weight_col = {{ weight_col }},
    weight_tolerance = weight_tolerance,
    extra_from = extra_from
  )
  output_sector_data <- io_reclass_axis_data(
    axis_data = output_sector_data,
    dim_name = dim_name_output,
    type = "sector",
    from_col = {{ from_col }},
    to_col = {{ to_col }},
    weight_col = {{ weight_col }},
    weight_tolerance = weight_tolerance,
    extra_from = extra_from
  )

  if (inherits(data, "io_table_regional")) {
    input_data <- input_sector_data |>
      dplyr::rename_with(\(x) paste(x, "input_sector", sep = "_"), !"weight") |>
      dibble::dibble_by(
        to_input = "to_input_sector",
        from_input = "from_input_sector",
        .names_sep = "_"
      ) |>
      purrr::chuck("weight") |>
      tidyr::replace_na(0)
    output_data <- output_sector_data |>
      dplyr::rename_with(
        \(x) paste(x, "output_sector", sep = "_"),
        !"weight"
      ) |>
      dibble::dibble_by(
        from_output = "from_output_sector",
        to_output = "to_output_sector",
        .names_sep = "_"
      ) |>
      purrr::chuck("weight") |>
      tidyr::replace_na(0)
  } else if (inherits(data, "io_table_multiregional")) {
    input_region_data <- io_reclass_axis_data(
      axis_data = input_region_data,
      dim_name = dim_name_input,
      type = "region",
      from_col = {{ from_col }},
      to_col = {{ to_col }},
      weight_col = {{ weight_col }},
      weight_tolerance = weight_tolerance,
      extra_from = extra_from
    )
    output_region_data <- io_reclass_axis_data(
      axis_data = output_region_data,
      dim_name = dim_name_output,
      type = "region",
      from_col = {{ from_col }},
      to_col = {{ to_col }},
      weight_col = {{ weight_col }},
      weight_tolerance = weight_tolerance,
      extra_from = extra_from
    )

    input_data <- tidyr::expand_grid(
      input_region_data |>
        dplyr::rename_with(\(x) paste(x, "input_region", sep = "_")),
      input_sector_data |>
        dplyr::rename_with(\(x) paste(x, "input_sector", sep = "_"))
    ) |>
      dplyr::mutate(
        weight = .data$weight_input_region * .data$weight_input_sector,
        .keep = "unused"
      ) |>
      dibble::dibble_by(
        to_input = c("to_input_region", "to_input_sector"),
        from_input = c("from_input_region", "from_input_sector"),
        .names_sep = "_"
      ) |>
      purrr::chuck("weight") |>
      tidyr::replace_na(0)
    output_data <- tidyr::expand_grid(
      output_region_data |>
        dplyr::rename_with(\(x) paste(x, "output_region", sep = "_")),
      output_sector_data |>
        dplyr::rename_with(\(x) paste(x, "output_sector", sep = "_"))
    ) |>
      dplyr::mutate(
        weight = .data$weight_output_region * .data$weight_output_sector,
        .keep = "unused"
      ) |>
      dibble::dibble_by(
        from_output = c("from_output_region", "from_output_sector"),
        to_output = c("to_output_region", "to_output_sector"),
        .names_sep = "_"
      ) |>
      purrr::chuck("weight") |>
      tidyr::replace_na(0)
  }

  class_data <- class(data)
  data <- data |>
    dplyr::rename(from_input = "input", from_output = "output")

  data <- input_data %*% data %*% output_data
  data <- data |>
    dplyr::rename(input = "to_input", output = "to_output")
  class(data) <- class_data

  if (check_axes) {
    io_check_axes(data)
  }
  data
}

io_reclass_axis_data <- function(
  axis_data,
  dim_name,
  type,
  from_col,
  to_col,
  weight_col,
  weight_tolerance,
  extra_from,
  call = rlang::caller_env()
) {
  axis_data_name <- rlang::as_label(rlang::enquo(axis_data))

  if (is.null(axis_data)) {
    value <- vctrs::vec_unique(dim_name[[type]])
    axis_data <- tibble::tibble(
      from = value,
      to = value,
      weight = 1
    )
  } else {
    axis_data <- axis_data |>
      dplyr::rename(
        from = {{ from_col }},
        to = {{ to_col }},
        weight = {{ weight_col }}
      )
    # Region or sector names in the table, to compare with `from`.
    if (type == "sector") {
      table_values <- io_sector_name(dim_name)
    } else {
      table_values <- dim_name[[type]]
    }
    io_reclass_check_extra_from(
      from = axis_data$from,
      table_values = table_values,
      axis_data_name = axis_data_name,
      extra_from = extra_from,
      call = call
    )
    weight_total <- axis_data |>
      dplyr::summarise(weight_total = sum(.data$weight), .by = "from") |>
      # Keep missing totals, which can't be checked, as mismatches.
      dplyr::filter_out(
        dplyr::near(.data$weight_total, 1, tol = weight_tolerance)
      )
    if (!vctrs::vec_is_empty(weight_total)) {
      cli::cli_abort(
        c(
          "The weights in {.arg {axis_data_name}} must sum to 1 for each {.var from} value.",
          glue::glue(
            "{weight_total$from}: {format_number(weight_total$weight_total, compare_to = 1)}."
          ) |>
            rlang::set_names("x")
        ),
        call = call
      )
    }
    if (type == "sector") {
      axis_data <- axis_data |>
        dplyr::mutate(
          sector_type = vctrs::vec_slice(
            io_sector_type(dim_name),
            vctrs::vec_match(.data$from, io_sector_name(dim_name))
          )
        ) |>
        dplyr::mutate(
          from = io_sector(.data$sector_type, .data$from),
          to = io_sector(.data$sector_type, .data$to),
          .keep = "unused"
        ) |>
        tidyr::replace_na(list(weight = 1))
    }

    from_axis_data <- axis_data$from
    axis_data <- tibble::tibble(
      from = vctrs::vec_unique(dim_name[[type]])
    ) |>
      dplyr::left_join(axis_data, by = "from") |>
      dplyr::mutate(
        to = .data$to |>
          dplyr::coalesce(.data$from)
      ) |>
      tidyr::replace_na(list(weight = 1))
  }
  axis_data
}

# Check for `from` values of the reclassification data that aren't in the
# table, e.g. typos. Depending on `extra_from`, error, warn, or do nothing.
io_reclass_check_extra_from <- function(
  from,
  table_values,
  axis_data_name,
  extra_from,
  call = rlang::caller_env()
) {
  extra <- setdiff(from, table_values)
  if (extra_from == "ignore" || length(extra) == 0) {
    return(invisible())
  }
  message <- c(
    "{.var from} in {.arg {axis_data_name}} has {length(extra)} value{?s} that {?isn't/aren't} in the table:",
    "x" = "{.val {extra}}"
  )
  if (extra_from == "error") {
    cli::cli_abort(
      c(message, "i" = 'Use {.code extra_from = "ignore"} to drop them.'),
      class = "econio_error_extra_from",
      call = call
    )
  } else {
    cli::cli_warn(message, class = "econio_warning_extra_from", call = call)
  }
  invisible()
}
