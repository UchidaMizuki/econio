#' Reclassify an input-output table
#'
#' @param data An input-output table.
#' @param input_region_data,input_sector_data,output_region_data,output_sector_data
#' Data frames used to reclassify the input and output regions and sectors.
#' If `NULL`, no reclassification is performed for that axis. By default,
#' `NULL`.
#' @param from_col,to_col,weight_col Names of the columns in the
#' reclassification data. Defaults are `"from"`, `"to"`, and `"weight"`. If the
#' weight column is missing, all weights are 1, i.e. the data only aggregates
#' values.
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
    if (!rlang::has_name(axis_data, weight_col)) {
      axis_data <- axis_data |>
        dplyr::mutate(weight = 1)
      weight_col <- "weight"
    }
    axis_data <- axis_data |>
      dplyr::rename(
        from = {{ from_col }},
        to = {{ to_col }},
        weight = {{ weight_col }}
      )
    io_reclass_check_extra_from(
      from = axis_data$from,
      values = if (type == "sector") {
        io_sector_name(dim_name)
      } else {
        dim_name[[type]]
      },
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

io_reclass_check_extra_from <- function(
  from,
  values,
  axis_data_name,
  extra_from,
  call = rlang::caller_env()
) {
  extra <- vctrs::vec_unique(from[!vctrs::vec_in(from, values)])
  if (extra_from == "ignore" || vctrs::vec_is_empty(extra)) {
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

#' Find the common classification of two classifications
#'
#' Given a many-to-many correspondence between two classifications, e.g. the
#' sectors of a prefectural table and those of the national table, builds the
#' finest classification that both can be aggregated into without splitting
#' any value, and the data to reclassify each of them into it with
#' [io_reclass()]. The common values are the connected components of the
#' bipartite graph whose edges are the rows of `data`: values connected through
#' any chain of correspondences are merged, so that the common values never
#' overlap and cover both classifications. All weights are 1, so the
#' reclassified tables keep their totals.
#'
#' A common value is named after the only `y` value it contains, if any, then
#' after the only `x` value it contains, if any, and otherwise after its `y`
#' values joined by `sep`, in order of appearance.
#'
#' @param data A data frame with one row per pair of corresponding values,
#' e.g. read from a CSV file. Duplicate rows are ignored. Every value of each
#' classification must appear in at least one row.
#' @param x_col,y_col Names of the columns of the two classifications in
#' `data`.
#' @param sep A string to join the names of the `y` values in a common value.
#' By default, `" + "`.
#'
#' @return A list of two data frames with columns `from`, `to`, and `weight`,
#' named by `x_col` and `y_col`, to pass to [io_reclass()] for the tables
#' classified by the `x` and `y` classifications, respectively.
#'
#' @export
#'
#' @examples
#' correspondence <- tibble::tribble(
#'   ~pref,       ~nation,
#'   "crops",     "rice",
#'   "crops",     "wheat",
#'   "livestock", "livestock",
#'   "mining",    "mining",
#'   "food",      "food",
#'   "beverages", "food"
#' )
#' io_reclass_common(correspondence, x_col = "pref", y_col = "nation")
io_reclass_common <- function(data, x_col, y_col, sep = " + ") {
  rlang::check_required(data)
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}."
    )
  }
  rlang::check_string(x_col)
  rlang::check_string(y_col)
  rlang::check_string(sep)
  if (x_col == y_col) {
    cli::cli_abort("{.arg x_col} and {.arg y_col} must be different.")
  }

  data <- data |>
    dplyr::select(x = tidyselect::all_of(x_col), y = tidyselect::all_of(y_col))
  for (col in c("x", "y")) {
    if (anyNA(data[[col]])) {
      cli::cli_abort(
        "{.var {c(x = x_col, y = y_col)[[col]]}} in {.arg data} must not have missing values."
      )
    }
  }
  data <- vctrs::vec_unique(data)

  x <- vctrs::vec_unique(data$x)
  y <- vctrs::vec_unique(data$y)
  size_x <- vctrs::vec_size(x)
  group <- connected_components(
    from = vctrs::vec_match(data$x, x),
    to = size_x + vctrs::vec_match(data$y, y),
    n = size_x + vctrs::vec_size(y)
  )
  values <- vctrs::vec_rbind(
    tibble::tibble(axis = "x", from = x, group = group[seq_len(size_x)]),
    tibble::tibble(
      axis = "y",
      from = y,
      group = group[size_x + seq_along(y)]
    )
  )
  names <- values |>
    dplyr::summarise(
      to = if (sum(.data$axis == "y") == 1) {
        .data$from[.data$axis == "y"]
      } else if (sum(.data$axis == "x") == 1) {
        .data$from[.data$axis == "x"]
      } else {
        paste(.data$from[.data$axis == "y"], collapse = sep)
      },
      .by = "group"
    )
  duplicated_names <- vctrs::vec_unique(names$to[vctrs::vec_duplicate_detect(
    names$to
  )])
  if (!vctrs::vec_is_empty(duplicated_names)) {
    cli::cli_abort(
      c(
        "Common values must have unique names.",
        "x" = "Names used by more than one common value: {.val {duplicated_names}}."
      )
    )
  }
  values <- values |>
    dplyr::left_join(names, by = "group") |>
    dplyr::mutate(weight = 1)

  list(
    values |>
      dplyr::filter(.data$axis == "x") |>
      dplyr::select("from", "to", "weight"),
    values |>
      dplyr::filter(.data$axis == "y") |>
      dplyr::select("from", "to", "weight")
  ) |>
    rlang::set_names(c(x_col, y_col))
}

# Connected components of an undirected graph with `n` nodes and edges between
# `from` and `to`, as the smallest node of each component, by union-find.
connected_components <- function(from, to, n) {
  parent <- seq_len(n)
  find <- function(i) {
    while (parent[[i]] != i) {
      i <- parent[[i]]
    }
    i
  }
  for (k in seq_along(from)) {
    root_from <- find(from[[k]])
    root_to <- find(to[[k]])
    if (root_from != root_to) {
      parent[[max(root_from, root_to)]] <- min(root_from, root_to)
    }
  }
  vapply(seq_len(n), find, integer(1))
}
