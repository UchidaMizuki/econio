io_sector <- function(sector_type, sector_name) {
  vctrs::new_rcrd(
    list(type = sector_type, name = sector_name),
    class = "econ_io_sector"
  )
}

io_input_sector <- function(sector_type, sector_name, import_type) {
  values <- switch(
    import_type,
    competitive_import = c(
      "industry",
      "value_added",
      "industry_total",
      "value_added_total",
      "total"
    ),
    noncompetitive_import = c(
      "industry",
      "import",
      "value_added",
      "industry_total",
      "import_total",
      "value_added_total",
      "total"
    )
  )
  if (import_type == "competitive_import" && "import" %in% sector_type) {
    cli::cli_abort(
      '{.code "import"} is not allowed in input sector types when {.code import_type = "competitive_import"}.'
    )
  }
  sector_type <- rlang::arg_match(sector_type, values, multiple = TRUE)
  sector_type <- factor(sector_type, values)

  io_sector(sector_type, sector_name)
}

io_output_sector <- function(sector_type, sector_name, import_type) {
  values <- switch(
    import_type,
    competitive_import = c(
      "industry",
      "final_demand",
      "export",
      "import",
      "industry_total",
      "final_demand_total",
      "export_total",
      "import_total",
      "total"
    ),
    noncompetitive_import = c(
      "industry",
      "final_demand",
      "export",
      "industry_total",
      "final_demand_total",
      "export_total",
      "total"
    )
  )
  if (import_type == "noncompetitive_import" && "import" %in% sector_type) {
    cli::cli_abort(
      '{.code "import"} is not allowed in output sector types when {.code import_type = "noncompetitive_import"}.'
    )
  }
  sector_type <- rlang::arg_match(sector_type, values, multiple = TRUE)
  sector_type <- factor(sector_type, values)

  io_sector(sector_type, sector_name)
}

#' Get sector types
#'
#' @param x An `econ_io_sector` object or a data frame with a column named
#' `sector`.
#'
#' @return A vector of sector types.
#'
#' @export
io_sector_type <- function(x) {
  if (is.data.frame(x)) {
    x <- x$sector
  }
  vctrs::field(x, "type")
}

#' Get sector names
#'
#' @param x An `econ_io_sector` object or a data frame with a column named
#' `sector`.
#'
#' @return A vector of sector names.
#'
#' @export
io_sector_name <- function(x) {
  if (is.data.frame(x)) {
    x <- x$sector
  }
  vctrs::field(x, "name")
}

#' @export
format.econ_io_sector <- function(x, ...) {
  sector_type <- vctrs::field(x, "type")
  sector_name <- vctrs::field(x, "name")
  stringr::str_c("<", sector_type, "> ", sector_name)
}

#' @export
pillar_shaft.econ_io_sector <- function(x, ...) {
  sector_type <- vctrs::field(x, "type")
  sector_name <- vctrs::field(x, "name")
  formatted <- stringr::str_c(
    pillar::style_subtle(stringr::str_c("<", sector_type, ">")),
    " ",
    sector_name
  )
  pillar::new_pillar_shaft_simple(formatted)
}

#' @export
vec_ptype_full.econ_io_sector <- function(x, ...) {
  "sector"
}

#' @export
vec_ptype_abbr.econ_io_sector <- function(x, ...) {
  "sector"
}

#' @method vec_ptype2 econ_io_sector
#' @export
vec_ptype2.econ_io_sector <- function(x, y, ..., x_arg = "", y_arg = "") {
  UseMethod("vec_ptype2.econ_io_sector")
}

#' @export
vec_ptype2.econ_io_sector.econ_io_sector <- function(
  x,
  y,
  ...,
  x_arg = "",
  y_arg = ""
) {
  type <- vec_ptype2(vctrs::field(x, "type"), vctrs::field(y, "type"))
  name <- vec_ptype2(vctrs::field(x, "name"), vctrs::field(y, "name"))
  io_sector(type, name)
}

#' @method vec_cast econ_io_sector
#' @export
vec_cast.econ_io_sector <- function(x, to, ...) {
  UseMethod("vec_cast.econ_io_sector")
}

#' @export
vec_cast.econ_io_sector.econ_io_sector <- function(x, to, ...) {
  type <- vec_cast(vctrs::field(x, "type"), vctrs::field(to, "type"))
  name <- vec_cast(vctrs::field(x, "name"), vctrs::field(to, "name"))
  io_sector(type, name)
}
