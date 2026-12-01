## ----setup, include = FALSE---------------------------------------------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)


## ----function-prepare_point---------------------------------------------------------------------------------------------

#' Create an sf point
#'
#' @param x X coordinate.
#' @param y Y coordinate.
#' @param epsg EPSG code.
#'
#' @return sf object.
#'
#' @examples
#' pt <- prepare_point(
#'   275000,
#'   6790000
#' )
#'
#' @export
prepare_point <- function(
  x,
  y,
  epsg = 2154
) {

  sf::st_as_sf(
    data.frame(
      x = x,
      y = y
    ),
    coords = c("x", "y"),
    crs = epsg
  )

}



## ----tests-prepare_point------------------------------------------------------------------------------------------------

test_that("prepare_point exists", {

  expect_true(
    is.function(prepare_point)
  )

})



## ----function-find_nearest_sim2_cell------------------------------------------------------------------------------------

#' Find nearest SIM2 grid cell
#'
#' @param con Database connection.
#' @param point sf point.
#' @param schema Schema name.
#' @param table Grid table.
#' @param geom_column Geometry column.
#'
#' @return Data frame.
#'
#' @export
find_nearest_sim2_cell <- function(
  con,
  point,
  schema = "meteo",
  table = "sim2_grid",
  geom_column = "geom"
) {

  wkt <- sf::st_as_text(
    sf::st_geometry(point)[[1]]
  )

  sql <- paste0(
"
SELECT *
FROM ", schema, ".", table, "
ORDER BY ",
geom_column,
" <-> ST_GeomFromText('",
wkt,
"',",
sf::st_crs(point)$epsg,
")
LIMIT 1
"
  )

  DBI::dbGetQuery(
    con,
    sql
  )

}



## ----tests-find_nearest_sim2_cell---------------------------------------------------------------------------------------

test_that("find_nearest_sim2_cell exists", {

  expect_true(
    is.function(
      find_nearest_sim2_cell
    )
  )

})



## ----function-get_sim2_variables----------------------------------------------------------------------------------------

#' List SIM2 variables
#'
#' @param con Database connection.
#' @param schema Schema.
#' @param table Table.
#'
#' @return Character vector.
#'
#' @export
get_sim2_variables <- function(
  con,
  schema = "meteo",
  table = "sim2_quotidien"
) {

  DBI::dbListFields(
    con,
    DBI::Id(
      schema = schema,
      table = table
    )
  )

}



## ----tests-get_sim2_variables-------------------------------------------------------------------------------------------

test_that("get_sim2_variables exists", {

  expect_true(
    is.function(get_sim2_variables)
  )

})



## ----function-get_sim2_daily_series-------------------------------------------------------------------------------------

#' Get daily SIM2 series
#'
#' @param con Database connection.
#' @param lambx Grid coordinate.
#' @param lamby Grid coordinate.
#' @param start_date Start date.
#' @param end_date End date.
#' @param schema Schema.
#' @param table Table.
#'
#' @return Data frame.
#'
#' @export
get_sim2_daily_series <- function(
  con,
  lambx,
  lamby,
  start_date = NULL,
  end_date = NULL,
  schema = "meteo",
  table = "sim2_quotidien"
) {

  sql <- paste0(
"
SELECT *
FROM ",
schema,
".",
table,
"
WHERE lambx = ",
lambx,
"
AND lamby = ",
lamby
  )

  if (!is.null(start_date)) {

    sql <- paste0(
      sql,
      " AND date >= '",
      start_date,
      "'"
    )

  }

  if (!is.null(end_date)) {

    sql <- paste0(
      sql,
      " AND date <= '",
      end_date,
      "'"
    )

  }

  sql <- paste0(
    sql,
    " ORDER BY date"
  )

  DBI::dbGetQuery(
    con,
    sql
  )

}



## ----tests-get_sim2_daily_series----------------------------------------------------------------------------------------

test_that("get_sim2_daily_series exists", {

  expect_true(
    is.function(
      get_sim2_daily_series
    )
  )

})



## ----function-get_sim2_monthly_series-----------------------------------------------------------------------------------

#' Get monthly SIM2 series
#'
#' @param con Database connection.
#' @param lambx Grid coordinate.
#' @param lamby Grid coordinate.
#' @param schema Schema.
#' @param table Table.
#'
#' @return Data frame.
#'
#' @export
get_sim2_monthly_series <- function(
  con,
  lambx,
  lamby,
  schema = "meteo",
  table = "sim2_mensuel"
) {

  sql <- paste0(
"
SELECT *
FROM ",
schema,
".",
table,
"
WHERE lambx=",
lambx,
"
AND lamby=",
lamby,
"
ORDER BY annee, mois
"
  )

  DBI::dbGetQuery(
    con,
    sql
  )

}



## ----function-get_sim2_annual_series------------------------------------------------------------------------------------

#' Get annual SIM2 series
#'
#' @param data Monthly dataframe.
#' @param variable Variable name.
#' @param fun Aggregation function.
#'
#' @return Data frame.
#'
#' @export
get_sim2_annual_series <- function(
  data,
  variable,
  fun = sum
) {

  stats::aggregate(
    data[[variable]],
    by = list(
      year = data$annee
    ),
    FUN = fun,
    na.rm = TRUE
  )

}



## ----tests-get_sim2_annual_series---------------------------------------------------------------------------------------

test_that("get_sim2_annual_series exists", {

  expect_true(
    is.function(
      get_sim2_annual_series
    )
  )

})



## ----function-aggregate_sim2_by_period----------------------------------------------------------------------------------

#' Aggregate SIM2 values
#'
#' @param data Data frame.
#' @param group_var Grouping column.
#' @param variable Variable.
#' @param fun Aggregation function.
#'
#' @return Data frame.
#'
#' @export
aggregate_sim2_by_period <- function(
  data,
  group_var,
  variable,
  fun = mean
) {

  stats::aggregate(
    data[[variable]],
    by = list(
      data[[group_var]]
    ),
    FUN = fun,
    na.rm = TRUE
  )

}



## ----function-extract_sim2_on_polygon-----------------------------------------------------------------------------------

#' Extract SIM2 cells intersecting polygon
#'
#' @param grid sf grid.
#' @param polygon sf polygon.
#'
#' @return sf object.
#'
#' @export
extract_sim2_on_polygon <- function(
  grid,
  polygon
) {

  idx <- sf::st_intersects(
    grid,
    polygon,
    sparse = FALSE
  )

  grid[apply(idx, 1, any), ]

}



## ----tests-extract_sim2_on_polygon--------------------------------------------------------------------------------------

test_that("extract_sim2_on_polygon exists", {

  expect_true(
    is.function(
      extract_sim2_on_polygon
    )
  )

})



## ----function-get_sim2_reference_period---------------------------------------------------------------------------------

#' Compute climatic reference
#'
#' @param data Data frame.
#' @param variable Variable.
#' @param start_year First year.
#' @param end_year Last year.
#'
#' @return Numeric.
#'
#' @export
get_sim2_reference_period <- function(
  data,
  variable,
  start_year = 1991,
  end_year = 2020
) {

  ref <- subset(
    data,
    annee >= start_year &
      annee <= end_year
  )

  mean(
    ref[[variable]],
    na.rm = TRUE
  )

}



## ----tests-get_sim2_reference_period------------------------------------------------------------------------------------

test_that("get_sim2_reference_period exists", {

  expect_true(
    is.function(
      get_sim2_reference_period
    )
  )

})



## ----example-complete---------------------------------------------------------------------------------------------------

pt <- prepare_point(
  275000,
  6790000
)

cell <- find_nearest_sim2_cell(
  con,
  pt
)

daily <- get_sim2_daily_series(
  con,
  lambx = cell$lambx,
  lamby = cell$lamby
)

monthly <- get_sim2_monthly_series(
  con,
  lambx = cell$lambx,
  lamby = cell$lamby
)

ref <- get_sim2_reference_period(
  monthly,
  "preliq"
)

annual <- get_sim2_annual_series(
  monthly,
  "preliq"
)



## ----function-get_sim2_from_point---------------------------------------------------------------------------------------
#' Get SIM2 data from a geographic point
#'
#' Retrieve SIM2 time series from the nearest SIM2 cell.
#'
#' @param con Database connection.
#' @param x Lambert-93 X coordinate.
#' @param y Lambert-93 Y coordinate.
#' @param start_date Optional start date.
#' @param end_date Optional end date.
#' @param schema Schema name.
#' @param grid_table SIM2 grid table.
#' @param data_table SIM2 data table.
#'
#' @return A data.frame.
#'
#' @examples
#' \dontrun{
#'
#' serie <- get_sim2_from_point(
#'   con,
#'   x = 275000,
#'   y = 6790000
#' )
#'
#' }
#'
#' @export
get_sim2_from_point <- function(
  con,
  x,
  y,
  start_date = NULL,
  end_date = NULL,
  schema = "meteo",
  grid_table = "sim2_grid",
  data_table = "sim2_quotidien"
) {

  point <- prepare_point(
    x = x,
    y = y
  )

  cell <- find_nearest_sim2_cell(
    con = con,
    point = point,
    schema = schema,
    table = grid_table
  )

  get_sim2_daily_series(
    con = con,
    lambx = cell$lambx,
    lamby = cell$lamby,
    start_date = start_date,
    end_date = end_date,
    schema = schema,
    table = data_table
  )

}


## ----test-get_sim2_from_point-------------------------------------------------------------------------------------------
test_that("get_sim2_from_point exists", {

  expect_true(
    is.function(
      get_sim2_from_point
    )
  )

})

