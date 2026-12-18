

#' Classify diameters into diameter classes
#'
#' Classifies measured diameters at breast height (DBH, `d`) into diameter classes
#' (`dclass`) of a specified width.
#'
#' @template diameter
#' @template dclass_params
#' @param return_intervals Logical. If `FALSE` (the default), returns numeric
#'   class centers in `cm`. If `TRUE`, returns a factor of class intervals.
#'
#' @return A numeric vector of class centers (`dclass`) in `cm`, or a factor of
#'   class intervals if `return_intervals = TRUE`.
#' @export
#'
#' @examples
#' library(dplyr)
#' inventory_samples |>
#'   mutate(dclass = silv_tree_dclass(diameter))
silv_tree_dclass <- function(
  diameter,
  dmin             = 7.5,
  dmax             = NULL,
  class_length     = 5,
  include_lowest   = TRUE,  # TODO - this argument is ambiguous
  return_intervals = FALSE
) {

  # 0. Validate inputs
  assert_positive_numeric(diameter, "diameter")
  assert_positive_numeric(dmin, "dmin")
  assert_positive_numeric(class_length, "class_length")
  assert_logical(include_lowest, "include_lowest")
  assert_logical(return_intervals, "return_intervals")
  if (!is.null(dmax)) {
    assert_positive_numeric(dmax, "dmax")
    assert_greater_than(dmax, dmin, "dmax")
  }


  # 1. Create intervals depending on user input
  ## - If dmax is NULL, use max diameter from data
  if (is.null(dmax)) {
    cuts_vec <- seq(dmin, max(diameter, na.rm = TRUE) + class_length, class_length)
  } else {
    cli::cli_alert_info(
      "There are {length(diameter[diameter > dmax])} diameter values greater than `dmax = {dmax}`. They will be included in the greatest class."
    )
    diameter[diameter > dmax] <- dmax
    cuts_vec <- c(seq(dmin, dmax, class_length), Inf)
  }


  # 2. Create intervals either ( ] or [ )
  if (include_lowest) {
    intervals_vec <- cut(
      x              = diameter,
      breaks         = cuts_vec,
      right          = FALSE,
      include.lowest = TRUE,
      dig.lab        = 10
    )
  } else {
    intervals_vec <- cut(
      x       = diameter,
      breaks  = cuts_vec,
      dig.lab = 10
    )
  }

  # 3. Return intervals or class center?
  if (!return_intervals) {
    intervals_vec <- cuts_vec[as.numeric(intervals_vec)] + (class_length / 2)
  } else {
    ## Drop redundant levels
    intervals_vec <- droplevels(intervals_vec)
  }

  # 4. Return object
  return(intervals_vec)

}






#' Calculate individual tree basal area (`g`)
#'
#' Calculates the cross-sectional trunk area (`g`) at breast height (1.30 m) in
#' square meters (`m^2`) for individual trees.
#'
#' @template diameter
#' @param units Character. Measurement units of `diameter` (`"mm"`, `"cm"`,
#'   `"dm"`, or `"m"`). Default is `"cm"`.
#'
#' @return A numeric vector of individual tree basal areas (`g`) in `m^2`.
#' @export
#'
#' @details
#' The function uses the next formula:
#'
#' \eqn{g = \frac{\pi}{40000} \cdot D^2}
#'
#' where g is the basal area in \eqn{m^2} of one tree, and D is the diameter in `cm`. 
#' 
#' If you want to calculate the basal area for a group of trees (e.g. per hectares),
#' please use [silv_stand_basal_area()]
#' 
#' @seealso [silv_stand_basal_area()]
#'
#' @examples
#' ## calculate individual basal area
#' silv_tree_basal_area(c(23, 11, 43.5, 94))
silv_tree_basal_area <- function(
  diameter,
  units = "cm"
) {

  # 0. Validate inputs
  assert_positive_numeric(diameter, "diameter")

  # 1. Calculate basal area
  switch(units,
    "mm" = (pi / 4) * (diameter / 1000)**2,
    "cm" = (pi / 4) * (diameter / 100)**2,
    "dm" = (pi / 4) * (diameter / 10)**2,
    "m"  = (pi / 4) * diameter**2,
    cli::cli_abort("Invalid `units`. Use one of {.val {c('mm', 'cm', 'dm', 'm')}}")
  )

}





#' Calculate individual tree or log volume (`v`)
#'
#' Calculates the stem or log volume in cubic meters (`m^3`) using Pressler,
#' Huber, Smalian, or Newton formulas.
#'
#' @param diameter_base Numeric vector of base diameters in `cm` (required for
#'   `"pressler"` if `diameter` is not supplied, `"smalian"`, and `"newton"`).
#' @param diameter_top Numeric vector of top diameters in `cm` (required for
#'   `"smalian"` and `"newton"`).
#' @param diameter_center Numeric vector of mid-section diameters in `cm`
#'   (required for `"huber"` and `"newton"`).
#' @param diameter Numeric vector of diameters at breast height (DBH, `d`) in
#'   `cm` (used by `"pressler"` when `diameter_base` is not supplied).
#' @param height Numeric vector of tree or log heights (`h`) in `m` (required for
#'   all formulas; for `"pressler"`, the Pressler directrix height in `m`).
#' @param formula Character. Volume formula to use: `"pressler"` (default),
#'   `"huber"`, `"smalian"`, or `"newton"`.
#' @param ntrees Numeric vector with the number of trees of the same dimensions
#'   (`N`). Defaults to `1` if `NULL`.
#'
#' @return A numeric vector of volumes (`v`) in `m^3`.
#' @examples
#' silv_tree_volume(diameter_base = 30, height = 20, formula = "pressler")
#' silv_tree_volume(diameter_center = 25, height = 15, formula = "huber")
#' silv_tree_volume(diameter_base = 30, diameter_top = 20, height = 20, formula = "smalian")
#'
#' @export
silv_tree_volume <- function(
    diameter_base   = NULL,
    diameter_top    = NULL,
    diameter_center = NULL,
    diameter        = NULL,
    height          = NULL,
    formula         = "pressler",
    ntrees          = NULL) {

  
  # 0. Validate inputs
  valid_formulas <- c("pressler", "huber", "smalian", "newton")
  if (!formula %in% valid_formulas) {
    cli::cli_abort("Invalid `formula`. Use one of {.val {valid_formulas}}")
  }

  ## Resolve defaults
  if (is.null(ntrees)) ntrees <- 1

  ## For pressler, diameter_base serves as fallback for diameter
  if (formula == "pressler" && is.null(diameter)) diameter <- diameter_base

  ## Declare which parameters each formula requires
  required <- list(
    pressler = c("height", "ntrees", "diameter"),
    huber    = c("height", "ntrees", "diameter_center"),
    smalian  = c("height", "ntrees", "diameter_base", "diameter_top"),
    newton   = c("height", "ntrees", "diameter_base", "diameter_top", "diameter_center")
  )

  ## Assert that required parameters are provided and valid
  params <- list(
    height          = height,
    ntrees          = ntrees,
    diameter        = diameter,
    diameter_base   = diameter_base,
    diameter_top    = diameter_top,
    diameter_center = diameter_center
  )

  for (param in required[[formula]]) {
    assert_positive_numeric(params[[param]], param)
  }

  if (formula == "pressler") {
    cli::cli_alert_warning(
      "When using Pressler formula, height is assumed to be the Pressler \\
       directrix point (i.e., the height at which the stem diameter is half \\
       the base diameter)."
    )
  }

  # Convert diameter in cm to area in m^2: (d/100)^2 * pi/4
  area <- function(d) (pi / 4) * (d / 100)^2

  volume_vec <- switch(
    formula,
    pressler = (2/3) * area(diameter) * height * ntrees,
    huber    = area(diameter_center) * height * ntrees,
    smalian  = (1/2) * (area(diameter_base) + area(diameter_top)) * height * ntrees,
    newton   = (1/6) * (area(diameter_base) + area(diameter_top) + 4 * area(diameter_center)) * height * ntrees
  )

  volume_vec
}


#' Calculate mean DBH (`d`) or derive it from circumference
#'
#' Calculates the arithmetic mean diameter at breast height (DBH, `d`) from two
#' perpendicular cross-caliper measurements (`dbh_1`, `dbh_2`), or derives DBH
#' from trunk circumference at 1.30 m (`perimeter`).
#'
#' @param dbh1 Numeric vector with the first caliper DBH measurement (`d_1`, e.g., in `cm`).
#' @param dbh2 Numeric vector with the second perpendicular caliper DBH measurement (`d_2`, e.g., in `cm`).
#' @param perimeter Numeric vector with trunk circumference at 1.30 m (e.g., in `cm`).
#' @param units Character. Measurement units of inputs (`"mm"`, `"cm"`, `"dm"`,
#'   or `"m"`). Kept for interface consistency; output is returned in the same
#'   units as the input.
#'
#' @return A numeric vector with the mean DBH (`d`) in the same units as the inputs.
#' @export
#'
#' @examples
#' silv_tree_mean_dbh(dbh1 = 20, dbh2 = 22)
#' silv_tree_mean_dbh(perimeter = 65)
silv_tree_mean_dbh <- function(
  dbh1 = NULL,
  dbh2 = NULL,
  perimeter = NULL,
  units = "cm"
) {
  valid_units <- c("mm", "cm", "dm", "m")
  if (!is.character(units) || length(units) != 1L || !units %in% valid_units) {
    cli::cli_abort("Invalid {.arg units}. Use one of {.val {valid_units}}")
  }
  
  if (!is.null(perimeter)) {
    assert_positive_numeric(perimeter, "perimeter")
    # Convert from perimeter to DBH (units remain the same)
    return(perimeter / pi)
  }
  
  if (!is.null(dbh1) && !is.null(dbh2)) {
    assert_positive_numeric(dbh1, "dbh1")
    assert_positive_numeric(dbh2, "dbh2")
    return((dbh1 + dbh2) / 2)
  }
  
  cli::cli_abort("You must provide either {.arg perimeter} or both {.arg dbh1} and {.arg dbh2}.")
}

#' Calculate normal trunk circumference
#'
#' Computes the normal trunk circumference (`diameter * pi`) at breast height (1.30 m).
#'
#' @template diameter
#' @param units Character. Measurement units of `diameter` (`"mm"`, `"cm"`,
#'   `"dm"`, or `"m"`). Output is returned in the same units as `diameter`.
#'
#' @return A numeric vector of normal circumferences in the same units as `diameter` (default: `cm`).
#' @export
#'
#' @examples
#' silv_tree_circumference(20)
silv_tree_circumference <- function(
  diameter,
  units = "cm"
) {
  valid_units <- c("mm", "cm", "dm", "m")
  if (!is.character(units) || length(units) != 1L || !units %in% valid_units) {
    cli::cli_abort("Invalid {.arg units}. Use one of {.val {valid_units}}")
  }
  assert_positive_numeric(diameter, "diameter")
  return(diameter * pi)
}

#' Calculate tree basal area per hectare (`ba_ha` / `g_ha`)
#'
#' Expands individual tree basal area (`g`, in `m^2`) to stand level per hectare
#' (`m^2/ha`) using the tree expansion factor (`expan`).
#'
#' @param diameter Numeric vector of tree DBH (`d`) in `units` (default: `cm`).
#'   Optional if `basal_area` is provided.
#' @param basal_area Numeric vector of individual tree basal area (`g`) in `m^2`.
#'   Optional if `diameter` is provided.
#' @param expansion_factor Numeric vector representing the tree expansion factor
#'   (`expan`, trees/ha represented by each measured tree).
#' @param units Character. Measurement units of `diameter` (`"mm"`, `"cm"`,
#'   `"dm"`, or `"m"`). Default is `"cm"`.
#'
#' @return A numeric vector of expanded tree basal area per hectare (`g_ha`) in `m^2/ha`.
#' @export
#'
#' @examples
#' silv_tree_basal_area_ha(diameter = 20, expansion_factor = 127)
silv_tree_basal_area_ha <- function(
  diameter = NULL,
  basal_area = NULL,
  expansion_factor,
  units = "cm"
) {
  assert_positive_numeric(expansion_factor, "expansion_factor")
  
  if (is.null(basal_area)) {
    if (is.null(diameter)) {
      cli::cli_abort("You must provide either {.arg diameter} or {.arg basal_area}.")
    }
    basal_area <- silv_tree_basal_area(diameter, units = units)
  } else {
    assert_positive_numeric(basal_area, "basal_area")
  }
  
  return(basal_area * expansion_factor)
}

#' Calculate Basal Area of Larger trees (`bal`)
#'
#' Calculates the Basal Area of Larger trees (`bal`, in `m^2/ha`) for each tree
#' within each plot, i.e., the cumulative expanded basal area of trees strictly
#' larger in DBH than the subject tree.
#'
#' @param data A data frame containing tree-level measurements.
#' @param plot_id Unquoted column name with the plot identifier.
#' @param tree_id Unquoted column name with the unique tree identifier within the plot.
#' @param diameter Unquoted column name with tree DBH (`d`, default in `cm`). Optional if `basal_area_ha` is supplied.
#' @param expansion_factor Unquoted column name with the tree expansion factor (`expan`, trees/ha). Optional if `basal_area_ha` is supplied.
#' @param basal_area_ha Unquoted column name with already expanded tree basal area (`g_ha`, in `m^2/ha`). If provided, `expansion_factor` is ignored and `diameter` is only used for sorting.
#' @param units Character. Measurement units of `diameter` (`"mm"`, `"cm"`, `"dm"`, or `"m"`). Default is `"cm"`.
#'
#' @return A numeric vector with `bal` values in `m^2/ha` for each tree.
#' @export
#'
#' @importFrom rlang enquo as_name !! sym quo_is_null
#' @importFrom dplyr group_by arrange mutate desc ungroup select bind_cols n row_number left_join pull
#' @examples
#' \dontrun{
#' inventory_samples |>
#'   dplyr::mutate(bal = silv_tree_bal(
#'     inventory_samples, plot_id, tree_id, diameter, exp_factor))
#' }
silv_tree_bal <- function(
  data,
  plot_id,
  tree_id,
  diameter = NULL,
  expansion_factor = NULL,
  basal_area_ha = NULL,
  units = "cm"
) {
  
  plot_id_q <- rlang::enquo(plot_id)
  tree_id_q <- rlang::enquo(tree_id)
  diameter_q <- rlang::enquo(diameter)
  expansion_factor_q <- rlang::enquo(expansion_factor)
  basal_area_ha_q <- rlang::enquo(basal_area_ha)
  
  if (rlang::quo_is_null(basal_area_ha_q)) {
    if (rlang::quo_is_null(diameter_q) || rlang::quo_is_null(expansion_factor_q)) {
      cli::cli_abort("You must provide either {.arg basal_area_ha} or both {.arg diameter} and {.arg expansion_factor}.")
    }
    data <- data |>
      dplyr::mutate(.g_ha_temp = silv_tree_basal_area_ha(
        diameter = !!diameter_q,
        expansion_factor = !!expansion_factor_q,
        units = units
      ))
    g_ha_col <- rlang::sym(".g_ha_temp")
    sort_col <- diameter_q
  } else {
    g_ha_col <- basal_area_ha_q
    sort_col <- if (!rlang::quo_is_null(diameter_q)) diameter_q else basal_area_ha_q
  }

  res <- data |>
    dplyr::mutate(.row_id = dplyr::row_number())
    
  sorted_data <- res |>
    dplyr::group_by(!!plot_id_q) |>
    dplyr::arrange(dplyr::desc(!!sort_col), .by_group = TRUE) |>
    dplyr::mutate(
      .bal = cumsum(!!g_ha_col) - !!g_ha_col
    ) |>
    dplyr::ungroup()
    
  res <- res |> 
    dplyr::left_join(sorted_data |> dplyr::select(!!tree_id_q, .bal), by = rlang::as_name(tree_id_q)) |>
    dplyr::pull(.bal)

  return(res)
}

#' Calculate Basal Area of Smaller trees (`bas`)
#'
#' Calculates the Basal Area of Smaller trees (`bas`, in `m^2/ha`) for each tree
#' within each plot, i.e., the cumulative expanded basal area of trees smaller
#' in DBH than the subject tree.
#'
#' @inheritParams silv_tree_bal
#'
#' @return A numeric vector with `bas` values in `m^2/ha` for each tree.
#' @export
silv_tree_bas <- function(
  data,
  plot_id,
  tree_id,
  diameter = NULL,
  expansion_factor = NULL,
  basal_area_ha = NULL,
  units = "cm"
) {
  
  plot_id_q <- rlang::enquo(plot_id)
  tree_id_q <- rlang::enquo(tree_id)
  diameter_q <- rlang::enquo(diameter)
  expansion_factor_q <- rlang::enquo(expansion_factor)
  basal_area_ha_q <- rlang::enquo(basal_area_ha)
  
  if (rlang::quo_is_null(basal_area_ha_q)) {
    if (rlang::quo_is_null(diameter_q) || rlang::quo_is_null(expansion_factor_q)) {
      cli::cli_abort("You must provide either {.arg basal_area_ha} or both {.arg diameter} and {.arg expansion_factor}.")
    }
    data <- data |>
      dplyr::mutate(.g_ha_temp = silv_tree_basal_area_ha(
        diameter = !!diameter_q,
        expansion_factor = !!expansion_factor_q,
        units = units
      ))
    g_ha_col <- rlang::sym(".g_ha_temp")
    sort_col <- diameter_q
  } else {
    g_ha_col <- basal_area_ha_q
    sort_col <- if (!rlang::quo_is_null(diameter_q)) diameter_q else basal_area_ha_q
  }

  res <- data |>
    dplyr::mutate(.row_id = dplyr::row_number())
    
  sorted_data <- res |>
    dplyr::group_by(!!plot_id_q) |>
    dplyr::arrange(!!sort_col, .by_group = TRUE) |>
    dplyr::mutate(
      .bas = cumsum(!!g_ha_col) - !!g_ha_col
    ) |>
    dplyr::ungroup()
    
  res <- res |> 
    dplyr::left_join(sorted_data |> dplyr::select(!!tree_id_q, .bas), by = rlang::as_name(tree_id_q)) |>
    dplyr::pull(.bas)

  return(res)
}

#' Calculate individual tree slenderness coefficient
#'
#' Computes the individual tree slenderness coefficient (`h / d`) after
#' converting `height` and `diameter` to the same length unit (`cm`).
#'
#' @param diameter Numeric vector of tree DBH (`d`, default in `cm`).
#' @param height Numeric vector of total tree height (`h`, default in `m`).
#' @param d_units Character. Units of `diameter` (`"mm"`, `"cm"`, `"dm"`, or `"m"`). Default is `"cm"`.
#' @param h_units Character. Units of `height` (`"mm"`, `"cm"`, `"dm"`, or `"m"`). Default is `"m"`.
#'
#' @return A numeric vector of dimensionless slenderness ratios (`h_cm / d_cm`,
#'   numerically equivalent to `(h_m / d_cm) * 100`).
#' @export
#'
#' @examples
#' silv_tree_slenderness(diameter = 20, height = 15)
silv_tree_slenderness <- function(
  diameter,
  height,
  d_units = "cm",
  h_units = "m"
) {
  assert_positive_numeric(diameter, "diameter")
  assert_positive_numeric(height, "height")
  
  h_cm <- switch(h_units,
    "mm" = height / 10,
    "cm" = height,
    "dm" = height * 10,
    "m"  = height * 100,
    cli::cli_abort("Invalid {.arg h_units}. Use one of {.val {c('mm', 'cm', 'dm', 'm')}}")
  )
  
  d_cm <- switch(d_units,
    "mm" = diameter / 10,
    "cm" = diameter,
    "dm" = diameter * 10,
    "m"  = diameter * 100,
    cli::cli_abort("Invalid {.arg d_units}. Use one of {.val {c('mm', 'cm', 'dm', 'm')}}")
  )
  
  return(h_cm / d_cm)
}

#' Calculate tree expansion factor (`expan`)
#'
#' Calculates the tree expansion factor (`expan`, number of trees per hectare
#' represented by each sampled tree) for fixed-area plots or Spanish National
#' Forest Inventory (SNFI) concentric circular plots.
#'
#' @param type Character. Plot sampling design: `"fixed_area"` (default) or `"snfi"`.
#' @param plot_area Numeric vector with plot surface area in `m^2` (or `ha` if
#'   `a_units = "ha"`). Required when `type = "fixed_area"`.
#' @param diameter Numeric vector of tree DBH (`d`, default in `cm`). Required
#'   when `type = "snfi"`, where concentric subplot radii are 5 m (`7.5 <= d < 12.5` cm),
#'   10 m (`12.5 <= d < 22.5` cm), 15 m (`22.5 <= d < 42.5` cm), and 25 m (`d >= 42.5` cm).
#' @param d_units Character. Units of `diameter` (`"mm"`, `"cm"`, `"dm"`, or `"m"`). Default is `"cm"`.
#' @param a_units Character. Units of `plot_area` (`"m2"` or `"ha"`). Default is `"m2"`.
#'
#' @return A numeric vector with the tree expansion factor (`expan`, in `trees/ha`).
#' @export
#'
#' @examples
#' silv_tree_expansion_factor(type = "fixed_area", plot_area = 500)
#' silv_tree_expansion_factor(type = "snfi", diameter = 15)
silv_tree_expansion_factor <- function(
  type = c("fixed_area", "snfi"),
  plot_area = NULL,
  diameter = NULL,
  d_units = "cm",
  a_units = "m2"
) {
  type <- match.arg(type)
  
  if (type == "fixed_area") {
    if (is.null(plot_area)) cli::cli_abort("You must provide {.arg plot_area} for fixed area plots.")
    assert_positive_numeric(plot_area, "plot_area")
    
    if (a_units == "ha") plot_area <- plot_area * 10000
    else if (a_units != "m2") cli::cli_abort("Invalid {.arg a_units}. Use one of {.val {c('m2', 'ha')}}")
    
    return(10000 / plot_area)
  }
  
  if (type == "snfi") {
    if (is.null(diameter)) cli::cli_abort("You must provide {.arg diameter} for SNFI plots.")
    assert_positive_numeric(diameter, "diameter")
    
    d_cm <- switch(d_units,
      "mm" = diameter / 10,
      "cm" = diameter,
      "dm" = diameter * 10,
      "m"  = diameter * 100,
      cli::cli_abort("Invalid {.arg d_units}. Use one of {.val {c('mm', 'cm', 'dm', 'm')}}")
    )
    
    res <- rep(0, length(d_cm))
    res[d_cm >= 7.5 & d_cm < 12.5] <- 10000 / (pi * (5^2))
    res[d_cm >= 12.5 & d_cm < 22.5] <- 10000 / (pi * (10^2))
    res[d_cm >= 22.5 & d_cm < 42.5] <- 10000 / (pi * (15^2))
    res[d_cm >= 42.5] <- 10000 / (pi * (25^2))
    return(res)
  }
}

#' Calculate relative and absolute tree coordinates
#'
#' Converts polar plot measurements (horizontal `distance` and clockwise
#' azimuthal `bearing` from North) into Cartesian coordinates (`x_rel`, `y_rel`)
#' relative to the plot center, and optionally into absolute coordinates
#' (`x_abs`, `y_abs`) when `x_center` and `y_center` are supplied.
#'
#' @param distance Numeric vector of horizontal distances from plot center to tree
#'   (default in `m`).
#' @param bearing Numeric vector of clockwise azimuthal bearings measured from North
#'   (`0` = North, `90` deg / `100` grad = East).
#' @param x_center Numeric scalar or vector with plot center X coordinate (e.g., UTM Easting in `m`), optional.
#' @param y_center Numeric scalar or vector with plot center Y coordinate (e.g., UTM Northing in `m`), optional.
#' @param dist_units Character. Units of `distance` (`"mm"`, `"cm"`, `"dm"`, or `"m"`). Default is `"m"`.
#' @param bearing_units Character. Angular units of `bearing`: `"grad"` (centesimal gradians, 0–400, default),
#'   `"degree"` (0–360), or `"radian"` (0–2*pi).
#'
#' @return A `tibble` with relative Cartesian coordinates (`x_rel`, `y_rel`, in `m`)
#'   and, if `x_center` and `y_center` are provided, absolute coordinates (`x_abs`, `y_abs`, in `m`).
#' @export
#' @importFrom tibble tibble
#'
#' @examples
#' silv_tree_coordinates(distance = 10, bearing = 100)
silv_tree_coordinates <- function(
  distance,
  bearing,
  x_center = NULL,
  y_center = NULL,
  dist_units = "m",
  bearing_units = "grad"
) {
  if (!is.numeric(distance)) cli::cli_abort("{.arg distance} has to be a numeric vector.")
  if (!is.numeric(bearing)) cli::cli_abort("{.arg bearing} has to be a numeric vector.")
  
  d_m <- switch(dist_units,
    "mm" = distance / 1000,
    "cm" = distance / 100,
    "dm" = distance / 10,
    "m"  = distance,
    cli::cli_abort("Invalid {.arg dist_units}. Use one of {.val {c('mm', 'cm', 'dm', 'm')}}")
  )
  
  b_rad <- switch(bearing_units,
    "degree" = bearing * pi / 180,
    "grad"   = bearing * pi / 200,
    "radian" = bearing,
    cli::cli_abort("Invalid {.arg bearing_units}. Use one of {.val {c('degree', 'grad', 'radian')}}")
  )
  
  x_rel <- d_m * sin(b_rad)
  y_rel <- d_m * cos(b_rad)
  
  res <- tibble::tibble(x_rel = x_rel, y_rel = y_rel)
  
  if (!is.null(x_center) && !is.null(y_center)) {
    res$x_abs <- res$x_rel + x_center
    res$y_abs <- res$y_rel + y_center
  }
  
  return(res)
}

#' Calculate live crown ratio (`cr`)
#'
#' Computes the individual tree live crown ratio as `(height - height_base_crown) / height`.
#'
#' @param height Numeric vector of total tree heights (`h`) in `m`.
#' @param height_base_crown Numeric vector of heights to the base of the live crown (`hcb`) in `m`.
#'
#' @return A numeric vector of dimensionless live crown ratios in `[0, 1]`
#'   (multiply by `100` to express as percentage).
#' @export
#'
#' @examples
#' silv_tree_crown_ratio(height = 20, height_base_crown = 8)
silv_tree_crown_ratio <- function(
  height,
  height_base_crown
) {
  assert_positive_numeric(height, "height")
  assert_positive_numeric(height_base_crown, "height_base_crown")
  
  if (any(height_base_crown > height, na.rm = TRUE)) {
    cli::cli_abort("{.arg height_base_crown} cannot be greater than {.arg height}.")
  }
  
  return((height - height_base_crown) / height)
}
