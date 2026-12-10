
#' Calculate stand basal area (`G`)
#'
#' Calculates basal area in square meters (`m^2`) or square meters per hectare
#' (`m^2/ha`, `G`) when `ntrees` gives trees per hectare.
#'
#' @template diameter
#' @template ntrees
#' @param units Character. Measurement units of `diameter` (`"mm"`, `"cm"`,
#'   `"dm"`, or `"m"`). Default is `"cm"`.
#'
#' @return A numeric vector of basal area in `m^2` (or `m^2/ha` when `ntrees`
#'   represents trees per hectare).
#' @export
#'
#' @details
#' The function uses the formula:
#'
#' \eqn{G = \frac{\pi}{40000} \cdot D^2 \cdot \text{ntrees}}
#'
#' where `G` is the basal area in \eqn{m^2}, and `D` is the diameter in `cm`. If
#' `ntrees` is the number of trees per hectare (`N`, trees/ha), then the result is
#' in \eqn{m^2/ha}. For grouped diameter classes, it is recommended to use the
#' quadratic mean diameter (`dg`) calculated with [silv_stand_qmean_diameter()].
#' 
#' Note that if \code{ntrees = NULL}, the output of the function will be exactly
#' the same as in [silv_tree_basal_area()].
#'
#' @examples
#' ## calculate G for inventory data grouped by plot_id and species
#' library(dplyr)
#' inventory_samples |>
#' mutate(dclass = silv_tree_dclass(diameter)) |>
#'   summarise(
#'     height = mean(height, na.rm = TRUE),
#'     ntrees = n(),
#'     .by    = c(plot_id, species, dclass)
#'   ) |>
#'   mutate(
#'     ntrees_ha = silv_density_ntrees_ha(ntrees, plot_size = 10),
#'     dg        = silv_stand_qmean_diameter(dclass, ntrees_ha),
#'     g         = silv_stand_basal_area(dclass, ntrees_ha),
#'     .by       = c(plot_id, species)
#'   )
silv_stand_basal_area <- function(
  diameter,
  ntrees = NULL,
  units = "cm"
) {

  # 0. Validate inputs
  assert_positive_numeric(diameter, "diameter")
  if (is.numeric(ntrees) && length(ntrees) != length(diameter)) 
    cli::cli_abort("`ntrees` must have the same length as `diameter` or be NULL")

  ## If ntrees = NULL, only one tree assumed
  if (is.null(ntrees)) {
    ntrees <- rep(1, length(diameter))
  } else {
    assert_positive_numeric(ntrees, "ntrees")
  }

  # 1. Calculate basal area
  switch(units,
    "mm" = (pi / 4) * (diameter / 1000)**2 * ntrees,
    "cm" = (pi / 4) * (diameter / 100)**2 * ntrees,
    "dm" = (pi / 4) * (diameter / 10)**2 * ntrees,
    "m"  = (pi / 4) * diameter**2 * ntrees,
    cli::cli_abort("Invalid `units`. Use one of {.val {c('mm', 'cm', 'dm', 'm')}}")
  )

}





#' Calculate stand dominant height (`h0` / `Ho`)
#'
#' Calculates stand dominant height (`h0` / `Ho`, in `m`) using the Assmann
#' or Hart definition.
#'
#' @template diameter
#' @template height
#' @template ntrees
#' @param which Character. Method to calculate dominant height: `"assman"` (default,
#'   Assmann's definition) or `"hart"`. See Details.
#'
#' @details
#' The dominant height \eqn{H_0} (`Ho`, in `m`) is the mean height of dominant
#' trees, which is less affected than overall mean height by thinning or other treatments.
#'
#' - \bold{Assmann} (`which = "assman"`): calculates \eqn{H_0} as the mean height
#' of the 100 thickest trees per hectare.
#'
#' - \bold{Hart} (`which = "hart"`): calculates \eqn{H_0} as the mean height of the
#' 100 tallest trees per hectare.
#'
#' When \code{ntrees = NULL}, the function will assume that each diameter and height
#' belongs to only one tree. If you have data aggregated by hectare, supply the
#' number of trees per hectare (`trees/ha`) in this argument.
#'
#' @references Assmann, E. (1970) The principles of forest yield study: Studies in the
#' organic production, structure, increment, and yield of forest stands. Pergamon Press, Oxford.
#'
#' @return A numeric vector of dominant heights (`h0`) in `m`.
#' @export
#' @include utils-not-exported.R
#'
#' @examples
#' ## calculate h0 for inventory data grouped by plot_id and species
#' library(dplyr)
#' inventory_samples |>
#' mutate(dclass = silv_tree_dclass(diameter)) |>
#'   summarise(
#'     height = mean(height, na.rm = TRUE),
#'     ntrees = n(),
#'     .by    = c(plot_id, species, dclass)
#'   ) |>
#'   mutate(
#'     ntrees_ha = silv_density_ntrees_ha(ntrees, plot_size = 10),
#'     h0        = silv_stand_dominant_height(dclass, height, ntrees_ha),
#'     .by       = c(plot_id, species)
#'   )
silv_stand_dominant_height <- function(
  diameter,
  height,
  ntrees = NULL,
  which = c("assman", "hart")
) {

  # 0. Validate inputs
  dh_method <- match.arg(which)
  assert_positive_numeric(diameter, "diameter")
  assert_positive_numeric(height, "height")


  # 1. Create a data frame with input variables
  if (is.null(ntrees)) {
    data <- data.frame(
      d  = diameter,
      h  = height,
      nt = 1
    )
  } else {
    ## Validate ntrees as numeric after cheking it's not a NULL
    assert_positive_numeric(ntrees, "ntrees")
    data <- data.frame(
      d  = diameter,
      h  = height,
      nt = ntrees
    )
  }

  # 2. Calculate dominant height
  if (tolower(dh_method) == "assman") {
    h0 <- data |>
      ## sort descending by diameter class
      dplyr::arrange(dplyr::desc(d)) |>
      dplyr::mutate(
        .cumtrees = cumsum(nt),
        .nmax     = which(.cumtrees >= 100)[1],
        .nmax     = if (is.na(.nmax[1])) which.max(.cumtrees) else .nmax,
        .do       = calc_dominant_metric(.nmax, nt, h)
      ) |>
      dplyr::pull(.do)
  } else {
    h0 <- data |>
      ## sort descending by height
      dplyr::arrange(dplyr::desc(h)) |>
      dplyr::mutate(
        .cumtrees = cumsum(nt),
        .nmax     = which(.cumtrees >= 100)[1],
        .nmax     = if (is.na(.nmax[1])) which.max(.cumtrees) else .nmax,
        .do       = calc_dominant_metric(.nmax, nt, h)
      ) |>
      dplyr::pull(.do)
  }


  # 3. If it's not vectorized, retrieve just one value
  if (is.null(ntrees)) h0[1] else h0

}





#' Calculate stand dominant diameter (`d0` / `Do`)
#'
#' Calculates stand dominant diameter (`d0` / `Do`, in `cm`) using the Assmann
#' and Friedrich method or the Weise method.
#'
#' @template diameter
#' @template ntrees
#' @param which Character. Method to calculate dominant diameter: `"assman"` (default,
#'   Assmann's definition) or `"weise"`. See Details.
#'
#' @details
#' The dominant diameter \eqn{D_0} (`Do`, in `cm`) is the mean diameter of dominant
#' trees per hectare. Therefore, `diameter` (`cm`) and `ntrees` (`trees/ha`) should
#' be vectors of the same length.
#'
#' - \bold{Assmann} (`which = "assman"`): calculates \eqn{D_0} as the mean diameter
#' of the 100 thickest trees per hectare.
#'
#' - \bold{Weise} (`which = "weise"`): calculates \eqn{D_0} as the quadratic mean
#' diameter of the 20% thickest trees per hectare.
#'
#' @return A numeric vector of dominant diameters (`d0`) in `cm`.
#' @export
#' @include utils-not-exported.R
#'
#' @examples
#' ## calculate d0 for inventory data grouped by plot_id and species
#' library(dplyr)
#' inventory_samples |>
#' mutate(dclass = silv_tree_dclass(diameter)) |>
#'   summarise(
#'     height = mean(height, na.rm = TRUE),
#'     ntrees = n(),
#'     .by    = c(plot_id, species, dclass)
#'   ) |>
#'   mutate(
#'     ntrees_ha = silv_density_ntrees_ha(ntrees, plot_size = 10),
#'     d0        = silv_stand_dominant_diameter(dclass, ntrees_ha),
#'     .by       = c(plot_id, species)
#'   )
silv_stand_dominant_diameter <- function(
  diameter,
  ntrees = NULL,
  which = c("assman", "weise")
) {

  # 0. Validate inputs
  dh_method <- match.arg(which)
  assert_positive_numeric(diameter, "diameter")


  # 1. Create a data frame with input variables
  if (is.null(ntrees)) {
    data <- data.frame(
      d  = diameter,
      nt = 1
    )
  } else {
    assert_positive_numeric(ntrees, "ntrees")
    data <- data.frame(
      d  = diameter,
      nt = ntrees
    )
  }

  # 2. Calculate dominant diameter
  if (tolower(dh_method) == "assman") {
    d0 <- data |> 
        ## sort descending by diameter class
        dplyr::arrange(dplyr::desc(d)) |>
        dplyr::mutate(
          .cumtrees = cumsum(nt),
          .nmax     = which(.cumtrees >= 100)[1],
          .nmax     = if (is.na(.nmax[1])) which.max(.cumtrees) else .nmax,
          .do       = calc_dominant_metric(.nmax, nt, d)
        ) |>
        dplyr::pull(.do)
  } else {
    n_tickest_trees <- 0.2 * sum(data$nt)
    d0 <- data |> 
      ## sort descending by diameter class
      dplyr::arrange(dplyr::desc(d)) |>
      dplyr::mutate(
        .cumtrees = cumsum(nt),
        nt_sel = calc_accumulated_trees(nt, .cumtrees, n_tickest_trees),
        .do = silv_stand_qmean_diameter(d, nt_sel)
      ) |> 
      dplyr::pull(.do)
  }


  # 3. If it's not vectorized, retrieve just one value
  if (is.null(ntrees)) d0[1] else d0

}





#' Calculate Lorey's mean height (`h_lorey` / `hL`)
#'
#' Calculates the stand mean height weighted by basal area (`h_L`, in `m`).
#'
#' @template height
#' @template g
#' @template ntrees
#'
#' @return A numeric vector of Lorey's mean heights (`h_lorey`) in `m`.
#' @export
#'
#' @details
#' The function calculates Lorey's mean height according to:
#'
#' \deqn{h_L = \frac{\sum n_i g_i h_i}{\sum n_i g_i}}
#'
#' When ntrees is not provided (i.e. \code{ntrees = NULL}) the formula is simply
#' the weighted mean of the provided heights and basal areas:
#'
#' \deqn{h_L = \frac{\sum g_i h_i}{\sum g_i}}
#'
#' @examples
#' ## Calculate Lorey's Height by plot and species
#' library(dplyr)
#' inventory_samples |>
#'   mutate(g = silv_tree_basal_area(diameter)) |>
#'   summarise(
#'     lh  = silv_stand_lorey_height(height, g),
#'     .by = c(plot_id, species)
#'   )
silv_stand_lorey_height <- function(
  height, 
  g, 
  ntrees = NULL
) {

  # 0. Handle errors
  assert_same_length(height, g, names = c("height", "g"))

  # 1. Calculate
  if (is.null(ntrees)) {
    weighted.mean(height, g)
  } else {
    assert_positive_numeric(ntrees, "ntrees")
    assert_same_length(height, ntrees, names = c("height", "ntrees"))
    weighted.mean(height, g * ntrees)
  }

}





#' Calculate quadratic mean diameter (`dg`)
#'
#' Computes the stand quadratic mean diameter (`dg`, in `cm`), optionally
#' weighted by tree counts or trees per hectare (`ntrees`).
#'
#' @template diameter
#' @template ntrees
#'
#' @return A numeric vector of quadratic mean diameters (`dg`) in `cm`.
#' @export
#'
#' @examples
#' ## calculate dg for inventory data grouped by plot_id and species
#' library(dplyr)
#' inventory_samples |>
#' mutate(dclass = silv_tree_dclass(diameter)) |>
#'   summarise(
#'     height = mean(height, na.rm = TRUE),
#'     ntrees = n(),
#'     .by    = c(plot_id, species, dclass)
#'   ) |>
#'   mutate(
#'     ntrees_ha = silv_density_ntrees_ha(ntrees, plot_size = 10),
#'     h0        = silv_stand_dominant_height(dclass, height, ntrees_ha),
#'     dg        = silv_stand_qmean_diameter(dclass, ntrees_ha),
#'     .by       = c(plot_id, species)
#'   )
#'
#' ## calculate dg for a vector of diameters
#' silv_stand_qmean_diameter(c(12.5, 23.5, 14, 16, 18.5))
silv_stand_qmean_diameter <- function(
  diameter,
  ntrees = NULL
) {

  # 0. Validate inputs
  assert_positive_numeric(diameter, "diameter")

  # 1. Calculate squared mean diameter
  if (is.null(ntrees)) {
    sqrt(
      weighted.mean(
        x = diameter**2,
        w = rep(1, length(diameter))
      )
    )
  } else {
    assert_positive_numeric(ntrees, "ntrees")
    assert_same_length(diameter, ntrees, names = c("diameter", "ntrees"))
    sqrt(
      weighted.mean(
        x = diameter**2,
        w = ntrees
      )
    )
  }

}


#' Calculate Site Factor / Stand Form (`SF`)
#'
#' Computes the Site Factor (`SF`, also known as Stand Form, in `m`), a
#' diameter-height based site quality index used in growth models for mixed,
#' uneven-aged, or unknown-age stands, following Aguirre et al. (2022).
#'
#' @param species Character vector of scientific names of the tree species (e.g., `"Pinus sylvestris"`).
#' @param d0 Numeric vector of stand dominant diameters (`Do`) in `cm`.
#' @param h0 Numeric vector of stand dominant heights (`Ho`) in `m`.
#'
#' @return A numeric vector representing the Site Factor (`SF`, expected dominant
#'   height in `m` at reference diameter `d_ref`), or `NA_real_` for unsupported species.
#' @export
#'
#' @references
#' Aguirre, A., Moreno-Fernández, D., Alberdi, I., Hernández, L., Adame, P.,
#' Cañellas, I., & Montes, F. (2022). Mapping forest site quality at national
#' level. Forest Ecology and Management, 508, 120043.
#' \doi{10.1016/j.foreco.2022.120043}
#'
#' @examples
#' silv_site_factor(species = "Pinus sylvestris", d0 = 25, h0 = 15)
silv_site_factor <- function(species, d0, h0) {
  # 0. Validate inputs
  assert_positive_numeric(d0, "d0")
  assert_positive_numeric(h0, "h0")
  if (!is.character(species)) {
    cli::cli_abort("{.arg species} must be a character vector.")
  }

  n_trees <- max(length(d0), length(h0), length(species))
  
  if (length(d0) == 1) d0 <- rep(d0, n_trees)
  if (length(h0) == 1) h0 <- rep(h0, n_trees)
  if (length(species) == 1) species <- rep(species, n_trees)
  
  assert_same_length(d0, h0, names = c("d0", "h0"))
  assert_same_length(d0, species, names = c("d0", "species"))

  sf_values <- rep(NA_real_, n_trees)
  
  # 1. Get coefficients
  coefs_tbl <- silviculture::site_factor_models
  
  for (i in seq_len(n_trees)) {
    sp <- species[i]
    Do <- d0[i]
    Ho <- h0[i]
    
    if (is.na(sp) || is.na(Do) || is.na(Ho)) next
    
    sp_data <- coefs_tbl[coefs_tbl$species == sp, ]
    
    if (nrow(sp_data) == 0) {
      cli::cli_warn("Species {.val {sp}} not found in Site Factor models.")
      next
    }
    
    sp_data <- sp_data[1, ]
    model <- sp_data$model
    a <- sp_data$param_a
    b <- sp_data$param_b
    c <- sp_data$param_c
    Do_ref <- sp_data$d_ref
    
    if (Ho <= 1.3) {
      cli::cli_warn("Dominant height {.val {Ho}} must be greater than 1.3 m for species {.val {sp}}.")
      next
    }
    
    if (model == "Hossfeld II - a") {
      denominator <- (Do / sqrt(Ho - 1.3)) + b * (Do_ref - Do)
      sf_values[i] <- 1.3 + (Do_ref^2) / (denominator^2)
    } else if (model == "Hossfeld II - b") {
      inner_term <- (Do / sqrt(Ho - 1.3)) - a
      denominator <- a + inner_term * (Do_ref / Do)
      sf_values[i] <- 1.3 + (Do_ref^2) / (denominator^2)
    } else if (model == "Bertalanffy-Richards - a") {
      numerator <- 1 - exp(-b * Do_ref)
      denominator <- 1 - exp(-b * Do)
      sf_values[i] <- 1.3 + (Ho - 1.3) * (numerator / denominator)^c
    } else if (model == "Bertalanffy-Richards - b") {
      inner_val <- 1 - ((Ho - 1.3) / a)^(1 / c)
      if (inner_val <= 0) {
        cli::cli_warn("Invalid inputs for Bertalanffy-Richards - b log calculation for species {.val {sp}}.")
        next
      }
      sf_values[i] <- 1.3 + a * ((exp(log(inner_val) * (Do_ref / Do)))^c)
    }
  }
  
  return(sf_values)
}


#' Calculate stand slenderness index
#'
#' The stand slenderness index is defined as `(H / D) * 100`, where `H` is
#' height in `m` and `D` is diameter in `cm` (equivalent to the dimensionless
#' ratio `H / D` expressed as a percentage). It can be applied to mean height and
#' quadratic mean diameter (`dg`), or to dominant height (`Ho`) and dominant
#' diameter (`Do`).
#'
#' @template height
#' @template diameter
#'
#' @return A numeric vector representing the stand slenderness index (dimensionless
#'   `H / D` ratio scaled to `%`, i.e., `100 * height [m] / diameter [cm]`).
#' @export
#'
#' @details
#' The formula used is:
#' \deqn{Slenderness = \frac{H}{D} \times 100}
#' where H is the height in meters and D is the diameter in centimeters.
#'
#' @examples
#' ## Calculate slenderness using mean height and quadratic mean diameter
#' silv_stand_slenderness(height = 18, diameter = 25)
silv_stand_slenderness <- function(height, diameter) {
  # 0. Validate inputs
  assert_positive_numeric(height, "height")
  assert_positive_numeric(diameter, "diameter")
  
  if (length(height) != length(diameter) && length(height) != 1 && length(diameter) != 1) {
    cli::cli_abort("{.arg height} and {.arg diameter} must have the same length or length 1.")
  }
  
  # 1. Calculate slenderness
  slenderness <- (height / diameter) * 100
  return(slenderness)
}
