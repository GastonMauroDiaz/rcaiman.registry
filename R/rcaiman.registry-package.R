#' @details
#' Registry entries support hemispherical representation of observations,
#' including acquisitions that cover only part of the hemisphere. See
#' [hs_registry_entry] for the definition of hemispherical imaging system
#' used in this registry.
#'
#' @section Obtain, register, use:
#' Calibration characterizes how the imaging system forms images. The resulting
#' parameters are used in subsequent image processing; they do not change
#' the camera settings or install corrections in the equipment.
#'
#' 1. **Obtain** parameters from measurements using [calibrate_geometry()] or
#'    [calibrate_radiometry()], for example.
#' 2. **Register** them in an [hs_registry_entry] using [add_geometry_spec()]
#'    and [add_radiometry_spec()], together with the system identity and
#'    the conditions under which they apply. Save or export the entry for reuse.
#' 3. **Use** the specifications retrieved with [get_geometry_spec()] and
#'    [get_radiometry_spec()] in \pkg{rcaiman} to assign viewing directions
#'    and correct radiometric response.
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @importFrom graphics points
#' @importFrom magrittr %>%
#' @importFrom stats coefficients
#' @importFrom stats lm
#' @importFrom stats splinefun
#' @importFrom terra rast
#' @importFrom terra vect
## usethis namespace: end
NULL

#' @import rcaiman
NULL

# https://groups.google.com/g/rdevtools/c/qT6cJt6DLJ0
# spurious importFrom to avoid note
#' @importFrom Rdpack c_Rd
NULL

# https://github.com/tidyverse/magrittr/issues/29
#' @importFrom utils globalVariables
NULL
utils::globalVariables(c("."))
