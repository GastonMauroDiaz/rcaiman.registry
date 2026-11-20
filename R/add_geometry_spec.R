.new_geometry_spec <- function(
    id, model, parameters, center_of_vision,
    normalization_radius = NULL, normalization_angle = NULL,
    max_off_axis_angle = 90, max_observed_off_axis_angle = NULL,
    date, notes = NULL, contact_information = NULL
) {
  x <- structure(list(
    id = id,
    model = model,
    parameters = parameters,
    center_of_vision = center_of_vision,
    normalization_radius = normalization_radius,
    normalization_angle = normalization_angle,
    max_off_axis_angle = max_off_axis_angle,
    max_observed_off_axis_angle = max_observed_off_axis_angle,
    date = date,
    notes = notes,
    contact_information = contact_information,
    radiometry = list()
  ), class = "geometry_spec")
  .check_geometry_spec(x)
  x
}

#' Add a geometry spec to an existing registry entry
#'
#' @description
#' Add a [geometry_spec] to a [hs_registry_entry] object.
#'
#' @details
#' The specification describes internal viewing directions. Orient an
#' acquisition separately with [rcaiman::direction_image()]. Models and their
#' equations are documented in [rcaiman::set_internal_geometry()].
#'
#' Validation delegates to the core's internal geometry contract. The radial
#' polynomial must satisfy its normalization and be strictly increasing over
#' the calculation interval. The observed calibration maximum records experimental
#' coverage.
#'
#' @param id character vector of length one. Identifier of the geometry spec.
#'   Must use snake_case (lowercase letters, numbers, and underscores only)
#' @param signature character vector of length one. Identifier of
#'   signature containing the selected band specification.
#' @param band_spec character vector of length one. Identifier of the band
#'   specification to which the geometry spec will be attached.
#' @param model character vector of length one. Geometry model implemented in
#'   \pkg{rcaiman}. Either `"radial_projection"` or
#'   `"anisotropic_projection"`.
#'   The anisotropic model interface is experimental and may change without
#'   a deprecation period; see [rcaiman::set_internal_geometry()].
#' @param parameters model parameters following
#'   [rcaiman::set_internal_geometry()]. For `"radial_projection"`, a numeric
#'   vector of polynomial coefficients predicting relative radius from
#'   off-axis angle in radians. For `"anisotropic_projection"`, a named list
#'   with `off_axis_coef`, `sin_internal_azimuth_coef`,
#'   `cos_internal_azimuth_coef`, and `atan_scale`.
#' @param center_of_vision integer-like numeric vector of length two.
#'   Snapped optical center in continuous image coordinates `c(x, y_down)`,
#'   measured from the upper-left corner of the grid declared by the metadata
#'   signature. Integer coordinates lie on pixel boundaries. The center need
#'   not be inside the image.
#' @param normalization_radius positive numeric vector of length one. Radius
#'   in pixels at `normalization_angle`. May be fractional. Required for the
#'   radial model; ignored by the anisotropic model.
#' @param normalization_angle positive numeric vector of length one, at most
#'   180. Off-axis angle in degrees where the radial polynomial equals one
#'   (tolerance 0.01). Required for the radial model; ignored by the anisotropic
#'   model. Declaring this value does not rescale coefficients; use
#'   [rcaiman::normalize_projection_coef()] to change their reference.
#' @param max_off_axis_angle positive numeric vector of length one, at most
#'   180. Angular calculation limit in degrees for the radial model. Defaults
#'   to 90; ignored by the anisotropic model.
#' @param max_observed_off_axis_angle optional numeric vector of length one
#'   in `[0, 180]`. Maximum off-axis angle, in degrees, represented by the
#'   observations used for geometric calibration. Independent of normalization
#'   and the calculation limit; it does not clip computed directions.
#' @param notes optional character vector of length one. Free-form notes
#'   providing context, scope, assumptions, or references relevant to this
#'   specification (e.g. publications).
#' @param contact_information optional character vector of length one. Contact
#'   information for the specification maintainer or responsible person.
#'
#' @inheritParams add_signature
#'
#' @return
#' A [hs_registry_entry] object with the [geometry_spec] object
#' appended to the selected [band_spec].
#'
#' @export
#'
#' @examples
#' my_entry <- new_registry_entry(
#'   "Nikon_Coolpix5700.FCE9.CIEFAP",
#'   body = "E5700",
#'   body_manufacturer = "NIKON CORP",
#'   body_serial = "7053067",
#'   lens = "Zoom Nikkor ED 8.9-71.2mm 1:2.8-4.2",
#'   lens_manufacturer = "NIKON CORP",
#'   auxiliary_lens = "Fisheye Converter FC-E9 0.2x",
#'   auxiliary_lens_manufacturer = "NIKON CORP",
#'   institution = "CIEFAP"
#' )
#'
#' path <- system.file("external/nikon_coolpix5700_fce9_ciefap_snippet.R",
#'                     package = "rcaiman.registry")
#' source(path)
#' metadata_rules
#'
#' my_entry <- add_signature(
#'   my_entry,
#'   id = "raw",
#'   dim = c(1288, 962),
#'   validated_with_libraw = "0.21.1",
#'   validated_with_exiftool = "13.59",
#'   rules = metadata_rules
#' )
#'
#' my_entry <- add_band_spec(
#'   my_entry,
#'   signature = "raw",
#'   id = "cygm",
#'   cfa_pattern =  matrix(c("Green", "Yellow",
#'                           "Magenta", "Cyan"), byrow = TRUE, ncol = 2),
#'   spectral_mapping = list(Red = "Magenta", Green = "Green", Blue = "Cyan")
#' )
#'
#' my_entry <- add_geometry_spec(
#'   my_entry,
#'   band_spec = "cygm",
#'   signature = "raw",
#'   id = "simple_method",
#'   model = "radial_projection",
#'   parameters = c(0.63723886, 0.03455758, -0.02225094),
#'   center_of_vision = c(639, 469),
#'   normalization_radius = 377.6047,
#'   normalization_angle = 90,
#'   notes = "Documented in rcaiman.registry.data source code, folder data-raw",
#'   contact_information = "gastonmaurodiaz@gmail.com"
#' )
#'
#' my_sig <- get_signature(my_entry, "raw")
#' my_geometry_spec <- get_geometry_spec(my_sig, "cygm", "simple_method")
#' \dontrun{
#' g <- set_internal_geometry(my_sig$dim, my_geometry_spec)
#' plot(g)
#' }
add_geometry_spec <- function(
    registry_entry, signature, band_spec, id, model, parameters,
    center_of_vision, normalization_radius = NULL, normalization_angle = NULL,
    max_off_axis_angle = 90, max_observed_off_axis_angle = NULL,
    date = NULL, notes = NULL, contact_information = NULL
) {
  band <- get_band_spec(registry_entry, signature, band_spec)
  .check_vector(id, "character", 1)
  if (id %in% names(band$geometry)) {
    stop(
      sprintf(
        "Geometry spec '%s' already exists under band '%s' in embedded metadata '%s'.",
        id, band_spec, signature
      ), call. = FALSE
    )
  }
  if (is.null(date)) date <- Sys.Date()
  spec <- .new_geometry_spec(
    id = id, model = model, parameters = parameters,
    center_of_vision = center_of_vision,
    normalization_radius = normalization_radius,
    normalization_angle = normalization_angle,
    max_off_axis_angle = max_off_axis_angle,
    max_observed_off_axis_angle = max_observed_off_axis_angle,
    date = date, notes = notes, contact_information = contact_information
  )
  registry_entry[[signature]]$bands[[band_spec]]$geometry[[id]] <- spec
  registry_entry
}
