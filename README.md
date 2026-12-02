
<!-- README.md is generated from README.Rmd. Please edit that file -->

# rcaiman.registry <img src="man/figures/logo.png" align="right" width="120" height="120" alt="rcaiman suite logo" />

<!-- badges: start -->

<!-- badges: end -->

`rcaiman.registry` provides the infrastructure used by
[rcaiman](https://github.com/GastonMauroDiaz/rcaiman) to describe
imaging systems used in canopy photography.

Registry entries support hemispherical representation of observations,
including acquisitions that cover only part of the hemisphere.

The package implements a structured registry where instrument
characteristics and interpretation rules are declared through
specifications combined into registry entries.

The package also provides tools to export and read **registry
snapshots** (YAML files) that capture a portable subset of a registry
entry.

## Obtain, register, use

Calibration characterizes how a camera and lens system forms images. In
this suite, the resulting parameters are used when processing images;
calibration does not change the camera settings or install corrections
in the equipment.

1.  **Obtain calibration parameters.** Make measurements and fit models
    that relate image positions to viewing directions and describe the
    relative radiometric response of the system.
2.  **Register the results.** Store the parameters in a registry entry
    together with the system identity and the acquisition settings under
    which they apply.
3.  **Use the registered specifications.** Retrieve them to assign
    viewing directions and correct radiometric response when processing
    images with `rcaiman`.

Calibration functions return fitted results. Adding those results to a
registry entry and saving or exporting that entry are separate steps.

## Installation

You can install the development version of rcaiman.registry like so:

``` r
# install.packages("devtools")
devtools::install_github("GastonMauroDiaz/rcaiman.registry")
```

## Registry entries

A registry entry represents a complete technical description of an
imaging system. It typically combines:

- a `signature` declaring the expected metadata values
- a `band_spec` defining band interpretation
- a `geometry_spec` defining the directional reference frame of the
  image
- a `radiometry_spec` defining how pixel values should be interpreted

## How to create and navigate a registry entry

The package provides helper functions that allow you to build a valid
registry entry step by step:

``` r
my_entry <- new_registry_entry(
  "Nikon_Coolpix5700.FCE9.CIEFAP",
  body = "E5700",
  body_manufacturer = "NIKON CORP",
  body_serial = "7053067",
  lens = "Zoom Nikkor ED 8.9-71.2mm 1:2.8-4.2",
  lens_manufacturer = "NIKON CORP",
  auxiliary_lens = "Fisheye Converter FC-E9 0.2x",
  auxiliary_lens_manufacturer = "NIKON CORP",
  institution = "CIEFAP"
)

path <- system.file("external/nikon_coolpix5700_fce9_ciefap_snippet.R",
                    package = "rcaiman.registry")
source(path)
head(metadata_rules, n = 2)
#> $auto_focus
#> $auto_focus$group
#> [1] "Composite"
#> 
#> $auto_focus$tag
#> [1] "AutoFocus"
#> 
#> $auto_focus$label
#> [1] "AutoFocus"
#> 
#> $auto_focus$expected
#> [1] "On"
#> 
#> 
#> $cfapattern
#> $cfapattern$group
#> [1] "Composite"
#> 
#> $cfapattern$tag
#> [1] "CFAPattern"
#> 
#> $cfapattern$label
#> [1] "CFAPattern"
#> 
#> $cfapattern$expected
#> [1] "[Yellow,Cyan][Green,Magenta]"

my_entry <- add_signature(
  my_entry,
  id = "raw",
  dim = c(1288, 962),
  validated_with_libraw = "0.21.1",
  validated_with_exiftool = "13.59",
  rules = metadata_rules
)

my_entry <- add_band_spec(
  my_entry,
  signature = "raw",
  id = "cygm",
  cfa_pattern =  matrix(c("Green", "Yellow",
                          "Magenta", "Cyan"), byrow = TRUE, ncol = 2),
  spectral_mapping = list(Red = "Magenta", Green = "Green", Blue = "Cyan")
)

my_entry <- add_geometry_spec(
  my_entry,
  band_spec = "cygm",
  signature = "raw",
  id = "simple_method",
  model = "radial_projection",
  parameters = c(0.63723886, 0.03455758, -0.02225094),
  center_of_vision = c(639, 469),
  normalization_radius = 377.6047,
  normalization_angle = 90,
  notes = "Calibration project: https://doi.org/10.5281/zenodo.24760024",
  contact_information = "gastonmaurodiaz@gmail.com"
)

my_entry <- add_radiometry_spec(
  my_entry,
  signature = "raw",
  band_spec = "cygm",
  geometry_spec = "simple_method",
  id = "simple_method",
  model = "simple_polynomial",
  parameters = list("0" = list("Cyan" = c(0.0638 - 0.101))),
  notes = "Documented in 10.1016/j.agrformet.2024.110020" ,
  contact_information = "gastonmaurodiaz@gmail.com"
)
```

A registry entry available in memory can be quickly inspected to
understand which instrument it describes:

``` r
my_entry
#> <Registry entry>
#> 
#> Instrument system
#> -----------------
#> ID:            Nikon_Coolpix5700.FCE9.CIEFAP
#> Configuration: Camera body + auxiliary lens
#> Institution:   CIEFAP
#> Camera body:
#>   Model:        E5700
#>   Manufacturer: NIKON CORP
#>   Serial:       7053067
#> Lens:
#>   Model:        Zoom Nikkor ED 8.9-71.2mm 1:2.8-4.2
#>   Manufacturer: NIKON CORP
#> Auxiliary lens:
#>   Model:        Fisheye Converter FC-E9 0.2x
#>   Manufacturer: NIKON CORP
#> 
#> Registry contents
#> -----------------
#> Signatures: 1
#> 
#> * raw
#>     Band specifications: 1
#>       - cygm (geometry: 1)
#>           - simple_method (radiometry: 1)
#> 
#> Total band specifications: 1
#> Total geometry specifications: 1
#> Total radiometry specifications: 1
```

`summary()` can be used to list the specification identifiers.

``` r
summary(my_entry)
#> 
#> Registry entry - Summary
#> ========================
#> 
#> Signatures (1)
#> ---------------------------------
#> * raw
#>     Dimensions:
#>       - 1288 x 962
#>     Band specifications (1):
#>       - cygm
#>           Geometry specifications (1):
#>             - simple_method
#>                 Radiometry specifications (1):
#>                   * simple_method
```

The `get_*()` helpers allow specifications to be retrieved easily for
use in scripts that interact with `rcaiman`.

``` r
my_signature <- get_signature(my_entry, "raw")
my_bands <- get_band_spec(my_signature, "cygm")
my_geometry_spec <- get_geometry_spec(my_bands, "simple_method")
my_radiometry_spec <- get_radiometry_spec(my_geometry_spec, "simple_method")
```

A registry snapshot can be exported as a YAML file to be distributed as
metadata alongside preprocessed images.

``` r
export_registry_snapshot(
  registry_entry = my_entry,
  signature = "raw",
  band_spec = "cygm",
  geometry_spec = "simple_method",
  radiometry_spec = "simple_method",
  file = "my_snapshot.yaml"
)
```

## On calibration

The functions `calibrate_geometry()`, `sample_radiometry()`, and
`calibrate_radiometry()` provide support for implementing the simple
calibration method described in:

Díaz, G. M., Lang, M., & Kaha, M. (2024).\
*Simple calibration of fisheye lenses for hemispherical photography of
the forest canopy.*\
Agricultural and Forest Meteorology, 352, 110020.\
<https://doi.org/10.1016/j.agrformet.2024.110020>

## Registry architecture

The registry project can be organised as a small modular suite of
packages:

rcaiman.registry → registry framework

rcaiman.registry.data → registry entries maintained by the
*rcaiman.registry* maintainer

rcaiman.registry.foo → registry entries maintained by individual groups

## Extending the registry

The `rcaiman.registry.<foo>` naming convention improves discoverability
and signals that the package extends the registry project. Replacing
`<foo>` with a lab or project name provides an intuitive naming scheme.

Packages following this pattern would typically depend on
`rcaiman.registry` and contain `hs_registry_entry` objects describing
specific imaging systems. Alternatively, when resources for creating a
full R package are not available, a simple repository containing YAML
snapshot files may be deemed appropriate.

### Publishing entries and calibration projects

Registry entries and the projects that produced them can be distributed
separately, linked by a persistent identifier. GitHub can host a package
or snapshot collection, while a data repository such as Zenodo can
preserve the calibration projects, including the original RAW
photographs.

A practical workflow with
[rcaiman-projects](https://github.com/GastonMauroDiaz/rcaiman-projects)
is:

1.  Maintain the complete working project in a location of your choice,
    outside the package repository.
2.  Use **Save As** to create a temporary copy for publication. Retain
    the RAW photographs, manually digitized masks and points, project
    metadata, and scripts. Remove generated sensor data and preprocessed
    image collections that the workflow can reconstruct.
3.  Archive this copy on Zenodo with instructions to open the project,
    use **Extract**, and run the scripts in their numbered order. Record
    the software versions used to produce the calibration.
4.  Copy the resulting registry entry (RDS) into the extension package’s
    `data-raw` directory and use an R script to prepare the packaged
    dataset. Link the entry’s documentation to the archived project
    using the DOI of the corresponding version. Snapshot collections can
    provide the same link alongside their YAML files.

This keeps the distributed specifications connected to the measurements
and processing that produced them, without storing large image
collections in the package repository. The equipment identity documents
which physical system was calibrated; applying its specifications to
another system remains a scientific decision.

The
[rcaiman.registry.data](https://github.com/GastonMauroDiaz/rcaiman.registry.data)
collection follows this approach. Other groups can maintain their own
packages or snapshot collections and publish their calibration projects
independently.
