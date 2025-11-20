###################################################################
#################     qac Colour Palettes  ######################
###################################################################

## Aproach modified from https://qac.svbtle.com/creating-corporate-colour-palettes-for-ggplot2


qac_cols <- c(`lake_grey`    = "#7a7f99",
              `control_grey` = "#474959",
              `light_blue`   = "#379cbf",
              `green_blue`   = "#3ecc81", 
              `lime_green`   = "#79d841", 
              `qac_yellow`   = "#e5ca45", 
              `qac_red`      = "#f2414a")


#' Function to extract qac colours as hex codes
#'
#' @param ... Character names of qac_colours 
#'

qac_colours <- function(...){
 
  cols <- c(...)
  
  if (is.null(cols))
    return (qac_cols)
  
  qac_cols[cols]

}


qac_pals <- list(
  `qac_just_treatments` = qac_colours("light_blue", "green_blue", "lime_green", "qac_yellow", "qac_red"),
  `qac_1_control` = qac_colours("control_grey", "light_blue", "green_blue", "lime_green", "qac_yellow", "qac_red"),
  `qac_3_controls` = qac_colours("control_grey", "control_grey", "control_grey", "light_blue", "green_blue", "lime_green", "qac_yellow", "qac_red"),
  `qac_1_control_and_lake_ref` = qac_colours("lake_grey", "control_grey", "light_blue", "green_blue", "lime_green", "qac_yellow", "qac_red"),
  `qac_3_controls_and_lake_ref` = qac_colours("lake_grey", "control_grey", "control_grey", "control_grey", "light_blue", "green_blue", "lime_green", "qac_yellow", "qac_red"),
  `qac_1_control_and_tritium` = qac_colours("control_grey", "light_blue", "green_blue", "lime_green", "qac_yellow", "qac_red", "lake_grey"),
  `qac_3_controls_and_tritium` = qac_colours("control_grey", "control_grey", "control_grey", "light_blue", "green_blue", "lime_green", "qac_yellow", "qac_red", "lake_grey"))



#' Return function to interpolate a qac colour palette
#'
#' @param palette Character name of palette in qac_palettes
#' @param reverse Boolean indicating whether the palette should be reversed
#' @param ... Additional arguments to pass to colourRampPalette()
#'

qac_palettes <- function(palette = "qac_just_treatments", reverse = FALSE, ...) {
    
  pal <- qac_pals[[palette]]
  
  if (reverse) pal <- rev(pal)
  
  colorRampPalette(pal, ...)
}
  

#' colour scale constructor for qac colours
#'
#' @param palette Character name of palette in qac_palettes
#' @param discrete Boolean indicating whether colour aesthetic is discrete or not
#' @param reverse Boolean indicating whether the palette should be reversed
#' @param ... Additional arguments passed to discrete_scale() or
#'            scale_colour_gradientn(), used respectively when discrete is TRUE or FALSE
#'
scale_colour_qac <- function(palette = "qac_1_control", discrete = TRUE, reverse = FALSE, ...) {
  
  pal <- qac_palettes(palette = palette, reverse = reverse)
  
  if (discrete) {
    discrete_scale("colour", paste0("qac_", palette), palette = pal, ...)
  } else {
    scale_colour_gradientn(colours = pal(256), ...)
  }
}

#' Fill scale constructor for qac colours
#'
#' @param palette Character name of palette in qac_palettes
#' @param discrete Boolean indicating whether colour aesthetic is discrete or not
#' @param reverse Boolean indicating whether the palette should be reversed
#' @param ... Additional arguments passed to discrete_scale() or
#'            scale_fill_gradientn(), used respectively when discrete is TRUE or FALSE
#'
scale_fill_qac <- function(palette = "qac_1_control", discrete = TRUE, reverse = FALSE, ...) {
  pal <- qac_palettes(palette = palette, reverse = reverse)
  
  if (discrete) {
    discrete_scale("fill", paste0("qac_", palette), palette = pal, ...)
  } else {
    scale_fill_gradientn(colours = pal(256), ...)
  }
}