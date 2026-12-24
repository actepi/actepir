#' Auto format ggplot object
#' 
#' This function allows the user to apply pre-defined theme to a ggplot object.
#'
#' @param x `gt()` object to have theme applied to it.
#'
#' @keywords gpplot2 acthd
#'
#' @export
#' 
#' @examples 
#' # Two-step application
#' output = ggplot2::mpg |> 
#'   ggplot2::ggplot(ggplot2::aes(x = manufacturer, y=hwy)) +
#'   ggplot2::geom_col()
#' output |> 
#'   acthd_ggplot_autotheme()
#'   
#' # Single-step application
#' { output = ggplot2::mpg |> 
#'     ggplot2::ggplot(ggplot2::aes(x = manufacturer, y=hwy)) +
#'     ggplot2::geom_col()
#' } |> 
#'   acthd_ggplot_autotheme()
#'  
acthd_ggplot_autotheme <- function(x) {
  
  plot = base::sapply(x$layers, function(layer) class(layer$geom)[1]) 
  
  is_flipped = base::inherits(x$coordinates, "CoordFlip")
  
  result = x + ggplot2::theme(
    
    # Overall settings
    text = ggplot2::element_text(color = "#333740"),
    title = ggplot2::element_text(face = "bold", size = 10),
    line = ggplot2::element_line(color = "#e6e5e5"),
    
    # Title
    plot.title = ggplot2::element_text(
      color = "#333740", hjust = 0, face = "bold", size = 14,
      margin = ggplot2::margin(0,0,0.75,0,"cm")
    ),
    
    # Legend
    legend.position = "bottom", 
    legend.title=ggplot2::element_blank(),
    
    # Plot and borders
    plot.margin = ggplot2::margin(0.5, 0.5, 0.5, 0.5, "cm"),
    
    panel.background = ggplot2::element_rect(fill = "#FFFFFF"),
    #axis.line.x = element_line(linetype = "solid"),
    
    # Gridlines
    panel.grid = ggplot2::element_line(color = "#e6e5e5", linetype = "solid"),
    
    # Axis elements
    axis.title = ggplot2::element_text(face = "bold", size = 9),
    axis.text  = ggplot2::element_text(size = 9),
    
    # Axis ticks
    axis.ticks = ggplot2::element_line(color = "#e6e5e5"),
    #axis.ticks.x = element_blank()
    #axis.ticks.y = element_blank()
    
  )

  # gridlines
  if(is_flipped){
    
    result = result + ggplot2::theme(
      # X (vertical grids)
      panel.grid.major.x  = ggplot2::element_line(),
      panel.grid.minor.x  = ggplot2::element_line(),
      axis.ticks.x        = ggplot2::element_line(),
      # Y (horizontal grids)
      panel.grid.major.y  = ggplot2::element_blank(),
      panel.grid.minor.y  = ggplot2::element_blank(),
      axis.ticks.y        = ggplot2::element_blank()
    )
    
  } else {
    
    result = result + ggplot2::theme(
      # X (vertical grids)
      panel.grid.major.x  = ggplot2::element_blank(),
      panel.grid.minor.x  = ggplot2::element_blank(),
      axis.ticks.x        = ggplot2::element_blank(),
      # Y (horizontal grids)
      panel.grid.major.y  = ggplot2::element_line(),
      panel.grid.minor.y  = ggplot2::element_line(),
      axis.ticks.y        = ggplot2::element_line()
    )
    
  }
  
  if (any(plot %in% c("GeomPoint"))) {
    result = result + ggplot2::geom_point(shape=16, size = 2.5)
  }

  if (any(plot %in% c("GeomLine"))) {
    result = result + ggplot2::geom_line(linewidth=0.5)
  }
  
  if (any(plot %in% c("GeomArea"))) {
    result = result + ggplot2::geom_area(alpha = 0.3, linewidth=0.5)
  }

  if (any(plot %in% c("GeomTile"))) {
    
    result = result + ggplot2::theme(
      # remove all grids
      panel.grid.major.x  = ggplot2::element_blank(),
      panel.grid.minor.x  = ggplot2::element_blank(),
      axis.ticks.x        = ggplot2::element_blank(),
      panel.grid.major.y  = ggplot2::element_blank(),
      panel.grid.minor.y  = ggplot2::element_blank(),
      axis.ticks.y        = ggplot2::element_blank()
      ) +
      
      # set standard tile style
      ggplot2::geom_tile(color = "#FFF")
    
  }
  
  # if (any(plot %in% c("GeomBar","GeomCol","GeomHistogram","GeomLine"))) {
  #   
  # }
  
  # if (any(plot %in% c("GeomPoint"))) {
  #   
  #   result = result + theme(
  #     # X (vertical grids)
  #     panel.grid.major.x  = element_line(),
  #     panel.grid.minor.x  = element_line(),
  #     axis.ticks.x        = element_line(),
  #     
  #     # Y (horizontal grids)
  #     panel.grid.major.y  = element_line(),
  #     panel.grid.minor.y  = element_line(),
  #     axis.ticks.y        = element_line()
  #   )
  #   
  # }
  
  return(result)
}

