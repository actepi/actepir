#' Color scale constructor for ACT Health Directorate palettes
#' 
#' This function allows the user to apply pre-defined theme to a ggplot object.
#'
#' @param flip Boolean to indicate if the ggplot object has had `coord_flip()` applied to it.
#'
#' @keywords gpplot2 internal
#'
#' @examples 
#' # Normal theme application
#' ggplot2::ggplot(ggplot2::mpg, ggplot2::aes(manufacturer, fill = manufacturer)) +
#'   ggplot2::geom_bar() +
#'   ggplot2::coord_flip() +
#'   actepir:::acthd_ggplot_theme(flip=TRUE)
#'   
#' # Flipped application
#' ggplot2::ggplot(ggplot2::mpg, ggplot2::aes(manufacturer, fill = manufacturer)) +
#'   ggplot2::geom_bar() +
#'   ggplot2::coord_flip() +
#'   actepir:::acthd_ggplot_theme(flip=TRUE)
#'  
acthd_ggplot_theme <- function(flip=FALSE) {
  
  thm = ggplot2::theme(
    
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
    legend.position = "right", 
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
    
    # X (vertical grids)
    panel.grid.major.x  = ggplot2::element_blank(),
    panel.grid.minor.x  = ggplot2::element_blank(),
    axis.ticks.x        = ggplot2::element_blank(),
    
    # Y (horizontal grids)
    panel.grid.major.y  = ggplot2::element_line(),
    panel.grid.minor.y  = ggplot2::element_line(),
    axis.ticks.y        = ggplot2::element_line()
  )
  
  if (flip) {
    
    thm = thm + ggplot2::theme(
      
      # X (vertical grids)
      panel.grid.major.x  = ggplot2::element_line(),
      panel.grid.minor.x  = ggplot2::element_line(),
      axis.ticks.x        = ggplot2::element_line(),
      
      # Y (horizontal grids)
      panel.grid.major.y  = ggplot2::element_blank(),
      panel.grid.minor.y  = ggplot2::element_blank(),
      axis.ticks.y        = ggplot2::element_blank()
    )
    
  }
  
  return(thm)
  
}