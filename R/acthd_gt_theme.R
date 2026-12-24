#' Color theme for gt tables using ACT Health Directorate palettes
#' 
#' This function allows the user to apply pre-defined theme to a `gt` object.  Palettes are intentionally designed from dark to light (meaning the darker colour will fill the table header), with the exception of `spectral`.  This function takes the minimum and maximum colours in a palette and reduces them to two values.  Applying the `reverse` argument may not lead to desirable results as tables can look odd with light headers and dark row lines.  Applying the `single` argument will reduce the palette to a single colour.  The upper end of the palette (generally darker) is used by default.  Applying the `reverse` argument will use the lighter end of the palette. Text is automatically inverted when `reverse` is applied.
#' 
#' @inherit .acthd_palettes details
#' 
#' @param x The `gt` object to be themed
#' @param palette Character name of ACT palette. See 'details' for valid palette names.
#' @param single Boolean indicating whether the palette should be reduced to a single colour
#' @param reverse Boolean indicating whether the palette should be reversed.
#'
#' @keywords gt table acthd palette color
#'
#' @importFrom dplyr .data
#' 
#' @export
#' 
#' @examples 
#' my_gt_table <- gt::gt(head(mtcars))
#'
#' # Normal theme application
#' my_gt_table |>
#'   acthd_gt_theme()
#'   
#' # Reversed application
#' my_gt_table |>
#'   acthd_gt_theme(palette = "web_purples", reverse = TRUE)
#'  
acthd_gt_theme <- function(x, palette = "web_blues", single = FALSE, reverse = FALSE) {
  
  # Access palette list
  p = acthd_list_palettes(detail="all",objtype = "df") |>
    dplyr::filter(.data$palette_name == palette)
  
  # take minimum and maximum colours
  c1 = p |> 
    dplyr::filter(
      .data$color_order == dplyr::case_match(reverse, 
                                             FALSE ~ base::min(.data$color_order), 
                                             TRUE ~ base::max(.data$color_order)) 
      ) |> 
    dplyr::select("hex_code") |>
    dplyr::pull()
  
  c2 = p |> 
    dplyr::filter(
      .data$color_order == dplyr::case_match(reverse, 
                                             FALSE ~ base::max(.data$color_order), 
                                             TRUE ~ base::min(.data$color_order)) 
      ) |> 
    dplyr::select("hex_code") |>
    dplyr::pull()
  
  # Apply single colour uniformity, if requested
  if (single) {
    c2 = c1
  }
  
  # Invert header text colour, if requested
  if (reverse) {
    htc = "#333333"
  } else (
    htc = "#FFFFFF"
  )
  
  # create gt theme
  x |>
    
    # Set the header row(s) to c1 value with no borders except the bottom
    gt::tab_style(
      style = list(
        gt::cell_fill(color = c1),
        gt::cell_text(color = htc),
        gt::cell_borders(sides = "bottom", color = "transparent", weight = gt::px(1)),
        gt::cell_borders(sides = "top", color = "transparent", weight = gt::px(1)),
        gt::cell_borders(sides = "left", color = "white", weight = gt::px(0)),
        gt::cell_borders(sides = "right", color = "white", weight = gt::px(0))
      ),
      locations = gt::cells_column_labels(columns=gt::everything())
      ) |>
    
    # Set white vertical lines between each column in the body
    gt::tab_style(
      style = list(
        gt::cell_borders(sides = "left", color = "white", weight = gt::px(1)),
        gt::cell_borders(sides = "right", color = "white", weight = gt::px(1))
      ),
      locations = gt::cells_body(columns = gt::everything())
      ) |>
    
    # Set horizontal lines between rows to c2 value
    gt::tab_style(
      style = list(
        gt::cell_borders(sides = "bottom", color = c2, weight = gt::px(1)),
        gt::cell_borders(sides = "top", color = "transparent", weight = gt::px(0))
      ),
      locations = gt::cells_body(rows = gt::everything())
      ) |>
    
    # Remove external borders for the body
    gt::tab_style(
      style = list(
        gt::cell_borders(sides = c("top", "left", "right"), color = "transparent", weight = gt::px(0))
      ),
      locations = gt::cells_body(columns = gt::everything())
      ) |>
    
    # Align the first column to the left
    gt::cols_align(
      align = "left",
      columns = 1
      ) |>
    
    # Align all other columns to the right
    gt::cols_align(
      align = "auto",
      columns = 2:dplyr::last_col()
      ) |>
    
    # Set global table definitions: vertical padding to the header and horizontal padding
    gt::tab_options(
      column_labels.padding = gt::px(12),
      data_row.padding = gt::px(8),
      table.font.size = gt::px(12)
    ) |> 
    gt::opt_horizontal_padding(scale = 2.0)
  
}