# ============================================================================
# UNIVERSAL SPATIAL VISUALIZATION ENGINE
# ============================================================================

#' Generate Spatial Choropleth Maps with Dynamic Inset Clipping and Labeling
#'
#' @param data sf object containing spatial polygons and risk factor variables.
#' @param fill_var Character string specifying the column name to be plotted on the fill scale.
#' @param fill_scale_custom ggplot2 scale object (e.g., scale_fill_distiller) for custom color palettes.
#' @param target_bbox Named numeric vector (xmin, xmax, ymin, ymax) defining coordinates to crop for an inset map view.
#' @param title_inset Character string for the subtitle displayed on inset views.
#' @param highlight_codes Vector of geographic identifiers (pha_code) to draw bold borders around.
#' @param label_data Data frame containing centroid coordinates (long, lat) and textual names for annotations.
#' @param show_legend Logical indicating whether to display the scale legend.
#' @param exclude_bbox Named numeric vector defining coordinates where main map labels should be suppressed (e.g., to avoid overlap with inset areas).
#'
#' @return A polished ggplot object.
plot_risk_factor_spatial <- function(data, 
                                     fill_var, 
                                     fill_scale_custom, 
                                     target_bbox = NULL, 
                                     title_inset = "", 
                                     highlight_codes = NULL,
                                     label_data = NULL,
                                     show_legend = FALSE,
                                     exclude_bbox = NULL) {
  
  # --------------------------------------------------------------------------
  # STEP 1: BASE CHOROPLETH LAYER
  # --------------------------------------------------------------------------
  # Initialize the map plot using sf geometry and dynamically map the fill variable.
  p <- ggplot(data) +
    geom_sf(aes(fill = .data[[fill_var]]), 
            color = "white",       # White borders between polygons for visual separation
            size = 0.1) +          # Thin line width for boundary lines
    fill_scale_custom +            # Apply predefined continuous or discrete scale palette
    theme_void()                   # Strip away default axes, grids, and background panels
  
  # Explicitly toggle the legend visibility based on user input
  if (!show_legend) {
    p <- p + theme(legend.position = "none")
  }
  
  # --------------------------------------------------------------------------
  # STEP 2: HIGHLIGHT TARGETED BOUNDARIES
  # --------------------------------------------------------------------------
  # Subset and overlay high-priority geographic areas with a pronounced black border
  if (!is.null(highlight_codes)) {
    p <- p + geom_sf(data = data %>% filter(pha_code %in% highlight_codes), 
                     fill = NA,            # Keep background transparent to preserve choropleth fill
                     color = "black",      # High-contrast border color
                     linewidth = 0.6)      # Enhanced thickness to emphasize clusters
  }
  
  # --------------------------------------------------------------------------
  # STEP 3: LABEL HANDLING AND VIEWPORT ZOOMING
  # --------------------------------------------------------------------------
  if (!is.null(target_bbox)) {
    
    # --- MODE A: INSET MAP MODE ---
    # Crop the bounding box coordinates to zoom strictly into a localized urban cluster.
    p <- p + coord_sf(xlim = target_bbox[c("xmin", "xmax")], 
                      ylim = target_bbox[c("ymin", "ymax")], 
                      expand = FALSE) # Prevent coordinate buffer padding around cropped view
    
    if (!is.null(label_data)) {
      # SPATIAL CROP: Retain only the text labels whose centroids fall INSIDE the inset window
      labels_in_view <- label_data %>%
        filter(long >= target_bbox["xmin"] & long <= target_bbox["xmax"] &
                 lat >= target_bbox["ymin"] & lat <= target_bbox["ymax"])
      
      # Render non-overlapping text callouts within the zoomed window area
      if (nrow(labels_in_view) > 0) {
        p <- p + ggrepel::geom_text_repel(
          data = labels_in_view, 
          aes(x = long, y = lat, 
              label = stringr::str_wrap(pha_name, width = 15)), # Wrap long names gracefully
          size = 3.2, 
          fontface = "bold", 
          lineheight = 0.85, 
          box.padding = 0.5,         # Padding around label text boxes
          point.padding = 0.3,       # Distance between pointer segment tip and target point
          min.segment.length = 0,    # Always draw leader lines, even for short distances
          segment.color = "grey30",  # Color for indicator lines
          bg.color = "white",        # White shadow text buffer behind font for legibility
          bg.r = 0.1                 # Radius of text shadow outline
        )
      }
    }
    
    # Apply styling modifications dedicated solely to the inset border decoration
    p <- p + labs(title = title_inset) + 
      theme(
        plot.title = element_text(
          size = 12, 
          face = "bold", 
          hjust = 0.5, 
          vjust = 1,
          margin = margin(t = 0, r = 0, b = 2, l = 0)),
        plot.margin = margin(t = 5, r = 5, b = 5, l = 5),
        panel.border = element_rect(color = "black", 
                                    fill = NA, 
                                    linewidth = 0.5)) # Draw crisp rectangle framing the inset
  } else {
    
    # --- MODE B: MAIN MAP MODE (target_bbox is NULL) ---
    if (!is.null(label_data)) {
      labels_main <- label_data
      
      # AUTO-FILTER: Exclude labels that lie inside a specified exclusion zone.
      # This effectively suppresses main map labels from printing directly underneath the inset map asset.
      if (!is.null(exclude_bbox)) {
        labels_main <- labels_main %>%
          filter(!(long >= exclude_bbox["xmin"] & long <= exclude_bbox["xmax"] &
                     lat >= exclude_bbox["ymin"] & lat <= exclude_bbox["ymax"]))
      }
      
      # Render text labels onto the regional state overview canvas
      if (nrow(labels_main) > 0) {
        p <- p + ggrepel::geom_text_repel(
          data = labels_main, 
          aes(x = long, y = lat, 
              label = stringr::str_wrap(pha_name, width = 15)),
          size = 3, 
          fontface = "bold", 
          lineheight = 0.85, 
          box.padding = 0.4, 
          point.padding = 0.2, 
          min.segment.length = 0, 
          segment.color = "grey30", 
          bg.color = "white", 
          bg.r = 0.1
        )
      }
    }
  }
  
  # Return final combined spatial map structure
  return(p)
}