# ============================================================================
# AUTOMATED UNIVERSAL FILE EXPORT SYSTEM
# ============================================================================

#' Automated Universal File Export Engine for Spatial Plots
#'
#' @param main_plot Primary choropleth ggplot object. Can be NULL.
#' @param inset_plot Optional zoomed metropolitan panel plot object. Can be NULL.
#' @param combined_plot Optional combined dashboard layout (e.g., cowplot/patchwork). Can be NULL.
#' @param state_name String abbreviation of the processed territory (e.g., "TAS", "NSW", "ACT").
#' @param type Distribution label tier used for directory naming, typically "Top 10" or "Bottom 10". Defaults to "Top 10".
#' @param var_name Character prefix used to identify the saved image files uniquely (e.g., "obese_asr", "hbp_smooth"). Defaults to "indicator_asr".
#' @param base_folder Primary root directory path naming the target master asset folder. Defaults to "Risk_Factor_Maps".
#'
#' @return Generates and writes high-resolution PNG assets directly into dynamically created subfolders.
save_risk_factor_map <- function(main_plot = NULL,      
                                 inset_plot = NULL,
                                 combined_plot = NULL,
                                 state_name,
                                 type = "Top 10", 
                                 var_name = "indicator_asr",
                                 base_folder = "Risk_Factor_Maps") {
  
  # --- STEP 1: DYNAMIC DIRECTORY PIPELINE CREATION ---
  # Construct organized subfolders (e.g., "Risk_Factor_Maps/ACT Top 10") to systematically store outputs.
  sub_folder_name <- paste(state_name, type)
  path_to_save <- file.path(base_folder, sub_folder_name)
  
  # Programmatically check and create the directory tree if it does not already exist
  if (!dir.exists(path_to_save)) {
    dir.create(path_to_save, recursive = TRUE)
  }
  
  # --- STEP 2: CONDITIONALLY EXPORT PRIMARY BASE PLOT ---
  # If the main regional choropleth plot object is provided, export it as a standalone image.
  if (!is.null(main_plot)) {                           
    file_main <- file.path(path_to_save, 
                           paste0(state_name, "_", var_name, "_01_Main.png"))
    
    # Save using production-ready widescreen dimension profiles (10x8 inches at 300 DPI)
    ggsave(file_main, 
           plot = main_plot, 
           width = 10, 
           height = 8, 
           dpi = 300, 
           bg = "white") # Force white background to prevent transparent grid artifact issues
  }
  
  # --- STEP 3: CONDITIONALLY EXPORT INSET TARGET PANEL ---
  # If a high-density metropolitan zoom inset plot is provided, write it out independently.
  if (!is.null(inset_plot)) {
    file_inset <- file.path(path_to_save, 
                            paste0(state_name, "_", var_name, "_02_Inset.png"))
    
    # Save using an optimized portrait panel profile (6x8 inches at 300 DPI)
    ggsave(file_inset, 
           plot = inset_plot, 
           width = 6, 
           height = 8, 
           dpi = 300, 
           bg = "white")
  }
  
  # --- STEP 4: CONDITIONALLY EXPORT COMPOSITE DASHBOARD LAYOUT ---
  # If a pre-merged side-by-side arrangement grid is provided, save it as the final master asset.
  if (!is.null(combined_plot)) {
    file_combined <- file.path(path_to_save, 
                               paste0(state_name, "_", var_name, "_03_Combined.png"))
    
    # Save using an ultra-wide layout profile (14x8 inches at 300 DPI) to gracefully host both viewports
    ggsave(file_combined, 
           plot = combined_plot, 
           width = 14, 
           height = 8, 
           dpi = 300, 
           bg = "white")
  }
}