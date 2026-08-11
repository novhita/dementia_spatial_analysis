# ============================================================================
# UNIVERSAL RANKING & FORMATTING FUNCTIONS
# ============================================================================

#' Extract and Format Top or Bottom Geographic Areas for Any Health Indicator
#'
#' @param data An sf spatial data frame or regular data frame containing geographic and health metrics.
#' @param type Character string, either "top" (highest rates) or "bottom" (lowest rates). Defaults to "top".
#' @param state_filter Character string specifying a specific state (e.g., "ACT", "NSW") to filter the data. Defaults to NULL (national).
#' @param rate_var Character string specifying the dynamic column name of the target health metric/risk factor.
#' @param n_rows Integer specifying the maximum number of rows to return in the final slice. Defaults to 10.
#'
#' @return A stripped data frame (geometry removed) containing the ranked geographic subset and socioeconomic covariates.
risk_factors_rank <- function(data, 
                              type = "top", 
                              state_filter = NULL, 
                              rate_var, 
                              n_rows = 10) {
  
  # --- STEP 1: DROP SPATIAL GEOMETRY & FILTER MISSING RECORDS ---
  # Drop geometry early to boost processing speed since sf data frames slow down tabular operations.
  # Remove rows where the specific risk factor metric contains NA values.
  processed_data <- data %>%
    st_drop_geometry() %>%
    filter(!is.na(.data[[rate_var]]))
  
  # Apply optional geographic filtering if a specific state sub-analysis is requested
  if (!is.null(state_filter)) {
    processed_data <- processed_data %>% filter(state == state_filter)
  }
  
  # --- STEP 2: DYNAMIC SORTING BASED ON ANALYSIS TYPE ---
  if (type == "top") {
    # Sort in descending order to identify areas with the highest disease/risk burden
    processed_data <- processed_data %>% arrange(desc(.data[[rate_var]]))
  } else {
    # For bottom rankings, exclude uncalculable/suppressed areas (rate == 0) to avoid false zeros,
    # then sort in ascending order to isolate areas with the lowest disease/risk burden.
    processed_data <- processed_data %>% 
      filter(.data[[rate_var]] > 0) %>% 
      arrange(.data[[rate_var]]) 
  }
  
  # --- STEP 3: COVARIATE SELECTION AND TOP ROW SLICING ---
  # Select essential spatial codes, names, targeted metric, and socioeconomic indices (SEIFA/Remoteness)
  final_table <- processed_data %>%
    select(pha_code, 
           pha_name, 
           !!sym(rate_var), # Evaluate the string variable dynamically to map the column name
           irsd_score, 
           pha_decile, 
           irsd_quintile, 
           ra_name, 
           tot_pop, 
           state) %>%
    slice_head(n = n_rows) # Safely extract the top n matching rows
  
  return(final_table)
}


#' Render a Polished, Publication-Ready kable Table for Health Risk Factor Rankings
#'
#' @param table_data A processed data frame generated from the `risk_factors_rank` engine.
#' @param caption_text Character string defining the title/caption displayed above the rendered table.
#' @param metric_label Character string specifying the descriptive header for the target health variable column. Defaults to "ASR / %".
#'
#' @return A formatted kable markdown or HTML table object ready for RMarkdown/Quarto output.
risk_factors_rank_table <- function(table_data, 
                                    caption_text, 
                                    metric_label = "ASR / %") {
  
  # --- STEP 1: DYNAMIC COLUMN ALIGNMENT ---
  # Dynamically determine total columns to prevent errors if covariates are appended or removed.
  n_cols <- ncol(table_data)
  
  # Set alignment: center ("c") for identifiers/numbers, left ("l") for descriptive names
  col_align <- c("c", "l", 
                 rep("c", n_cols - 2))
  
  # --- STEP 2: GENERATE REUSABLE KABLE LAYOUT ---
  # Render the clean markdown table with structured epidemiological headers
  kable(table_data, 
        caption = caption_text,
        col.names = c("PHA Code", "PHA Name", metric_label, "IRSD Score", 
                      "IRSD Decile", "IRSD Quintile", "Remoteness", 
                      "Total Population", "State"),
        digits = 2,          # Enforce uniform rounding to 2 decimal places for clinical presentation
        align = col_align)
}