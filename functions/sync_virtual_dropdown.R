# 1. Generic in-memory lookup filter (works for ANY module's columns)
# `filters` is a named list where names match column names in `df`
# `numeric_cols` tells it which columns (like SurveyID) should be matched as numeric
filter_lookup_df <- function(df, filters, exclude = "", numeric_cols = "SurveyID") {
  for (col_name in names(filters)) {
    if (col_name != exclude && isTruthy(filters[[col_name]]) && col_name %in% names(df)) {
      vals <- filters[[col_name]]
      if (col_name %in% numeric_cols) {
        vals <- as.numeric(vals)
      }
      df <- df[df[[col_name]] %in% vals, , drop = FALSE]
    }
  }
  df
}

sync_virtual_dropdown <- function(session, input, prev_choices, lookup_df, active_filters,
                                  input_id, col_name, default_choices,
                                  is_numeric_sort = FALSE, numeric_cols = "SurveyID") {
  
  other_active <- active_filters[names(active_filters) != col_name]
  
  # Restore defaults if no OTHER dropdowns have selections
  if (!any(vapply(other_active, isTruthy, logical(1)))) {
    new_choices <- as.character(default_choices)
  } else {
    sub_df <- filter_lookup_df(
      df           = lookup_df,
      filters      = active_filters,
      exclude      = col_name,
      numeric_cols = numeric_cols
    )
    pulled <- unique(sub_df[[col_name]])
    pulled <- pulled[!is.na(pulled)]
    
    if (is_numeric_sort) {
      new_choices <- as.character(sort(as.numeric(pulled)))
    } else {
      new_choices <- sort(as.character(pulled))
    }
  }
  
  current_sel <- as.character(input[[input_id]])
  valid_sel   <- intersect(current_sel, new_choices)
  
  choices_changed   <- !identical(prev_choices[[input_id]], new_choices)
  selection_invalid <- !identical(sort(current_sel), sort(valid_sel))
  
  if (choices_changed || selection_invalid) {
    prev_choices[[input_id]] <- new_choices
    freezeReactiveValue(input, input_id)
    updateVirtualSelect(
      session  = session,
      inputId  = input_id,
      choices  = new_choices,
      selected = if (length(valid_sel) > 0) valid_sel else character(0)
    )
  }
}