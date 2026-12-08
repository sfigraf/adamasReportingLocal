# 1. Generic in-memory lookup filter (works for ANY module's columns)
# `filters` is a named list where names match column names in `df`
# `numeric_cols` tells it which columns (like SurveyID) should be matched as numeric
# takes my cached sukmmary table (df), created in app.r on initalization) and narrows it down using the active selctions 
# in "filters" (like survey id, bio, water name, etc) while optionally skipping one column
# this function can work across any module since filters are a named list regardless if 2 filters or 10
#df <- filterLookupDf
filter_lookup_df <- function(df, filters, exclude = "", numeric_cols = "SurveyID") {
  #loops through every filter name in the filters list (eg "areaBio", "waterName", "surveyID")
  for (col_name in names(filters)) {
    #if we are including the selected column/filter and makes sure the user selected something (isTruthy()) and the column/filter exists in the df
    #exclude step is important because for the cascading filtrers, excluding its own filter name so that the user can still pick additional options for that filter
    if (col_name != exclude && isTruthy(filters[[col_name]]) && col_name %in% names(df)) {
      #grabs selected values and puts in list
      vals <- filters[[col_name]]
      #converts to numeric if the column is listed in numeric_cols, necessary because virtualSelectINput always sends selections back to R as character
      if (col_name %in% numeric_cols) {
        vals <- as.numeric(vals)
      }
      #subsets the column in the df, drop - false ensures result stays df even if 1 row or column remains 
      #faster than dplyr::filter()
      df <- df[df[[col_name]] %in% vals, , drop = FALSE]
    }
  }
  #returns the filtered data frame and closes the loop
  df
}
#this function updates a sinlge virtualSelectInput while preserving valid selections and preventing inifinite reaction loops
#arguments: shiny state args (first 5) and specific dropdwon config
####SHINY STATE ARGS
#session = The module's Shiny session object, provided by moduleServer(id, function(input, output, session) { ... })
#Why it's needed: updateVirtualSelect() needs session to know which browser tab and which module namespace (e.g., "sampleF-waterNameSearch") to send the JavaScript update message to.
# session = session
# input = The module's reactive input object from moduleServer(...)
# The helper uses input[[input_id]] to check what the user currently has selected, and passes input to freezeReactiveValue(input, input_id) to pause downstream sliders until the update finishes
#will alwasy be input = input
#prev_choices = a reactiveValues() object created inside moduke that remebers the last choice sent to each dropdown
# prevents infinite reaction loops. before calling updateVirtualSelect(), the function compares new_choices against prev_choices[[input_id]] and if they match it skips sending a duplicate update to the browser
# ex: defined one in module as prevChoices
#lookup_df: pre chaced in-memory data.frame containting all valid combinations of filter columns (created in app startup)
#ex: initialValues$lookupDf
#active fitlers: current snapshot of debounced reactive({list()}) containting every dropdwon's current selection, keyed by exact column name
#tells filter_lookup_df() what the user has selected across all other dropdowns right now

#### DROPDWON SPECIFIC SETTINGS (changes per dropdown)
# input_id: single string matches ID that I gave virtualSelectInput(ns("...")) in my UI.
#identifiews which html input widget to read input[[input_id]] and update updateVirtualSelect(inputId = input_id)
#example: input_id = "waterNameSearch" or input_id = "surveyIDSearch"
# col_name: single string matching exact column name in lookup_df that correspons to input_id
#tells the funciton which column to pull uniqwue values from (sub_df[[col_name]]) and which filter to exclude (exlucde = col_name) so the dropdown doesn't filter itslef out
# examples: col_name = "WaterName"   # matches input_id = "waterNameSearch"
#           col_name = "SpConBio"    # matches input_id = "SpConBioSearch"
#default_choices: unfiltered vector of choices used when no other dropdowns have active selections
#when cleared, snaps back to all default options 
#example: default_choices = initialValues$allDistinctWaters
# is_numeric_sort: defaults false, true false flag controlling how dropdowns choices are sorted before display
#needed because virtualSelectINput choices are converterd to character strings, tyopically putting "100" before "20"
# numeric cols: character vector of column names in lookup_df that are stored as number rather than text
#HTML dropdowns always return selections to R as character strings (e.g., "104"). When filter_lookup_df() filters a numeric column in lookup_df, it converts those character strings back with as.numeric() so %in% matching behaves cleanly and predictably.
# example: # If a future module also has a numeric WaterCode or Year dropdown:
#   numeric_cols = c("SurveyID", "WaterCode", "SampleYear")
sync_virtual_dropdown <- function(session, input, prev_choices, lookup_df, active_filters,
                                  input_id, col_name, default_choices,
                                  is_numeric_sort = FALSE, numeric_cols = "SurveyID") {
  #creates subset of active_filters containing every filter except the dropdown being updated
  # whether the dropdown should show its full default list or a narrowed lsit depends on if the other filters are active
  
  other_active <- active_filters[names(active_filters) != col_name]
  
  # Restore defaults if no OTHER dropdowns have selections
  #checks if none of the dropdowns have a selction !any()
  #if none are active, resets new_choices to pre computed default_choices
  #avoids scaning or sorting lookup_df, faster
  if (!any(vapply(other_active, isTruthy, logical(1)))) {
    new_choices <- as.character(default_choices)
  } else {
    #otherwise, filters lookup_df by all other active dropdowns, extracts uniqe values for col_name, strips out any NAs
    #therefore finds every valid choice for thie dropdown that exists in the data alongside the user's other active slections
    sub_df <- filter_lookup_df(
      df           = lookup_df,
      filters      = active_filters,
      exclude      = col_name,
      numeric_cols = numeric_cols
    )
    pulled <- unique(sub_df[[col_name]])
    pulled <- pulled[!is.na(pulled)]
    #sorts valid options numerically or alphabetically based on if is_numeric_sort = T or F
    if (is_numeric_sort) {
      new_choices <- as.character(sort(as.numeric(pulled)))
    } else {
      new_choices <- sort(as.character(pulled))
    }
  }
  #reads what the user currently has selected in this dropdown (current_sel)
  current_sel <- as.character(input[[input_id]])
  #keeps only the items that exist inside new_choices
  #If a user selected two waters ("Lake A", "Lake B") and then selected an Area Bio who only manages "Lake A", "Lake A" stays selected while "Lake B" is automatically unchecked because it's no longer valid.
  valid_sel   <- intersect(current_sel, new_choices)
  
  #2 flag checks: is the new dropdown list different from what is currently rendered in the browser?
  #these are the loop breaking. updating a virtualSelectINput sends a message to the browser, which then triggers an input event back to R. without this check, updating 5 dropdowns would cause them to re-trigger endlessly
  choices_changed   <- !identical(prev_choices[[input_id]], new_choices)
  #Did any currently selected item become invalid?
  selection_invalid <- !identical(sort(current_sel), sort(valid_sel))
  #if the choices or selections actually changed....
  if (choices_changed || selection_invalid) {
    #updates prev_choices cache with new choices
    prev_choices[[input_id]] <- new_choices
    #calls freezeReractiveValues so downstream sliders/outputs pause until the browser finishes applying the update
    freezeReactiveValue(input, input_id)
    #sends new choices and preserved selections to the browser 
    # prevents wasted browser redraws and eliminates flickerinng on sliders while dropdowns settle
    updateVirtualSelect(
      session  = session,
      inputId  = input_id,
      choices  = new_choices,
      selected = if (length(valid_sel) > 0) valid_sel else character(0)
    )
  }
}