sampleFData_UI <- function(id, initialValues) {
  ns <- NS(id)
  
  tagList(
    sidebarLayout(
      sidebarPanel(
        
        virtualSelectInput(ns("areaBioSearch"),
                           label = "Area Bio",
                           choices = initialValues$allBios,
                           multiple = TRUE,
                           search = TRUE,          
                           autoSelectFirstOption = FALSE, 
                           #this ensures the dropdown is fully visible over the slider
                           dropboxWrapper = "body",
                           zIndex = 99999 
        ), 
        virtualSelectInput(ns("SpConBioSearch"),
                           label = "Sp Con Bio",
                           choices = initialValues$allSPBios,
                           multiple = TRUE,
                           search = TRUE,          
                           autoSelectFirstOption = FALSE, 
                           #this ensures the dropdown is fully visible over the slider
                           dropboxWrapper = "body",
                           zIndex = 99999
        ), 
        
        virtualSelectInput(ns("waterNameSearch"),
          label = "Water Name",
          choices = initialValues$allDistinctWaters,
          multiple = TRUE,
          search = TRUE,          
          autoSelectFirstOption = FALSE, 
          #this ensures the dropdown is fully visible over the slider
          dropboxWrapper = "body",
          zIndex = 99999
        ), 
        
        virtualSelectInput(ns("stationCodeSearch"),
                           label = "Station Code",
                           choices = sort(initialValues$allStationCodes),
                           multiple = TRUE,
                           search = TRUE,          
                           autoSelectFirstOption = FALSE, 
                           #this ensures the dropdown is fully visible over the slider
                           dropboxWrapper = "body",
                           zIndex = 99999
        ), 
        
        virtualSelectInput(ns("surveyIDSearch"),
                           label = "Survey ID",
                           choices = sort(initialValues$allSurveyIDs),
                           multiple = TRUE,
                           search = TRUE,          
                           autoSelectFirstOption = FALSE, 
                           #this ensures the dropdown is fully visible over the slider
                           dropboxWrapper = "body",
                           zIndex = 99999
        ), 
        
        uiOutput(ns("yearSliderUI")),
        
        checkboxInput(ns("lengthFilter"), "Display Length Filter"),
        uiOutput(ns("lengthFilterUI")), 
        
        actionButton(ns("queryButton"), 
                     label = "Render Data", width = "100%", class = "btn-cpw-sidebar"),
        br(),
        
        h6("Note: entries with NA values in any of the filter fields are excluded from the results", style='font-weight: normal; margin-top: 20px;')
        
      ),
      
      mainPanel(
        uiOutput(ns("mainPanelUI"))
      )
    )
  
  )
}

sampleFData_Server <- function(id, sampleFDataAsTable, initialValues, rsdLimits) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      
      filterLookupDf <- initialValues$lookupDf
      
      #used to keep track of if the data gets rendered in the mainpanel or not
      downloadButtonVisible <- reactiveVal(FALSE)
      
      ##helper function:
      filter_local_lookup <- function(df, filters, exclude = "") {
        if (exclude != "AreaBio" && isTruthy(filters$AreaBio)) {
          df <- df[df$AreaBio %in% filters$AreaBio, , drop = FALSE]
        }
        if (exclude != "SpConBio" && isTruthy(filters$SpConBio)) {
          df <- df[df$SpConBio %in% filters$SpConBio, , drop = FALSE]
        }
        if (exclude != "WaterName" && isTruthy(filters$WaterName)) {
          df <- df[df$WaterName %in% filters$WaterName, , drop = FALSE]
        }
        if (exclude != "StationCode" && isTruthy(filters$StationCode)) {
          df <- df[df$StationCode %in% filters$StationCode, , drop = FALSE]
        }
        if (exclude != "SurveyID" && isTruthy(filters$SurveyID)) {
          df <- df[df$SurveyID %in% as.numeric(filters$SurveyID), , drop = FALSE]
        }
        df
      }

# UI Components -----------------------------------------------------------
      
      # UI Components (Cross-Filtering / Cascading Logic) -----------------------
      
      # 1. Gather all 5 select inputs and debounce slightly (300ms) so clicking 
      #    multiple checkboxes in VirtualSelect doesn't fire 5 separate SQL queries
      activeSelectFilters <- reactive({
        list(
          AreaBio     = input$areaBioSearch,
          SpConBio    = input$SpConBioSearch,
          WaterName   = input$waterNameSearch,
          StationCode = input$stationCodeSearch,
          SurveyID    = input$surveyIDSearch
        )
      }) %>% debounce(300)
      
      hasAnySelection <- reactive({
        f <- activeSelectFilters()
        any(vapply(f, isTruthy, logical(1)))
      })
      
      # 2. Track previous choices in a reactiveValues cache so we ONLY call 
      #    updateVirtualSelect when choices or valid selections genuinely change.
      #    This completely prevents infinite reactive loops!
      prevChoices <- reactiveValues(
        areaBioSearch     = as.character(initialValues$allBios),
        SpConBioSearch    = as.character(initialValues$allSPBios),
        waterNameSearch   = as.character(initialValues$allDistinctWaters),
        stationCodeSearch = as.character(sort(initialValues$allStationCodes)),
        surveyIDSearch    = as.character(sort(initialValues$allSurveyIDs))
      )
      
      # Helper to update a single virtualSelectInput safely without loops
      # Inside syncDropdown():
      syncDropdown <- function(inputId, colName, excludeName, defaultChoices, isNumericSort = FALSE) {
        f <- activeSelectFilters()
        otherActive <- f[names(f) != excludeName]
        
        if (!any(vapply(otherActive, isTruthy, logical(1)))) {
          newChoices <- as.character(defaultChoices)
        } else {
          subDf  <- filter_local_lookup(filterLookupDf, f, exclude = excludeName)
          pulled <- unique(subDf[[colName]])
          pulled <- pulled[!is.na(pulled)]
          
          if (isNumericSort) {
            newChoices <- as.character(sort(as.numeric(pulled)))
          } else {
            newChoices <- sort(as.character(pulled))
          }
        }
        
        currentSel <- as.character(input[[inputId]])
        validSel   <- intersect(currentSel, newChoices)
        
        choicesChanged   <- !identical(prevChoices[[inputId]], newChoices)
        selectionInvalid <- !identical(sort(currentSel), sort(validSel))
        
        if (choicesChanged || selectionInvalid) {
          prevChoices[[inputId]] <- newChoices
          freezeReactiveValue(input, inputId)
          updateVirtualSelect(
            session  = session,
            inputId  = inputId,
            choices  = newChoices,
            selected = if (length(validSel) > 0) validSel else character(0)
          )
        }
      }
      
      # Note: pass column names as strings now ("AreaBio" instead of AreaBio):
      observeEvent(activeSelectFilters(), {
        syncDropdown("areaBioSearch",     "AreaBio",     "AreaBio",     initialValues$allBios)
        syncDropdown("SpConBioSearch",    "SpConBio",    "SpConBio",    initialValues$allSPBios)
        syncDropdown("waterNameSearch",   "WaterName",   "WaterName",   initialValues$allDistinctWaters)
        syncDropdown("stationCodeSearch", "StationCode", "StationCode", sort(initialValues$allStationCodes))
        syncDropdown("surveyIDSearch",    "SurveyID",    "SurveyID",    sort(initialValues$allSurveyIDs), isNumericSort = TRUE)
      }, ignoreInit = TRUE)
      
      
      output$yearSliderUI <- renderUI({
        req(hasAnySelection())
        subDf <- filter_local_lookup(filterLookupDf, activeSelectFilters(), exclude = "")
        allyears <- unique(subDf$SampleYear)
        allyears <- allyears[!is.na(allyears)]
        req(length(allyears) > 0)
        
        minYr <- min(allyears)
        maxYr <- max(allyears)
        
        currYr <- isolate(input$yearSlider)
        valYr <- if (isTruthy(currYr) && length(currYr) == 2) {
          c(max(minYr, currYr[1]), min(maxYr, currYr[2]))
        } else {
          c(minYr, maxYr)
        }
        if (valYr[1] > valYr[2]) valYr <- c(minYr, maxYr)
        
        sliderInput(ns("yearSlider"), "Date",
                    min = minYr, max = maxYr, value = valYr, step = 1, sep = "")
      })
      
      output$lengthFilterUI <- renderUI({
        req(input$lengthFilter)
        
        if (hasAnySelection()) {
          req(all(is.numeric(input$yearSlider)))
          yearMin <- as.integer(input$yearSlider[1])
          yearMax <- as.integer(input$yearSlider[2])
          
          subDf <- filter_local_lookup(filterLookupDf, activeSelectFilters(), exclude = "")
          subDf <- subDf[!is.na(subDf$SampleYear) & subDf$SampleYear >= yearMin & subDf$SampleYear <= yearMax, , drop = FALSE]
          
          minLen <- suppressWarnings(min(subDf$min_len, na.rm = TRUE))
          maxLen <- suppressWarnings(max(subDf$max_len, na.rm = TRUE))
        } else {
          minLen <- min(initialValues$allLengths, na.rm = TRUE)
          maxLen <- max(initialValues$allLengths, na.rm = TRUE)
        }
        
        validate(
          need(is.finite(minLen) && is.finite(maxLen), 
               "No non-NA fish lengths available for the selected filters/years.")
        )
        
        tagList(
          h6("Note: adding this filter automatically removes observations of fish with NA length"),
          sliderInput(ns("lengthSlider"), "Length (mm)",
                      min = minLen, max = maxLen, value = c(minLen, maxLen), step = 1)
        )
      })
      
      ####render mainpanel UI when the query button is clicked
      #if the inputs aren't valid then send a message
      #otherwise, render datatable and save button
      # INPUTS NEED TO BE WRAPPED IN isolate() or else it will alwys render when an input is called
      
      output$mainPanelUI <- renderUI({
        
        
        #only run this block when this button is clicked
        input$queryButton
        #do NOT re-run this block just becuase the values changed; wait for input$queryButton
        
        anyFilterSelected <- isolate(
          isTruthy(input$areaBioSearch) ||
            isTruthy(input$SpConBioSearch) ||
            isTruthy(input$waterNameSearch) ||
            isTruthy(input$stationCodeSearch) ||
            isTruthy(input$surveyIDSearch)
        )
        
        if (!anyFilterSelected) {
          return(p("Please select at least one Area Bio, Sp Con Bio, Water Name, Station Code, or Survey ID before rendering.", 
                   style = "color: gray;"))
        }
        # waterNameInputCheck <- isolate(isTruthy(input$waterNameSearch))
        # stationCodeInputCheck <- isolate(isTruthy(input$stationCodeSearch))
        # surveyIDInputCheck <- isolate(isTruthy(input$surveyIDSearch))
        lengthInputCheck <- isolate(all(is.numeric(input$lengthSlider)))
        
        #tracks which tab within each tabset is selected and ui renders to that tab after new data render
        currentSampleFTabsTabset <- isolate(input$sampleFTabsTabset) %||% "tablesTab"
        currentSampleFTableTabsTab <- isolate(input$sampleFTableTabsTabset) %||% "rawDataTab"
        currentSampleFGraphsTab <- isolate(input$sampleFGraphsTabset) %||% "lengthWeightsGraphsTab"

        #if button hasn't been clicked at all yet, return this message
        if (input$queryButton == 0) {
          
          return(p("Please select a Area Bio, Species Con Bio, Water Name, or Station Code and click 'Render'.", 
                   style = "color: gray;"))
        }
        #check if waterNames or Station Code or survey ID inputs are valid, and return a message if not
        # if (!(waterNameInputCheck || stationCodeInputCheck || surveyIDInputCheck)) {
        #   
        #   return(p("Please select a Water Name, Station Code, or Survey ID before rendering.", 
        #            style = "color: gray;"))
        # }
        #pretty much every time an input is called explicitly it should be wrapped in isolate() within this block to prevent UI render before input$querybutton is clicked
        if (isolate(input$lengthFilter) & !(lengthInputCheck)) {
          
          return(p("No data collected for selected year(s) or only NA lengths detected at this water. Please turn off length filter before rendering this data.",
                   style = "color: gray;"))
        }
        
        
        
        #if we make it this far, it's because all the previous conditions are met and we can successfully render the UI
        tagList(
          tabsetPanel(id = ns("sampleFTabsTabset"),
                      selected = currentSampleFTabsTabset,
            tabPanel("Tables", value = "tablesTab",
                     tabsetPanel(id = ns("sampleFTableTabsTabset"),
                                 selected = currentSampleFTableTabsTab,
                       tabPanel("Raw Data", value = "rawDataTab", 
                                wellPanel(
                                  withSpinner(DTOutput(ns("sampleFData")))
                                )
                       ), 
                       tabPanel("Combined Summaries", value = "combinedSummariesTab", 
                                wellPanel(
                                  fluidRow(
                                    column(12, 
                                           pickerInput(ns("combinedSummariesGroupingOptions"), "Group By",
                                                       #should be the same options as what we have in render report
                                                       choices = c("Species" = "CommonName", "Water Name" = "WaterName",
                                                                   "Station Code" = "StationCode", "Survey ID" = "SurveyID", "Year" = "Year"),
                                                       multiple = TRUE, 
                                                       selected = "CommonName"
                                                       #values except Year need to match column names 
                                                       #year column is made in the markdwon before grouping
                                                       
                                                       )
                                           
                                           )
                                  ),
                                #br(),
                                h3(paste0("Mean, Min, Max Length and Weight")), #by ", isolate(input$combinedSummariesGroupingOptions))),
                                  withSpinner(DTOutput(ns("sampleFSummarizedMeanTable"))),
                                h3(paste0("Proportional Stocking Density and Catch/Unit Effort")),# by ", isolate(input$combinedSummariesGroupingOptions))),
                                br(),
                                  withSpinner(DTOutput(ns("sampleFSummarizedStockDensity"))),
                                h3(paste0("Relative Abundance and Catch Per Unit Effort")), #by ", isolate(input$combinedSummariesGroupingOptions))),
                                  withSpinner(DTOutput(ns("sampleFSummarizedCPUE")))
                                )
                                
                                
                       )
                     )
                     
            ), 
            tabPanel("Graphs", value = "sampleFGraphsTab", 
                     tabsetPanel(id = ns("sampleFGraphsTabset"), 
                                 selected = currentSampleFGraphsTab,
                       tabPanel("Length/Weights", value = "lengthWeightsGraphsTab", 
                                wellPanel(
                                  lengthWeightInputs_UI(ns("lengthWeightInputsMod")),
                                  withSpinner(plotlyOutput(ns("lengthWeightsGraph")))
                                )
                                
                       ), 
                       tabPanel("Length Frequencies", value = "lengthFreqsGraphsTab", 
                                wellPanel(
                                  lengthFrequencyInputs_UI(ns("lengthFrequencyInputsMod")),
                                  withSpinner(plotlyOutput(ns("lengthFrequenciesGraph")))
                                )
                                
                       ), 
                       tabPanel("Relative Weight", value = "relWeightsGraphsTab", 
                                wellPanel(
                                  relWeightInputs_UI(ns("relWeightInputsMod")),
                                  withSpinner(plotlyOutput(ns("relativeWeightGraph")))
                                )
                                
                       )
                     )
            )
          )
        )
      })
      
      # module reactive inputs return
      lengthWeightsInputs <- lengthWeightInputs_Server("lengthWeightInputsMod")
      lengthFrequencyInputs <- lengthFrequencyInputs_Server("lengthFrequencyInputsMod")
      relWeightsInputs <- relWeightInputs_Server("relWeightInputsMod")


# data wrangling ----------------------------------------------------------
      
      sampleFDataList <- eventReactive(input$queryButton, {
        # 1. Always reset download button visibility FIRST
        downloadButtonVisible(FALSE)
        
        # 2. Check all 5 filters (replaces the old 3-filter check completely)
        if (!isTruthy(input$areaBioSearch) &&
            !isTruthy(input$SpConBioSearch) &&
            !isTruthy(input$waterNameSearch) &&
            !isTruthy(input$stationCodeSearch) &&
            !isTruthy(input$surveyIDSearch)) {
          return(NULL)
        }
        
        # 3. Wait for yearSlider to exist before indexing input$yearSlider[1]
        req(isTruthy(input$yearSlider))
        
        # 4. Data will render—enable download button
        downloadButtonVisible(TRUE)
        
        yearMin <- as.integer(input$yearSlider[1])
        yearMax <- as.integer(input$yearSlider[2])
        waterNames <- input$waterNameSearch
        stationCodes <- input$stationCodeSearch
        surveyIDs <- as.numeric(input$surveyIDSearch) # VirtualSelect returns character strings!
        areaBios <- input$areaBioSearch
        spConBios <- input$SpConBioSearch
        
        # Keep querying sampleFDataAsTable (the full fish-level SQL table)
        samplFDataFiltered <- sampleFDataAsTable %>%
          filter(year(SampleDate) >= yearMin & year(SampleDate) <= yearMax)
        
        if (isTruthy(waterNames)) {
          samplFDataFiltered <- samplFDataFiltered %>%
            filter(WaterName %in% !!waterNames) 
        }
        
        if (isTruthy(stationCodes)) {
          samplFDataFiltered <- samplFDataFiltered %>%
            filter(StationCode %in% !!stationCodes) 
        }
        
        if (isTruthy(surveyIDs)) {
          samplFDataFiltered <- samplFDataFiltered %>%
            filter(SurveyID %in% !!surveyIDs) 
        }
        
        if (isTruthy(areaBios)) {
          samplFDataFiltered <- samplFDataFiltered %>%
            filter(AreaBio %in% !!areaBios)
        }
        
        if (isTruthy(spConBios)) {
          samplFDataFiltered <- samplFDataFiltered %>%
            filter(SpConBio %in% !!spConBios)
        } 
        
        # Only extract lengthMin/lengthMax inside this block so it doesn't fail when lengthSlider is NULL
        if (isTRUE(input$lengthFilter) && all(is.numeric(input$lengthSlider))) {
          lengthMin <- as.integer(input$lengthSlider[1])
          lengthMax <- as.integer(input$lengthSlider[2])
          samplFDataFiltered <- samplFDataFiltered %>%
            filter(Length_mm >= lengthMin & Length_mm <= lengthMax)
        } 
        
        finalFilteredData <- samplFDataFiltered %>%
          collect()
        
        # Optional safety: hide download button if the SQL query returned 0 rows
        if (nrow(finalFilteredData) == 0) {
          downloadButtonVisible(FALSE)
        }
        
        list("sampleFRawDataToDisplay" = finalFilteredData)
      })
      
      ##get just tables from group buttons
      sampleFCombinedSummarizedData <- eventReactive(list(input$combinedSummariesGroupingOptions, input$queryButton) , {
        req(isTruthy(sampleFDataList()))
        sampleFCombinedSummarizedData <- getCombinedSummariesTables(input$combinedSummariesGroupingOptions, data = sampleFDataList()$sampleFRawDataToDisplay) #%>%
        return(sampleFCombinedSummarizedData)
        
      })

# Output display ----------------------------------------------------------
      
      output$sampleFData <- renderDT({
        
        req(sampleFDataList()$sampleFRawDataToDisplay)
        
        datatable(sampleFDataList()$sampleFRawDataToDisplay,
                  rownames = FALSE,
                  extensions = c('Buttons'),
                  #for slider filter instead of text input
                  filter = 'top',
                  options = list(
                    pageLength = 10, info = TRUE, lengthMenu = list(c(10,25, 50, 100, 200), c("10", "25", "50","100","200")),
                    dom = 'lfrtip', #had to add 'lowercase L' letter to display the page length again #errorin list: arg 5 is empty because I had a comma after the dom argument so it thought there was gonna be another argument input
                    language = list(emptyTable = "Enter inputs and press Render Table")
                    #buttons = c('csv', 'excel')
                  )
        )
       
      }, server = TRUE)
      
      output$sampleFSummarizedMeanTable <- renderDT({
        
        req(sampleFCombinedSummarizedData()$meanMinMaxLengthWeightsTable)
        sampleFCombinedSummarizedData()$meanMinMaxLengthWeightsTable
        
      }, server = TRUE)
      
      output$sampleFSummarizedStockDensity <- renderDT({
        
        req(sampleFCombinedSummarizedData()$proportionalstockdensityTable)
        sampleFCombinedSummarizedData()$proportionalstockdensityTable
        
      }, server = TRUE)
      
      output$sampleFSummarizedCPUE <- renderDT({
        
        req(sampleFCombinedSummarizedData()$relAbundanceCPUETable)
        sampleFCombinedSummarizedData()$relAbundanceCPUETable
        
      }, server = TRUE)
      
      output$lengthWeightsGraph <- renderPlotly({
        getLengthWeightGraph(data = sampleFDataList()$sampleFRawDataToDisplay, lengthOptions = lengthWeightsInputs$lengthWeight_LengthOptions(),
                             weightOptions = lengthWeightsInputs$lengthWeight_WeightOptions())
      })
      
      output$lengthFrequenciesGraph <- renderPlotly({

        getLengthFrequenciesGraph(data = sampleFDataList()$sampleFRawDataToDisplay, 
                                  lengthOptions = lengthFrequencyInputs$lengthFrequency_LengthOptions(),
                                  binwidth = lengthFrequencyInputs$lengthFrequencyBinwidthOptions(), 
                                  rsdLimits = rsdLimits)
      })
      
      output$relativeWeightGraph <- renderPlotly({
        
        getRelativeWeightGraph(data = sampleFDataList()$sampleFRawDataToDisplay, 
                                  lengthOptions = relWeightsInputs$relativeWeight_LengthOptions()
                                  )
      })
      
      #returning filtered data and indicator of whether data was rendered in mainpanel or not; used for displaying data export options
      return(
        list(
          "data" = reactive({sampleFDataList()$sampleFRawDataToDisplay}), 
          "displayButton"= downloadButtonVisible
        )
      )
      
    }
  )
}