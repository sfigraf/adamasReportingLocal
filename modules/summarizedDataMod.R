summarizedData_UI <- function(id, initialValues) {
  ns <- NS(id)
  
  tagList(

    sidebarLayout(
      sidebarPanel(
        virtualSelectInput(ns("areaBioSearch"),
                           label = "Area Bio",
                           choices = initialValues$allBiosSummarizedData,
                           multiple = TRUE,
                           search = TRUE,          
                           autoSelectFirstOption = FALSE, 
                           #this ensures the dropdown is fully visible over the slider
                           dropboxWrapper = "body",
                           zIndex = 99999 
        ), 
        virtualSelectInput(ns("waterNameSearch"),
                           label = "Water Name",
                           choices = initialValues$allDistinctWatersSummarizedData,
                           multiple = TRUE,
                           search = TRUE,          
                           autoSelectFirstOption = FALSE, 
                           #this ensures the dropdown is fully visible over the slider
                           dropboxWrapper = "body", 
                           zIndex = 99999
        ), 
        sliderInput(ns("yearSlider"), "Date",
                    min = min(initialValues$allYearsSummarizedData, na.rm = TRUE),
                    max = max(initialValues$allYearsSummarizedData, na.rm = TRUE),  
                    value = c(min(initialValues$allYearsSummarizedData, na.rm = TRUE), max(initialValues$allYearsSummarizedData, na.rm = TRUE)),
                    step = 1, 
                    sep = ""
        ),
        actionButton(ns("queryButton"),
                     label = "Render Data", width = "100%", class = "btn-cpw-sidebar")

      ),

      mainPanel(
        uiOutput(ns("mainPanelUI"))
      )
    )
  )
}

filter_summary_lookup <- function(df, filters, exclude = "") {
  if (exclude != "AreaBio" && isTruthy(filters$AreaBio)) {
    df <- df[df$AreaBio %in% filters$AreaBio, , drop = FALSE]
  }
  if (exclude != "WaterName" && isTruthy(filters$WaterName)) {
    df <- df[df$WaterName %in% filters$WaterName, , drop = FALSE]
  }
  df
}

summarizedData_Server <- function(id, currentSummaryDataAsTable, initialValues) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      
      downloadButtonVisible <- reactiveVal(FALSE)
      summaryLookupDf <- initialValues$summaryLookupDf
      
      # Default full choice lists (use allBios if allBiosSummarizedData isn't separate in your UI)
      defaultSummaryBios   <- initialValues$allBiosSummarizedData %||% initialValues$allBios
      defaultSummaryWaters <- initialValues$allDistinctWatersSummarizedData
      
      # UI Components (Cross-Filtering / Cascading Logic) -----------------------
      
      output$mainPanelUI <- renderUI({
        input$queryButton
        
        if (input$queryButton == 0 || nrow(currentSummaryDataToDisplay()) == 0) {
          return(p("Please select a valid Area Bio, Water Name, or year range and click 'Render'.", 
                   style = "color: gray;"))
        }
        
        tagList(
          box(
            withSpinner(DTOutput(ns("currentSummariesData")))
          )
        )
      })
      
      # 1. Listen to both dropdowns with a light debounce
      activeSummaryFilters <- reactive({
        list(
          AreaBio   = input$areaBioSearch,
          WaterName = input$waterNameSearch
        )
      }) %>% debounce(150)
      
      # 2. Cache previous choices to prevent reactive ping-pong loops
      prevChoices <- reactiveValues(
        areaBioSearch   = as.character(defaultSummaryBios),
        waterNameSearch = as.character(defaultSummaryWaters)
      )
      

      # 3. Single observer updates both dropdowns AND the Year Slider together
      observeEvent(activeSummaryFilters(), {
        f <- activeSummaryFilters()
        sync_virtual_dropdown(session, input, prevChoices, summaryLookupDf, f, "areaBioSearch",   "AreaBio",   defaultSummaryBios)
        sync_virtual_dropdown(session, input, prevChoices, summaryLookupDf, f, "waterNameSearch", "WaterName", defaultSummaryWaters)
        
        # Update Year Slider using the same shared filter_lookup_df()
        if (any(vapply(f, isTruthy, logical(1)))) {
          subDf      <- filter_lookup_df(summaryLookupDf, f)
          validYears <- subDf$SampleYear[!is.na(subDf$SampleYear)]
        } else {
          validYears <- initialValues$allYearsSummarizedData
        }
        
        if (length(validYears) > 0) {
          minYr  <- min(validYears)
          maxYr  <- max(validYears)
          currYr <- isolate(input$yearSlider)
          valYr  <- if (isTruthy(currYr) && length(currYr) == 2) {
            c(max(minYr, currYr[1]), min(maxYr, currYr[2]))
          } else {
            c(minYr, maxYr)
          }
          if (valYr[1] > valYr[2]) valYr <- c(minYr, maxYr)
          
          updateSliderInput(session, "yearSlider", min = minYr, max = maxYr, value = valYr)
        }
      }, ignoreInit = TRUE)
      
      # Data Wrangling ----------------------------------------------------------
      
      currentSummaryDataToDisplay <- eventReactive(input$queryButton, ignoreNULL = TRUE, {
        req(isTruthy(input$yearSlider))
        
        yearMin    <- as.integer(input$yearSlider[1])
        yearMax    <- as.integer(input$yearSlider[2])
        waterNames <- input$waterNameSearch
        areaBios   <- input$areaBioSearch
        
        currentSummaryDataToFilter <- currentSummaryDataAsTable %>%
          filter(year(SampleDate) >= yearMin & year(SampleDate) <= yearMax)
        
        if (isTruthy(waterNames)) {
          currentSummaryDataToFilter <- currentSummaryDataToFilter %>%
            filter(WaterName %in% !!waterNames)
        }
        
        if (isTruthy(areaBios)) {
          currentSummaryDataToFilter <- currentSummaryDataToFilter %>%
            #!! bang bang operator tells it to evaluate this statement instead of looking for a column named areaBios; not sure if 100% needed but ok
            filter(AreaBio %in% !!areaBios)
        }
        
        finalFilteredData <- currentSummaryDataToFilter %>%
          collect() %>%
          #columns in this db are "blobs" type which are found in DBs I guess. this converts them to character type and allows DT to display them
          mutate(across(
            where(~inherits(., "blob")), 
            ~vapply(., function(x) paste(as.character(x), collapse = ""), character(1))
          ))
        
        return(finalFilteredData)
      })
      
      observeEvent(input$queryButton, {
        downloadButtonVisible(nrow(currentSummaryDataToDisplay()) > 0)
      })
      
      output$currentSummariesData <- renderDT(server = TRUE, {
        datatable(
          currentSummaryDataToDisplay(),
          rownames = FALSE,
          extensions = c('Buttons'),
          filter = 'top',
          options = list(
            pageLength = 10,
            info = TRUE,
            lengthMenu = list(c(10, 25, 50, 100, 200), c("10", "25", "50", "100", "200")),
            dom = 'lfrtip',
            language = list(emptyTable = "Enter inputs and press Render Table")
          )
        ) %>%
          formatStyle(
            columns = 'Comments',
            `white-space` = 'nowrap'
          )
      })
      
      return(
        list(
          "data"          = currentSummaryDataToDisplay, 
          "displayButton" = downloadButtonVisible
        )
      )
    }
  )
}