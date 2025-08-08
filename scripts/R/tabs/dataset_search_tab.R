
#### Outputs ####
output$tab_ui_dataset_search <- renderUI({
  list(
    bs4Card(
      title = "Dataset table",
      width = 12,
      closable = F,
      DT::dataTableOutput(outputId="dt_allDatasets")
    )
  )
})

output$dt_allDatasets <- DT::renderDataTable(
  DT::datatable(
    hydra_df$GEO_tbl %>% 
      ###########
      # REMOVED #
      ###########
      #dplyr::select(gse, organism, submission_date, platform, type, title, Disease, CellType, Tissue, n),
      dplyr::select(gse, organism, submission_date, platform, title, Disease_preferred, CellType_preferred,CellType_parent, Tissue_preferred, Tissue_parent, n) %>%
      mutate(
        gse = sapply(gse, function(x) paste0('<a href="https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=', x, '">', x, '</a>')),
        submission_date = as.Date(submission_date),
#        organism = as.factor(organism),
        platform = as.factor(platform)
      ) %>% 
      dplyr::rename(
        Disease = Disease_preferred,
        `Cell Type` = CellType_preferred,
        `Cell Type Harmonized` = CellType_parent,
        Tissue = Tissue_preferred,
        `Tissue Harmonized` = Tissue_parent,
        `Submission Date` = submission_date,
        Organism = organism,
        Platform = platform,
        AccessionID = gse,
        Title = title,
        `Sample Size` = n
      ),
    selection = 'single',
    style = "bootstrap4",
    rownames = F,
    filter = "top",
    escape = F,
    options = list(
      columnDefs = list(list(
        paging = TRUE,
        searching = TRUE,
        autoWidth = TRUE,
        ordering = TRUE,
        
        targets = "_all",
        render = JS(
          "function(data, type, row, meta) {",
          "return type === 'display' && data != null && data.length > 100 ?",
          "'<span title=\"' + data + '\">' + data.substr(0, 100) + '...</span>' : data;",
          "}")
      )),
      lengthChange = F,
      pageLength = 10,
      order = list(
        list(2, "desc")
      )
    )
  )
)


#### Observes ####
observeEvent(input$button_toggleAllColumns, {
  if (sessionData$b_showingAllColumns)
  {
    DT::hideCols(
      proxy = DT::dataTableProxy(outputId = "dt_allDatasets"),
      hide = which(!colnames(metadataTable) %in% mainColumns) - 1
    )
    
    sessionData$b_showingAllColumns <- F
    
    updateActionButton(
      session = session,
      inputId = "button_toggleAllColumns",
      label = "Show All Columns"
    )
  } else {
    DT::showCols(
      proxy = DT::dataTableProxy(outputId = "dt_allDatasets"),
      show = which(!colnames(metadataTable) %in% mainColumns) - 1
    )
    
    sessionData$b_showingAllColumns <- T
    
    updateActionButton(
      session = session,
      inputId = "button_toggleAllColumns",
      label = "Show Only Main Columns"
    )
  }
})


observeEvent(input$dt_allDatasets_rows_selected, {
  updateSearchInput(session,
                    inputId = "selectedStudy",
                    label = "Search for study:",
                    value = hydra_df$GEO_tbl$gse[input$dt_allDatasets_rows_selected],
                    trigger=input$dt_allDatasets_rows_selected
  )
#  updatebs4TabItems(
#    session,
#    inputId = "dashboard_sidebar",
#    selected = 4
#  )

}, ignoreInit = TRUE)  

