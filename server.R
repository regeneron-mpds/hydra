
#### Define necessary objects. ####  
# App configuration.

#### Define server logic. #### 
shinyServer(function(input, output, session)
{
  #### Load additional environment libraries, objects, and functions. ####
  source(file = "scripts/R/initialize_workspace.R", local = TRUE)
  

  #### Tabs
  source(file = "scripts/R/tabs/dataset_search_tab.R", local = T)
  source(file = "scripts/R/tabs/dataset_examine_tab.R", local = T)
  source(file = "scripts/R/tabs/disease_summary_tab.R", local = T)
  
  #### Create reactive values. ####
  sessionData <- reactiveValues(
    b_showingAllColumns = F
  )

  output$text_navbar_title <- renderText({
    sprintf("%s Studies (as of %s)", prettyNum(length(unique(hydra_df$GEO_tbl$gse)), big.mark=","), lastModifiedDate)
  })
  
})