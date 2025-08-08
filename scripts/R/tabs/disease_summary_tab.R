output$tab_ui_disease_examine <- renderUI({
  list(
    fluidRow(
      selectInput(
        inputId = "selectedDiseaseAncestor",
        label = "Select disease type:",
        choices = hydra_df$whitelist$ancestor_GEO,
        selected = hydra_df$whitelist$ancestor_GEO[1],
        multiple = TRUE
      ),
      selectInput(
        inputId = "selectedDisease",
        label = "Select disease:",
        choices = (
          hydra_df$whitelist$table$disease %>%
            pull(parent)  %>%
            sort()
        ),
        selected = hydra_df$disease_ancestor_whitelist[1],
        multiple = TRUE
      ),
      actionButton("button", "GO")
    ),
    fluidRow(
      column(
        width = 4,
        bs4InfoBox(
          title =  textOutput(outputId = "selectedDiseaseAncestorTitle"),
          value =  textOutput(outputId = "selectedDiseaseAncestorCount"),
          icon = icon("dna"),
          iconElevation = 2,
          width = 12,
          elevation = 1
      )),
      column(
        width = 4,
        bs4InfoBox(
          title =  textOutput(outputId = "selectedDiseaseTitle"),
          value =  textOutput(outputId = "selectedDiseaseCount"),
          icon = icon("dna"),
          iconElevation = 2,
          width = 12,
          elevation = 1
      ))
        
    ),
    fluidRow(
      tabBox(
        selected = "Datasets",
        status = "primary",
        solidHeader = FALSE,
        type = "tabs",
        width = 12,
        tabPanel(
          title = "Datasets",
          DT::dataTableOutput(outputId="dt_diseaseDatasets"),
        ),
        tabPanel(
          title = "Platforms",
          withSpinner(echarts4rOutput(outputId="platformByDisease", width = "90%", height = "400px"))
        ),
        tabPanel(
          title = "Tissues",
          withSpinner(echarts4rOutput(outputId="topTissueByDisease", width = "90%", height = "400px"))
        ),
        tabPanel(
          title = "Cell Types",
          withSpinner(echarts4rOutput(outputId="topCellTypeByDisease", width = "90%", height = "400px"))
        ),
        tabPanel(
          title = "Sample Size",
          withSpinner(echarts4rOutput(outputId="diseaseN", width = "90%", height = "300px"))
        ) 
      )
    )
  )
})

disease_piechart_studyType <- function(this_disease){
  hydra_df$GEO_tbl %>%
    filter(
      grepl(paste(this_disease, collapse = "|"), Disease_parent) |
        grepl(paste(this_disease, collapse = "|"), Disease_mapped) |
        grepl(paste(this_disease, collapse = "|"), Disease)
    ) %>%
    dplyr::count(HyDRA_label) %>%
    arrange(-1*n) %>%
    dplyr::rename(
      `Number of Studies` = n
    ) %>%
    e_charts(x='Label') %>%
    e_pie(serie='Number of Studies') %>%
    e_tooltip(trigger = "item")
}


get_disease_datasets <- function(this_disease){
  return(
    hydra_df$GEO_tbl %>%
      filter(
        grepl(paste(this_disease, collapse = "|"), Disease_ancestor) |
          grepl(paste(this_disease, collapse = "|"), Disease_parent) |
          grepl(paste(this_disease, collapse = "|"), Disease_mapped) |
          grepl(paste(this_disease, collapse = "|"), Disease)
      ) %>%
      pull(gse) %>%
      unique()
  )
}

disease_piechart_platform <- function(this_disease){
  hydra_df$GEO_tbl %>% 
    filter(gse %in% get_disease_datasets(this_disease)) %>%
    dplyr::count(platform) %>%
    arrange(-1*n) %>%
    dplyr::rename(
      `Number of Studies` = n,
      Platform = platform
    ) %>%
    e_charts(x='Platform') %>%
    e_pie(serie='Number of Studies') %>%
    e_tooltip(trigger = "item")
  
  
}


disease_topTissue_barplot <- function(this_disease){
  hydra_df$GEO_tbl %>%
    filter(!is.na(Tissue_parent)) %>%
    filter(
      grepl(paste(this_disease, collapse = "|"), Disease_parent) |
        grepl(paste(this_disease, collapse = "|"), Disease_mapped) |
        grepl(paste(this_disease, collapse = "|"), Disease)
    ) %>%
    pull(Tissue_preferred) %>%
    strsplit("[|]") %>%
    unlist() %>%
    tolower() %>%
    plyr::count() %>% 
    dplyr::rename(
      n = freq,
      description = x
    ) %>%
    arrange(n) %>% 
    tail(15) %>%
    e_charts(x = `description`) %>% 
    e_bar(
      serie = `n`,
      name = "Count",
      reorder=TRUE
    ) %>%
    e_flip_coords() %>%
    e_x_axis(axisLabel = list(interval = 0)) 	%>%
    e_grid(index = 0, top = 30, bottom = 35, left = 0, right = 35, containLabel = T) %>%
    e_tooltip(trigger = "axis")	
  
}

disease_topCellType_barplot <- function(this_disease){
  hydra_df$GEO_tbl %>%
    filter(!is.na(CellType_parent)) %>%
    filter(
      grepl(paste(this_disease, collapse = "|"), Disease_parent) |
        grepl(paste(this_disease, collapse = "|"), Disease_mapped) |
        grepl(paste(this_disease, collapse = "|"), Disease)
    ) %>%
    pull(CellType_preferred) %>%
    strsplit("[|]") %>%
    unlist() %>%
    tolower() %>%
    plyr::count() %>% 
    dplyr::rename(
      n = freq,
      description = x
    ) %>%
    arrange(n) %>% 
    tail(15) %>%
    e_charts(x = `description`) %>% 
    e_bar(
      serie = `n`,
      name = "Count",
      reorder=TRUE
    ) %>%
    e_flip_coords() %>%
    e_x_axis(axisLabel = list(interval = 0)) 	%>%
    e_grid(index = 0, top = 30, bottom = 35, left = 0, right = 35, containLabel = T) %>%
    e_tooltip(trigger = "axis")	
  
}


disease_platform_barplot <- function(this_disease){
  hydra_df$GEO_tbl %>% 
    filter(gse %in% get_disease_datasets(this_disease)) %>%
    dplyr::count(platform) %>%
    arrange(n)  %>% 
    e_charts(x = `platform`) %>% 
    e_bar(
      serie = `n`,
      name = "Count",
      reorder=TRUE,
      legend = FALSE
    ) %>%
    e_flip_coords() %>%
    e_x_axis(axisLabel = list(interval = 0)) 	%>%
    e_grid(index = 0, top = 30, bottom = 35, left = 0, right = 35, containLabel = T) %>%
    e_tooltip(trigger = "axis")	
  
}

disease_species_barplot <- function(this_disease){
  hydra_df$GEO_tbl %>% 
    filter(gse %in% get_disease_datasets(this_disease)) %>%
    dplyr::count(organism) %>%
    arrange(n) %>%
    tail(15) %>%
    e_charts(x = `organism`) %>% 
    e_bar(
      serie = `n`,
      name = "Count",
      reorder=TRUE
    ) %>%
    e_flip_coords() %>%
    e_x_axis(axisLabel = list(interval = 0)) 	%>%
    e_grid(index = 0, top = 30, bottom = 35, left = 0, right = 35, containLabel = T) %>%
    e_tooltip(trigger = "axis")	
  
}

disease_plot_n <- function(this_disease){
  sub_tbl = hydra_df$GEO_tbl %>% 
    filter(
       gse %in% get_disease_datasets(this_disease) &
       !is.na(n)
    )
  
  print(max(sub_tbl$n,na.rm=T))
  if(max(sub_tbl$n,na.rm=T)<=20){
    this_breaks = seq(0,max(sub_tbl$n),by=1)
  }else if(max(sub_tbl$n,na.rm=T)<=50){
    this_breaks = seq(0,max(sub_tbl$n),by=5)
  }else if(max(sub_tbl$n,na.rm=T)<=100){
    this_breaks = seq(0,max(sub_tbl$n,na.rm=T),by=10)
  }else if(max(sub_tbl$n,na.rm=T)<=500){
    this_breaks = c(0,5,10,20,50,seq(100,max(sub_tbl$n,na.rm=T),50))
  }else if(max(sub_tbl$n,na.rm=T)<=1000){
    this_breaks = c(0,5,10,20,50,seq(100,max(sub_tbl$n,na.rm=T),100))
  }else{
    this_breaks = c(0,5,10,20,50,100,500,1000,2000,5000,10000,15000)
  }
  
  n_binned = data.table()
  for(i in 2:length(this_breaks)){
    n_binned = rbind(n_binned,
                     data.table(lower_limit = this_breaks[i-1],
                                upper_limit = this_breaks[i],
                                Microarray.count = sum(grepl("Microarray",sub_tbl$platform) &
                                                         sub_tbl$n<= this_breaks[i] & 
                                                         sub_tbl$n>this_breaks[i-1]),
                                RNA.Seq.count = sum(grepl("high throughput sequencing",sub_tbl$platform) &
                                                      sub_tbl$n<= this_breaks[i] & 
                                                      sub_tbl$n>this_breaks[i-1]),
                                Other.count = sum(!grepl("high throughput sequencing|Microarray",sub_tbl$platform) &
                                                      sub_tbl$n<= this_breaks[i] & 
                                                      sub_tbl$n>this_breaks[i-1])))
  }
  n_binned$lower_limit[1]=-1
  
  n_binned %>%
    mutate(range = paste0(n_binned$lower_limit+1,"-",n_binned$upper_limit)) %>%
    mutate(ul = factor(upper_limit)) %>%
    e_charts(x = `ul`) %>%
    e_bar(serie = `RNA.Seq.count`, stack = "grp",name = "High throughput sequencing", bind = range) %>%
    e_bar(serie = `Microarray.count`, stack = "grp",name="Microarray", bind = range) %>%
    e_bar(serie = `Other.count`, stack = "grp",name="Other", bind = range) %>%
    e_grid(index = 0, top = 30, bottom = 35, left = 35, right = 50, containLabel = T) %>%
    e_legend(bottom = 0) %>%
    e_y_axis(name = "Count")  %>%
    e_x_axis(name = "n")	%>%
    e_tooltip(trigger = "axis",
              formatter = JS( 
                "function(params, ticket, callback) {
                    var c1 = params[0].value[1].toLocaleString('ruU');
                    var c2 = params[1].value[1].toLocaleString('ruU');
                    var c3 = params[2].value[1].toLocaleString('ruU');
                    return params[0].name + '<br />' +
                           params[0].marker + ' ' + params[0].seriesName + ': ' + c1 + '<br/>' +
                           params[1].marker + ' ' + params[1].seriesName + ': ' + c2 + '<br/>' +
                           params[2].marker + ' ' + params[2].seriesName + ': ' + c3;
                }"
              )
    )
    
  
   
}

output$comparisonTypePiechart <- renderEcharts4r({
  req(input$selectedDisease)
  disease_piechart_studyType(input$selectedDisease)
})

output$platformPiechart <- renderEcharts4r({
  req(input$selectedDisease)
  disease_piechart_platform(input$selectedDisease)
})


output$topTissueByDisease <- renderEcharts4r({
  req(input$selectedDisease)
  disease_topTissue_barplot(input$selectedDisease)
})

output$topCellTypeByDisease <- renderEcharts4r({
  req(input$selectedDisease)
  disease_topCellType_barplot(input$selectedDisease)
})

output$platformByDisease <- renderEcharts4r({
  req(input$selectedDisease)
  disease_platform_barplot(input$selectedDisease)
})


output$organismByDisease <- renderEcharts4r({
  req(input$selectedDisease)
  disease_species_barplot(input$selectedDisease)
})


output$diseaseN <- renderEcharts4r({
  req(input$selectedDisease)
  disease_plot_n(input$selectedDisease)
})

output$selectedDiseaseTitle <- renderText({ 
  paste0(paste(input$selectedDisease, collapse = "+")," Datasets")
})
output$selectedDiseaseCount <- renderText({ 
  (
    get_disease_datasets(input$selectedDisease) %>% 
      unique() %>% 
      length()
  )
})



output$selectedDiseaseAncestorTitle <- renderText({ 
  paste0(paste(input$selectedDiseaseAncestor, collapse = "+\n")," Datasets")
})

output$selectedDiseaseAncestorCount <- renderText({ 
  (
    get_disease_datasets(input$selectedDiseaseAncestor) %>% 
      unique() %>% 
      length()
  )
})



# Update disease dataset summary table
disease_summary_df <- eventReactive(input$button, {
  hydra_df$GEO_tbl %>% 
    filter(gse %in% get_disease_datasets(input$selectedDisease)) %>%
    dplyr::select(gse, organism, submission_date, platform, title, Disease_preferred, CellType_parent, Tissue_parent, n) %>%
    mutate(
      gse = sapply(gse, function(x) paste0('<a href="https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=', x, '">', x, '</a>')),
      submission_date = as.Date(submission_date),
      platform = as.factor(platform)
    ) %>% 
    dplyr::rename(
      Disease = Disease_preferred,
      `Cell Type` = CellType_parent,
      Tissue = Tissue_parent,
      `Submission Date` = submission_date,
      Organism = organism,
      Platform = platform,
      AccessionID = gse,
      Title = title,
      `Sample Size` = n
    )
})


output$download1 <- downloadHandler(
  filename = function() {
    paste("download-", Sys.Date(), ".csv", sep="")
  },
  content = function(file) {
    write.csv(disease_summary_df(), file)
  }
)

output$dt_diseaseDatasets <- DT::renderDataTable(
  DT::datatable(
    data = disease_summary_df(),
    selection = 'single',
    style = "bootstrap4",
    rownames = F,
    filter = "top",
    escape = F,
    extensions = 'Buttons',
    options = list(
      
      dom = 'Bfrtip',
      buttons = c('csv', 'excel'),
      
      columnDefs = list(list(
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

# Update disease options based on ancestor selected
disease_choices = reactive({
  if(is.null(input$selectedDiseaseAncestor)){
    return(
      hydra_df$whitelist$table$disease %>%
        pull(parent) %>%
        sort()
    )
    
  }else{
    return(
      hydra_df$whitelist$table$disease %>%
        filter(grepl(paste(input$selectedDiseaseAncestor, collapse = "|"), ancestor)) %>%
        pull(parent) %>%
        sort()
    )
    
  }
})

observe({
  updateSelectInput(session, "selectedDisease",
                    choices = disease_choices()
  )})


