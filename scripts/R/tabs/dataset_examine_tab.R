output$tab_ui_dataset_examine <- renderUI({
  list(
    searchInput(
      inputId = "selectedStudy",
      label = "Search for study:",
      value = "GSE61141"
    ),
    fluidRow(
      column(
        width = 6,
        bs4Card(
          status="primary",
          width=12,
          solidHeader=TRUE,
          cardProfile(
            src="www/images/dna.jpg",
            title = htmlOutput(outputId = "selectedStudy_StudyID"),
            subtitle = htmlOutput(outputId = "selectedStudy_Title"),
            cardProfileItem(
              title = "PubMedID",
              description = htmlOutput(outputId = "selectedStudy_pubmedID")
            ),
            cardProfileItem(
              title = "Organism",
              description = htmlOutput(outputId = "selectedStudy_organism")
            ),
            cardProfileItem(
              title = "Sample Size",
              description = htmlOutput(outputId = "selectedStudy_n")
            ),
            cardProfileItem(
              title = "Platform Type",
              description = htmlOutput(outputId = "selectedStudy_PlatformType")
            ),
            cardProfileItem(
              title = "Platform",
              description = htmlOutput(outputId = "selectedStudy_Platform")
            ),
            cardProfileItem(
              title = shiny::HTML('<p style="text-align:center;">Annotations</p>'), 
              description = ''
            ),
            cardProfileItem(
              title = shiny::HTML(paste0('<span style=\"color:blue\">',"Disease(s)",' </span>')),
              description = htmlOutput(outputId = "selectedStudy_Disease")
            ),
            cardProfileItem(
              title = shiny::HTML(paste0('<span style=\"color:red\">',"Tissue(s)",' </span>')),
              description = htmlOutput(outputId = "selectedStudy_Tissue")
            ),
            cardProfileItem(
              title = shiny::HTML(paste0('<span style=\"color:orange\">',"Cell Type(s)",' </span>')),
              description = htmlOutput(outputId = "selectedStudy_CellType")
            ),
            cardProfileItem(
              title = shiny::HTML(paste0('<span style=\"color:purple\">',"Gene(s)",' </span>')),
              description = htmlOutput(outputId = "selectedStudy_Gene")
            ),
            cardProfileItem(
              title = "Study Type",
              description = htmlOutput(outputId = "selectedStudy_Category")
            )
          )
        )
      ),
    column(
      width = 6,
      bs4Card(
        id = "summary_info",
        title = "Summary",
        width = 12,
        htmlOutput(outputId = "selectedStudy_Summary")
      ),
      bs4Card(
        id = "design_info",
        title = "Design",
        width = 12,
        htmlOutput(outputId = "selectedStudy_Design")
      )
    )
  )
  )
})



output$selectedStudy_pubmedID <- renderUI({ 
  pubmedids <- hydra_df$GEO_tbl %>% filter(gse == input$selectedStudy) %>% pull(pubmed_id) %>% setdiff(NA)
  
  if( length(pubmedids) == 0 ){
    return("None Reported")
  }else{
    output = c()
    for(x in pubmedids){
      output <- c(
        output,
        paste0('<a href=https://pubmed.ncbi.nlm.nih.gov/', x, '">', x, '</a>')
      )
    }
    return(shiny::HTML(paste(output, collapse = ", ")))
  }
})

output$selectedStudy_StudyID <- renderUI({ 
  shiny::HTML(paste0('<a href="https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=', input$selectedStudy, '">', input$selectedStudy, '</a>'))
})

output$selectedStudy_Title <- renderUI({ 
  paste0(
    hydra_df$GEO_tbl$title[which(hydra_df$GEO_tbl$gse == input$selectedStudy)[1]]
  )
})

output$selectedStudy_Design <- renderText({ 
  tmp <- hydra_df$GEO_tbl %>% filter(gse == input$selectedStudy)
  disease_words <- tmp %>% 
    pull(Disease) %>% 
    strsplit('[|]') %>%
    unlist() %>%
    unique() %>%
    setdiff(c("", NA))
  tissue_words <- tmp %>% 
    pull(Tissue) %>% 
    strsplit('[|]') %>%
    unlist() %>%
    unique() %>%
    setdiff(c("", NA))
  celltype_words <- tmp %>% 
    mutate(CellType = gsub("[+]", "[+]", CellType)) %>%
    pull(CellType) %>% 
    strsplit('[|]') %>%
    unlist() %>%
    unique() %>%
    setdiff(c("", NA))
  gene_words <- tmp %>% 
    mutate(Gene = gsub("[+]", "[+]", Gene)) %>%
    pull(Gene) %>% 
    strsplit('[|]') %>%
    unlist() %>%
    unique() %>%
    setdiff(c("", NA))
  tmp <- hydra_df$GEO_tbl %>% filter(gse == input$selectedStudy) %>% pull(overall_design) %>% head(1)
  
  for(x in disease_words){
    tmp = gsub(x,paste0('<span style=\"color:blue\">',gsub("[.]","",x),' </span>'),tmp)
  }
  for(x in setdiff(celltype_words,tissue_words)){
    tmp = gsub(x,paste0('<span style=\"color:orange\">',gsub("[.]","",x),' </span>'),tmp)
  }
  for(x in tissue_words){
    tmp = gsub(x,paste0('<span style=\"color:red\">',gsub("[.]","",x),' </span>'),tmp)
  }
  for(x in gene_words){
    tmp = gsub(x,paste0('<span style=\"color:purple\">',gsub("[.]","",x),' </span>'),tmp)
  }
  tmp = gsub("[[]|[]]", "", tmp)
  
  return(gsub(" </span>","</span>",tmp))
})

output$selectedStudy_Summary <- renderText({ 
  tmp <- hydra_df$GEO_tbl %>% filter(gse == input$selectedStudy)
  disease_words <- tmp %>% 
        pull(Disease) %>% 
        strsplit('[|]') %>%
        unlist() %>%
        unique() %>%
        setdiff(c("", NA))
  tissue_words <- tmp %>% 
    pull(Tissue) %>% 
    strsplit('[|]') %>%
    unlist() %>%
    unique() %>%
    setdiff(c("", NA))
  celltype_words <- tmp %>% 
    mutate(CellType = gsub("[+]", "[+]", CellType)) %>%
    pull(CellType) %>% 
    strsplit('[|]') %>%
    unlist() %>%
    unique() %>%
    setdiff(c("", NA))
  gene_words <- tmp %>% 
    mutate(Gene = gsub("[+]", "[+]", Gene)) %>%
    pull(Gene) %>% 
    strsplit('[|]') %>%
    unlist() %>%
    unique() %>%
    setdiff(c("", NA))
  tmp <- hydra_df$GEO_tbl %>% filter(gse == input$selectedStudy) %>% pull(summary) %>% head(1)
  
  for(x in disease_words){
    tmp = gsub(x,paste0('<span style=\"color:blue\">',gsub("[.]","",x),' </span>'),tmp)
  }
  for(x in setdiff(celltype_words,tissue_words)){
    tmp = gsub(x,paste0('<span style=\"color:orange\">',gsub("[.]","",x),' </span>'),tmp)
  }
  for(x in tissue_words){
    tmp = gsub(x,paste0('<span style=\"color:red\">',gsub("[.]","",x),' </span>'),tmp)
  }
  for(x in gene_words){
    tmp = gsub(x,paste0('<span style=\"color:purple\">',gsub("[.]","",x),' </span>'),tmp)
  }
  tmp = gsub("[[]|[]]", "", tmp)
  return(gsub(" </span>","</span>",tmp))
})

output$selectedStudy_Category <- renderUI({ 
  paste0(
    hydra_df$GEO_tbl %>% 
      filter(gse == input$selectedStudy) %>%
      pull(HyDRA_label) %>%
      head(1)
  )
})

output$selectedStudy_organism <- renderUI({ 
  paste0(
    hydra_df$GEO_tbl %>% 
      filter(gse == input$selectedStudy) %>% 
      pull(organism) %>% 
      head(1)
  )

})

output$selectedStudy_n <- renderUI({ 
  paste0(
    hydra_df$GEO_tbl %>% 
      filter(gse == input$selectedStudy) %>% 
      pull(n) %>% 
      head(1)
  )
})

output$selectedStudy_Platform <- renderUI({ 
 paste0(
    hydra_df$GEO_tbl %>% 
    filter(gse == input$selectedStudy) %>% 
    pull(platform) %>% 
    head(1)
  )
  
})

output$selectedStudy_PlatformType <- renderUI({ 
  paste0(
    hydra_df$GEO_tbl %>% 
      filter(gse == input$selectedStudy) %>% 
      pull(platform) %>% 
      head(1)
  )
  

})

output$selectedStudy_Disease <- renderUI({ 
  paste0(
    hydra_df$GEO_tbl %>% 
      filter(gse == input$selectedStudy) %>% 
      pull(Disease_preferred) %>% 
      strsplit('[|]') %>%
      unlist() %>%
      unique() %>% 
      paste(collapse = " / ")
  )
})

output$selectedStudy_CellType <- renderUI({ 
  tmp <- hydra_df$GEO_tbl %>% filter(gse == input$selectedStudy)
  if( ( tmp %>% filter(!is.na(CellType_mapped) & CellType_mapped!="Other") %>% nrow() ) > 0){
    return(
      paste0(
        tmp %>% 
          pull(CellType_mapped) %>% 
          strsplit('[|]') %>%
          unlist() %>%
          unique() %>% 
          paste(collapse = " / ")
      )
    )
  }else{
    return(
      paste0(
        tmp %>% 
          pull(CellType) %>% 
          strsplit('[|]') %>%
          unlist() %>%
          unique() %>% 
          paste(collapse = " / ")
      )
    )    
  }
  
})

output$selectedStudy_Tissue <- renderUI({ 
  tmp <- hydra_df$GEO_tbl %>% filter(gse == input$selectedStudy)
  if( ( tmp %>% filter(!is.na(Tissue_mapped) & Tissue_mapped!="Other") %>% nrow() ) > 0){
    return(
      paste0(
        tmp %>% 
          pull(Tissue_mapped) %>% 
          strsplit('[|]') %>%
          unlist() %>%
          unique() %>% 
          paste(collapse = " / ")
      )
    )
  }else{
    return(
      paste0(
        tmp %>% 
          pull(Tissue) %>% 
          strsplit('[|]') %>%
          unlist() %>%
          unique() %>% 
          paste(collapse = " / ")
      )
    )    
  }
  
})

output$selectedStudy_Gene <- renderUI({ 
  
  paste0(
    hydra_df$GEO_tbl %>% 
      filter(gse == input$selectedStudy) %>% 
      pull(Gene) %>%
      strsplit('[|]') %>%
      unlist() %>%
      unique() %>% 
      paste(collapse = " / ")
  )
  
})



