#### Create necessary objects. ####

#### Define UI for application. ####
bs4DashPage(

  header = dashboardHeader(
    title = dashboardBrand(
      title = "My dashboard",
      color = "primary",
      href = "https://adminlte.io/themes/v3",
      image = "https://adminlte.io/themes/v3/dist/img/AdminLTELogo.png"
    )
  ),
  sidebar = bs4DashSidebar(
    sidebarMenu(
      id = "dashboard_sidebar",

      bs4SidebarHeader("Datasets"),
      bs4SidebarMenuItem("Search by Disease", tabName = "sidebar_tab_DiseaseSummary", icon = icon("chart-line")),
      bs4SidebarMenuItem("Examine Dataset", tabName = "sidebar_tab_dataset", icon = icon("table")),
      bs4SidebarMenuItem("All Datasets", tabName = "sidebar_tab_search", icon = icon("table"))
      
    ),
    title = applicationTitle,
    skin = "light",
    elevation = 4,
    brandColor = "gray-light",
    expand_on_hover = T
  ),
  body = dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "https://use.fontawesome.com/releases/v5.13.0/css/all.css"),
      tags$link(rel = "stylesheet", type = "text/css", href = "css/custom_styles.css"),
      tags$script(src = "javascript/main.js")
    ),
    useShinyjs(),
    bs4TabItems(
     bs4TabItem( # Disease Summary ####
            tabName = "sidebar_tab_DiseaseSummary",
            uiOutput(outputId = "tab_ui_disease_examine")
      ),
      bs4TabItem( # Dataset Examine ####
            tabName = "sidebar_tab_dataset",
            uiOutput(outputId = "tab_ui_dataset_examine")
      ),
      bs4TabItem( # Dataset Search ####
                  tabName = "sidebar_tab_search",
                  uiOutput(outputId = "tab_ui_dataset_search")
      )
      
    )
  )
)
