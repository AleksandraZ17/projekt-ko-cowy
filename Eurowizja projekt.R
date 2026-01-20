
library(shiny)
library(rvest)
library(dplyr)
library(stringr)
library(sf)
library(leaflet)
library(rnaturalearth)
library(rnaturalearthdata)

#Pobieranie danych z Wikipedii

pobierz_eurowizje <- function(url, kraj) {
  webpage <- read_html(url)
  tables <- webpage %>% html_table(fill = TRUE)
  
  euro_table <- NULL
  for (i in seq_along(tables)) {
    if ("Wykonawca" %in% names(tables[[i]])) {
      euro_table <- tables[[i]]
      break
    }
  }
  
  if (is.null(euro_table)) return(NULL)
  
  euro_table %>%
    select(Rok, Wykonawca, Piosenka) %>%
    mutate(
      Kraj = kraj,
      across(everything(), ~ gsub("\\[.*?\\]", "", .)),
      Rok = as.numeric(str_extract(Rok, "\\d{4}"))
    ) %>%
    filter(!is.na(Rok)) %>%
    select(Kraj, Rok, Wykonawca, Piosenka)
}

linki <- list(
  "Poland"   = "https://pl.wikipedia.org/wiki/Polska_w_Konkursie_Piosenki_Eurowizji#Uczestnictwo",
  "Czechia"  = "https://pl.wikipedia.org/wiki/Czechy_w_Konkursie_Piosenki_Eurowizji#Uczestnictwo",
  "Slovakia" = "https://pl.wikipedia.org/wiki/S%C5%82owacja_w_Konkursie_Piosenki_Eurowizji#Uczestnictwo",
  "Lithuania"= "https://pl.wikipedia.org/wiki/Litwa_w_Konkursie_Piosenki_Eurowizji#Uczestnictwo",
  "Latvia"   = "https://pl.wikipedia.org/wiki/%C5%81otwa_w_Konkursie_Piosenki_Eurowizji#Uczestnictwo",
  "Hungary"  = "https://pl.wikipedia.org/wiki/W%C4%99gry_w_Konkursie_Piosenki_Eurowizji#Uczestnictwo"
)


lista_df <- lapply(names(linki), function(panstwo) {
  pobierz_eurowizje(linki[[panstwo]], panstwo)
})

df_euro_wszystkie <- bind_rows(lista_df)

#mapa Europy
europa_sf <- ne_countries(
  continent = "Europe",
  scale = "medium",
  returnclass = "sf"
)

#Aplikacja shiny
ui <- fluidPage(
  
  titlePanel("Uczestnictwo w Konkursie Piosenki Eurowizji"),
  
  sidebarLayout(
    sidebarPanel(
      
      selectInput(
        "kraj",
        "Wybierz państwa:",
        choices = sort(unique(df_euro_wszystkie$Kraj)),
        selected = sort(unique(df_euro_wszystkie$Kraj))[1],
        multiple = TRUE
      ),
      
      sliderInput(
        "rok",
        "Zakres lat:",
        min = min(df_euro_wszystkie$Rok),
        max = max(df_euro_wszystkie$Rok),
        value = c(min(df_euro_wszystkie$Rok), max(df_euro_wszystkie$Rok)),
        sep = ""
      )
    ),
    
    mainPanel(
      tabsetPanel(
        
        tabPanel(
          "Tabela",
          tableOutput("tabela")
        ),
        
        tabPanel(
          "Mapa Europy",
          leafletOutput("mapa", height = 600)
        )
        
      )
    )
  )
)


server <- function(input, output) {
  
  dane_filtrowane <- reactive({
    df_euro_wszystkie %>%
      filter(
        Kraj %in% input$kraj,
        Rok >= input$rok[1],
        Rok <= input$rok[2]
      )
  })
  
  output$tabela <- renderTable({
    dane_filtrowane()
  })
  
  kraje_filtrowane <- reactive({
    unique(dane_filtrowane()$Kraj)
  })
  
  output$mapa <- renderLeaflet({
    
    europa_sf$wybrane <- europa_sf$name %in% kraje_filtrowane()
    
    leaflet(europa_sf) %>%
      addTiles() %>%
      addPolygons(
        fillColor = ~ifelse(wybrane, "red", "lightgray"),
        fillOpacity = 0.7,
        color = "black",
        weight = 1,
        label = ~name
      ) %>%
      setView(lng = 15, lat = 52, zoom = 4)
  })
}

shinyApp(ui, server)
