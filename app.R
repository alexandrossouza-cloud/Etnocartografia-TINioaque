
library(shiny)
library(bslib)
library(leaflet)
library(sf)
library(raster)

if (dir.exists("C:/Users/Fujioka/Documents/Doutorado/Etnocartografia/Aplicativo")) {
  setwd("C:/Users/Fujioka/Documents/Doutorado/Etnocartografia/Aplicativo")
}

ti_poligonos <- st_read("ti_nioaque.gpkg", quiet = TRUE)
mb_2025 <- raster("mb_nioaque_2025.tif")

arquivo_registros <- "registros_comunidade.csv"
if (!file.exists(arquivo_registros)) {
  write.csv(data.frame(
    DataHora = character(),
    Aldeia_Local = character(),
    Categoria = character(),
    Descricao = character(),
    Lat = numeric(),
    Lon = numeric()
  ), arquivo_registros, row.names = FALSE)
}

ui <- page_fluid(
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  tags$head(tags$script("
    function pegarGPS() {
      if (navigator.geolocation) {
        navigator.geolocation.getCurrentPosition(function(pos) {
          Shiny.setInputValue('gps_lat', pos.coords.latitude);
          Shiny.setInputValue('gps_lon', pos.coords.longitude);
        }, function(err) {
          alert('Ative o GPS/Localizacao do celular nas configuracoes do navegador.');
        }, {enableHighAccuracy: true});
      } else {
        alert('Seu navegador nao suporta GPS.');
      }
    }
  ")),
  h4("Etnocartografia - TI Nioaque", class = "mt-2 mb-2 text-center fw-bold"),
  leafletOutput("mapa", height = "350px"),
  div(class = "d-grid gap-2 my-2",
      actionButton("btn_gps", "Marcar minha localizacao atual (GPS)", 
                   onclick = "pegarGPS()", class = "btn-info text-white fw-bold")
  ),
  card(
    card_header("Novo Registro da Comunidade"),
    textInput("aldeia", "Aldeia / Localidade:", placeholder = "Ex: Brejao, Agua Branca, Cabeceira, Taboquinha..."),
    selectInput("categoria", "Espaco / Informacao:", choices = c(
      "Roca / Cultivo Tradicional",
      "Nascente / Corrego / Recurso Hidrico",
      "Area de Coleta / Cerrado / Planta Medicinal",
      "Espaco Cultural / Escola / Posto / Casa de Reza",
      "Alerta Ambiental (Queimada, Desmatamento, Invasao)",
      "Outro"
    )),
    textAreaInput("descricao", "Relato / Observacao:", rows = 2, placeholder = "Descreva o que ha neste local..."),
    actionButton("salvar", "Salvar no Mapa da Comunidade", class = "btn-success w-100 fw-bold")
  ),
  card(
    card_header("Ultimos Espacos Registrados"),
    tableOutput("tabela_registros")
  )
)

server <- function(input, output, session) {
  coord_atual <- reactiveValues(lat = NULL, lon = NULL)
  registros <- reactiveVal(read.csv(arquivo_registros))
  
  output$mapa <- renderLeaflet({
    pts_salvos <- registros()
    mapa_base <- leaflet() |>
      addProviderTiles(providers$Esri.WorldImagery, group = "Satelite") |>
      addProviderTiles(providers$OpenStreetMap, group = "Mapa") |>
      addRasterImage(mb_2025, opacity = 0.65, group = "Uso do Solo 2025") |>
      addPolygons(
        data = ti_poligonos,
        color = "#FFD700", weight = 3, fillOpacity = 0.05,
        popup = ~paste0("<b>TI ", terrai_nom, "</b><br>Etnia: ", etnia_nome, "<br>Situacao: ", fase_ti),
        group = "Limite TI Nioaque"
      ) |>
      addLayersControl(
        baseGroups = c("Satelite", "Mapa"),
        overlayGroups = c("Limite TI Nioaque", "Uso do Solo 2025"),
        options = layersControlOptions(collapsed = TRUE)
      )
    if (nrow(pts_salvos) > 0) {
      mapa_base <- mapa_base |>
        addCircleMarkers(
          data = pts_salvos, lng = ~Lon, lat = ~Lat,
          color = "#FF4500", radius = 7, fillOpacity = 0.9,
          popup = ~paste0("<b>", Categoria, "</b><br>", Aldeia_Local, "<br>", Descricao)
        )
    }
    mapa_base
  })
  
  observeEvent(c(input$gps_lat, input$gps_lon), {
    req(input$gps_lat, input$gps_lon)
    coord_atual$lat <- input$gps_lat
    coord_atual$lon <- input$gps_lon
    leafletProxy("mapa") |>
      clearGroup("selecao") |>
      addMarkers(lng = coord_atual$lon, lat = coord_atual$lat, popup = "Sua posicao GPS atual", group = "selecao") |>
      setView(lng = coord_atual$lon, lat = coord_atual$lat, zoom = 15)
  })
  
  observeEvent(input$mapa_click, {
    coord_atual$lat <- input$mapa_click$lat
    coord_atual$lon <- input$mapa_click$lng
    leafletProxy("mapa") |>
      clearGroup("selecao") |>
      addMarkers(lng = coord_atual$lon, lat = coord_atual$lat, popup = "Ponto selecionado no mapa", group = "selecao")
  })
  
  observeEvent(input$salvar, {
    if (is.null(coord_atual$lat)) {
      showNotification("Toque no mapa ou aperte o botao de GPS antes de salvar!", type = "error")
      return()
    }
    novo <- data.frame(
      DataHora = format(Sys.time(), "%d/%m/%Y %H:%M"),
      Aldeia_Local = ifelse(input$aldeia == "", "Nao informada", input$aldeia),
      Categoria = input$categoria,
      Descricao = input$descricao,
      Lat = round(coord_atual$lat, 6),
      Lon = round(coord_atual$lon, 6)
    )
    atualizado <- rbind(novo, registros())
    registros(atualizado)
    write.csv(atualizado, arquivo_registros, row.names = FALSE)
    leafletProxy("mapa") |>
      clearGroup("selecao") |>
      addCircleMarkers(
        lng = novo$Lon, lat = novo$Lat,
        color = "#FF4500", radius = 7, fillOpacity = 0.9,
        popup = paste0("<b>", novo$Categoria, "</b><br>", novo$Aldeia_Local, "<br>", novo$Descricao)
      )
    updateTextAreaInput(session, "descricao", value = "")
    showNotification("Espaco registrado com sucesso!", type = "message")
  })
  
  output$tabela_registros <- renderTable({
    head(registros()[, c("DataHora", "Aldeia_Local", "Categoria")], 5)
  })
}

shinyApp(ui, server)

