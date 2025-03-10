# Liste der benötigten Pakete
required_packages <- c("shiny", "leaflet", "readr","shinythemes")

# Überprüfen und installieren (falls notwendig)
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

path0 <- file.path(getwd(), "Finaler_datensatz_Gruppe_14.csv")
Fahrzeug_Daten <- read_delim(path0, ";", col_names = TRUE)

# Shiny app
ui <- fluidPage(
  # Custom CSS für die Farben
  tags$style(HTML("
    body {
      background-color: LightSteelBlue;
      font-family: 'Arial', sans-serif;
    }
  ")),
  titlePanel(div(
    "OEM1 Logistik- und Materialflussanalyse",
    img(src = "Logo.png", height = "50px")
    )),
  shinythemes::themeSelector(),
  sidebarLayout(
    sidebarPanel(
      # Eingabefeld für Fahrzeug-ID
        textInput("id", "Fahrzeug-ID", value = "", width = NULL, placeholder = "Fahrzeug-ID z.B.: 21-2-21-1434"),
      #Auswahl ob alle Fahrzeugtypen oder einzelne Fahrzeugtypen bei der Analyse berücksichtigt werden
      checkboxGroupInput("typ", 
                         "Wähle Fahrzeugtypen", 
                         choices = unique(Fahrzeug_Daten$Typ),
                         selected = character(0)),
      checkboxInput("select_all", "Alle auswählen", value = FALSE),
      
      #Auswahl des Materialstroms (längster, kürzester oder Median)
      checkboxGroupInput("stat", 
                         "Anzeige der statistischen Materialströme", 
                         choices = c("Längster Materialstrom", 
                                     "Kürzester Materialstrom", 
                                     "Median Materialstrom"),
                         selected = "Längster Materialstrom"),
    ),
    mainPanel(
      # Output Karte
      leafletOutput("map")
    )
  )
)

server <- function(input,
                   output,
                   session){
  #funktion der lle auswählen möglichkeit
  observe({
    # Wenn "Alle auswählen" aktiviert ist, alle Optionen aktivieren
    if(input$select_all) {
      updateCheckboxGroupInput(session, "typ", 
                               selected = unique(Fahrzeug_Daten$Typ))
    } else {
      # Wenn nicht, keine Optionen auswählen
      updateCheckboxGroupInput(session, "typ", selected = character(0))
    }
  })
  # Erstelle eine einfache Karte mit einem Marker in Berlin
  output$map <- renderLeaflet({
    map <- leaflet() %>%
      addProviderTiles("OpenStreetMap") %>%
      setView(lng = 10.5, lat = 51.0, zoom = 6)  # Deutschland zentrieren
      #addMarkers(lng = 13.4050, lat = 52.5200, popup = "Berlin")
    
    # Filter nach Fahrzeug-ID
    if (input$id != "" && input$id %in% Fahrzeug_Daten$ID_Fahrzeug) {
      selected_vehicle <- Fahrzeug_Daten[Fahrzeug_Daten$ID_Fahrzeug == input$id, ]
    
    # Für Fahrzeug eine Linien zeichnen
      
      # Einzelteil-Transportlinien zum Motor-Werk
      motor_werk <- c(selected_vehicle$ID_Motor_Werk_Laengengrad, selected_vehicle$ID_Motor_Werk_Breitengrad)
      for (i in 1:4) {
        m_teil_lng <- selected_vehicle[[paste0("T", i, "_Motor_Werk_Laengengrad")]]
        m_teil_lat <- selected_vehicle[[paste0("T", i, "_Motor_Werk_Breitengrad")]]
        
        map <- map %>%
          addPolylines(lng = c(m_teil_lng, motor_werk[1]), lat = c(m_teil_lat, motor_werk[2]), color = "blue", weight = 2, opacity = 0.7)
      }
      
      # Einzelteil-Transportlinien zum Schaltung-Werk
      schaltung_werk <- c(selected_vehicle$ID_Schaltung_Werk_Laengengrad, selected_vehicle$ID_Schaltung_Werk_Breitengrad)
      for (i in 1:4) {
        s_teil_lng <- selected_vehicle[[paste0("T", i, "_Schaltung_Werk_Laengengrad")]]
        s_teil_lat <- selected_vehicle[[paste0("T", i, "_Schaltung_Werk_Breitengrad")]]
        
        map <- map %>%
          addPolylines(lng = c(s_teil_lng, schaltung_werk[1]), lat = c(s_teil_lat, schaltung_werk[2]), color = "red", weight = 2, opacity = 0.7)
      }
      
      # Komponenten-Transportlinien zum Fahrzeug-Werk
      fahrzeug_werk <- c(selected_vehicle$ID_Fahrzeug_Werk_Laengengrad, selected_vehicle$ID_Fahrzeug_Werk_Breitengrad)
      
      map <- map %>%
        addPolylines(lng = c(motor_werk[1], fahrzeug_werk[1]), lat = c(motor_werk[2], fahrzeug_werk[2]), color = "green", weight = 2, opacity = 0.7) %>%
        addPolylines(lng = c(schaltung_werk[1], fahrzeug_werk[1]), lat = c(schaltung_werk[2], fahrzeug_werk[2]), color = "green", weight = 2, opacity = 0.7)
      
      # Fahrzeug-Transportlinie zum Verteilerzentrum
      verteilerzentrum <- c(selected_vehicle$Laengengrad_Landeshauptstadt, selected_vehicle$Breitengrad_Landeshauptstadt)
      map <- map %>%
        addPolylines(lng = c(fahrzeug_werk[1], verteilerzentrum[1]), lat = c(fahrzeug_werk[2], verteilerzentrum[2]), color = "pink", weight = 2, opacity = 0.7)
    }
    map
  })
}

shinyApp(ui = ui, server = server)