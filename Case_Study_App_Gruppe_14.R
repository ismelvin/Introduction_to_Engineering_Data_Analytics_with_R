# Liste der benötigten Pakete
required_packages <- c("shiny", "leaflet", "readr","shinythemes","geosphere")

# Überprüfen und installieren (falls notwendig)
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

path0 <- file.path(getwd(), "Finaler_datensatz_Gruppe_14.csv")
Fahrzeug_Daten <- read_delim(path0, ";", col_names = TRUE)

# Berechnung der Distanzen direkt im Dataframe
Fahrzeug_Daten <- Fahrzeug_Daten %>%
  mutate(
    # Distanz zwischen Einzelteilen und Motor-Werk
    Dist_T1_Motor = distHaversine(cbind(T1_Motor_Werk_Laengengrad, T1_Motor_Werk_Breitengrad),
                                  cbind(ID_Motor_Werk_Laengengrad, ID_Motor_Werk_Breitengrad)),
    Dist_T2_Motor = distHaversine(cbind(T2_Motor_Werk_Laengengrad, T2_Motor_Werk_Breitengrad),
                                  cbind(ID_Motor_Werk_Laengengrad, ID_Motor_Werk_Breitengrad)),
    Dist_T3_Motor = distHaversine(cbind(T3_Motor_Werk_Laengengrad, T3_Motor_Werk_Breitengrad),
                                  cbind(ID_Motor_Werk_Laengengrad, ID_Motor_Werk_Breitengrad)),
    Dist_T4_Motor = distHaversine(cbind(T4_Motor_Werk_Laengengrad, T4_Motor_Werk_Breitengrad),
                                  cbind(ID_Motor_Werk_Laengengrad, ID_Motor_Werk_Breitengrad)),
    
    # Distanz zwischen Einzelteilen und Schaltung-Werk
    Dist_T1_Schaltung = distHaversine(cbind(T1_Schaltung_Werk_Laengengrad, T1_Schaltung_Werk_Breitengrad),
                                      cbind(ID_Schaltung_Werk_Laengengrad, ID_Schaltung_Werk_Breitengrad)),
    Dist_T2_Schaltung = distHaversine(cbind(T2_Schaltung_Werk_Laengengrad, T2_Schaltung_Werk_Breitengrad),
                                      cbind(ID_Schaltung_Werk_Laengengrad, ID_Schaltung_Werk_Breitengrad)),
    Dist_T3_Schaltung = distHaversine(cbind(T3_Schaltung_Werk_Laengengrad, T3_Schaltung_Werk_Breitengrad),
                                      cbind(ID_Schaltung_Werk_Laengengrad, ID_Schaltung_Werk_Breitengrad)),
    Dist_T4_Schaltung = distHaversine(cbind(T4_Schaltung_Werk_Laengengrad, T4_Schaltung_Werk_Breitengrad),
                                      cbind(ID_Schaltung_Werk_Laengengrad, ID_Schaltung_Werk_Breitengrad)),
    
    # Distanz zwischen Motor-Werk und Fahrzeug-Werk
    Dist_Motor_Fahrzeug = distHaversine(cbind(ID_Motor_Werk_Laengengrad, ID_Motor_Werk_Breitengrad),
                                        cbind(ID_Fahrzeug_Werk_Laengengrad, ID_Fahrzeug_Werk_Breitengrad)),
    
    # Distanz zwischen Schaltung-Werk und Fahrzeug-Werk
    Dist_Schaltung_Fahrzeug = distHaversine(cbind(ID_Schaltung_Werk_Laengengrad, ID_Schaltung_Werk_Breitengrad),
                                            cbind(ID_Fahrzeug_Werk_Laengengrad, ID_Fahrzeug_Werk_Breitengrad)),
    
    # Distanz zwischen Fahrzeug-Werk und Verteilerzentrum
    Dist_Fahrzeug_Vertrieb = distHaversine(cbind(ID_Fahrzeug_Werk_Laengengrad, ID_Fahrzeug_Werk_Breitengrad),
                                           cbind(Laengengrad_Landeshauptstadt, Breitengrad_Landeshauptstadt))
  )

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
      tableOutput("table")
    )
  )
)

server <- function(input,
                   output,
                   session){
  #funktion der alle auswählen möglichkeit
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
  
  #Funktion zum berechnen des gesamten Materialstroms eines Fahrzeugs
  calc_material_flow <- function(vehicle){
    motor_werk <- c(vehicle$ID_Motor_Werk_Laengengrad, vehicle$ID_Motor_Werk_Breitengrad)
    schaltung_werk <- c(vehicle$ID_Schaltung_Werk_Laengengrad, vehicle$ID_Schaltung_Werk_Breitengrad)
    fahrzeug_werk <- c(vehicle$ID_Fahrzeug_Werk_Laengengrad, vehicle$ID_Fahrzeug_Werk_Breitengrad)
    verteilerzentrum <- c(vehicle$Laengengrad_Landeshauptstadt, vehicle$Breitengrad_Landeshauptstadt)
    
    #Einzelteil-Transportdistanzen
    dist_motor <- sapply(1:4, function(i) {
      m_teil_lng <- vehicle[[paste0("T", i, "_Motor_Werk_Laengengrad")]]
      m_teil_lat <- vehicle[[paste0("T", i, "_Motor_Werk_Breitengrad")]]
      distHaversine(m_teil_lng, m_teil_lat, motor_werk[1], motor_werk[2])
    })
    
    dist_schaltung <- sapply(1:4, function(i) {
      s_teil_lng <- vehicle[[paste0("T", i, "_Schaltung_Werk_Laengengrad")]]
      s_teil_lat <- vehicle[[paste0("T", i, "_Schaltung_Werk_Breitengrad")]]
      distHaversine(s_teil_lng, s_teil_lat, schaltung_werk[1], schaltung_werk[2])
    })
    
    # Gesamtdistanz der Komponenten
    total_dist_comp <- sum(dist_motor) + sum(dist_schaltung)
    
    # Distanz zum Fahrzeug-Werk
    dist_fahrzeug_werk <- calculate_distance(motor_werk[1], motor_werk[2], fahrzeug_werk[1], fahrzeug_werk[2]) + 
      calculate_distance(schaltung_werk[1], schaltung_werk[2], fahrzeug_werk[1], fahrzeug_werk[2])
    
    # Distanz zum Verteilerzentrum
    dist_verteilerzentrum <- calculate_distance(fahrzeug_werk[1], fahrzeug_werk[2], verteilerzentrum[1], verteilerzentrum[2])
    
    # Gesamtdistanz
    total_distance <- total_dist_comp + dist_fahrzeug_werk + dist_verteilerzentrum
    return(total_distance)
  }
  
  # Reaktive Funktion für das ausgewählte Fahrzeug
  selected_vehicle <- reactive({
    req(input$id)  # Stellt sicher, dass input$id vorhanden ist
    Fahrzeug_Daten[Fahrzeug_Daten$ID_Fahrzeug == input$id, ]
  })
  
  # Erstelle eine Karte mit Materialflüssen für eingegebene ID
  output$map <- renderLeaflet({
    map <- leaflet() %>%
      addProviderTiles("OpenStreetMap") %>%
      setView(lng = 10.5, lat = 51.0, zoom = 6)  # Deutschland zentrieren
      #addMarkers(lng = 13.4050, lat = 52.5200, popup = "Berlin")
    
    # Materialfluss für Fahrzeug
    if (input$id != "" && input$id %in% Fahrzeug_Daten$ID_Fahrzeug) {
    vehicle <- selected_vehicle()
      
      # Einzelteil-Transportlinien zum Motor-Werk
      motor_werk <- c(selected_vehicle()$ID_Motor_Werk_Laengengrad, selected_vehicle()$ID_Motor_Werk_Breitengrad)
      for (i in 1:4) {
        m_teil_lng <- selected_vehicle()[[paste0("T", i, "_Motor_Werk_Laengengrad")]]
        m_teil_lat <- selected_vehicle()[[paste0("T", i, "_Motor_Werk_Breitengrad")]]
        
        map <- map %>%
          addPolylines(lng = c(m_teil_lng, motor_werk[1]), lat = c(m_teil_lat, motor_werk[2]), color = "blue", weight = 2, opacity = 0.7)
      }
      
      # Einzelteil-Transportlinien zum Schaltung-Werk
      schaltung_werk <- c(selected_vehicle()$ID_Schaltung_Werk_Laengengrad, selected_vehicle()$ID_Schaltung_Werk_Breitengrad)
      for (i in 1:4) {
        s_teil_lng <- selected_vehicle()[[paste0("T", i, "_Schaltung_Werk_Laengengrad")]]
        s_teil_lat <- selected_vehicle()[[paste0("T", i, "_Schaltung_Werk_Breitengrad")]]
        
        map <- map %>%
          addPolylines(lng = c(s_teil_lng, schaltung_werk[1]), lat = c(s_teil_lat, schaltung_werk[2]), color = "red", weight = 2, opacity = 0.7)
      }
      
      # Komponenten-Transportlinien zum Fahrzeug-Werk
      fahrzeug_werk <- c(selected_vehicle()$ID_Fahrzeug_Werk_Laengengrad, selected_vehicle()$ID_Fahrzeug_Werk_Breitengrad)
      
      map <- map %>%
        addPolylines(lng = c(motor_werk[1], fahrzeug_werk[1]), lat = c(motor_werk[2], fahrzeug_werk[2]), color = "green", weight = 2, opacity = 0.7) %>%
        addPolylines(lng = c(schaltung_werk[1], fahrzeug_werk[1]), lat = c(schaltung_werk[2], fahrzeug_werk[2]), color = "green", weight = 2, opacity = 0.7)
      
      # Fahrzeug-Transportlinie zum Verteilerzentrum
      verteilerzentrum <- c(selected_vehicle()$Laengengrad_Landeshauptstadt, selected_vehicle()$Breitengrad_Landeshauptstadt)
      map <- map %>%
        addPolylines(lng = c(fahrzeug_werk[1], verteilerzentrum[1]), lat = c(fahrzeug_werk[2], verteilerzentrum[2]), color = "pink", weight = 2, opacity = 0.7)
    }
    map
  })
  
  output$table <- renderTable({
    head(Fahrzeug_Daten)
  })
}

shinyApp(ui = ui, server = server)