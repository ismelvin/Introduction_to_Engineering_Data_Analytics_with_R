# Liste der benötigten Pakete
required_packages <- c("shiny", "leaflet", "readr","shinythemes","geosphere","dplyr", "tidyr", "ggplot2")

# Überprüfen und installieren (falls notwendig)
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

path0 <- file.path(getwd(), "Finaler_datensatz_Gruppe_14.csv")
Fahrzeug_Daten <- read_delim(path0, ";", col_names = TRUE)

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
    
    # Distanz zwischen Motor-Werk und Fahrzeug-Werk
    Dist_Motor_Fahrzeug = distHaversine(cbind(ID_Motor_Werk_Laengengrad, ID_Motor_Werk_Breitengrad),
                                        cbind(ID_Fahrzeug_Werk_Laengengrad, ID_Fahrzeug_Werk_Breitengrad)),
    
    # Distanz zwischen Schaltung-Werk und Fahrzeug-Werk
    Dist_Schaltung_Fahrzeug = distHaversine(cbind(ID_Schaltung_Werk_Laengengrad, ID_Schaltung_Werk_Breitengrad),
                                            cbind(ID_Fahrzeug_Werk_Laengengrad, ID_Fahrzeug_Werk_Breitengrad)),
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
      #Auswahl der betrachteten Ebenen
      checkboxGroupInput("ebenen", 
                         "Betrachtete Ebenen der Materialströme", 
                         choices = c("Einzelteilwerk zu Komponentenwerk", 
                                     "Komponentenwerk zu OEM", 
                                     "OEM zu Verteilerzentrum"),
                         selected = c("Einzelteilwerk zu Komponentenwerk", 
                                      "Komponentenwerk zu OEM", 
                                      "OEM zu Verteilerzentrum")),
    ),
    mainPanel(
      # Output Karte
      leafletOutput("map", height = "600px"),
      plotOutput("boxplot"),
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
  
  # Reaktive Funktion für das ausgewählte Fahrzeug
  selected_vehicle <- reactive({
    req(input$id)  # Stellt sicher, dass input$id vorhanden ist
    Fahrzeug_Daten[Fahrzeug_Daten$ID_Fahrzeug == input$id, ]
  })
  
  # Ermittelung der Fahrzeuge mit dem Materialstrom welcher in der Summe am längsten, kürzesten oder im Median ist
  stat_vehicle <-  reactive({
    filtered_Fahrzeug_Daten <- Fahrzeug_Daten %>%
      filter(Typ %in% input$typ)
    
    req(input$stat)
    vehicle <- list()
    if ("Längster Materialstrom" %in% input$stat){
      vehicle[[length(vehicle) + 1]] <- append(vehicle, filtered_Fahrzeug_Daten[which.max(filtered_Fahrzeug_Daten$Dist_Gesamt), ])
    }
    if ("Kürzester Materialstrom" %in% input$stat){
      vehicle[[length(vehicle) + 1]] <- append(vehicle, filtered_Fahrzeug_Daten[which.min(filtered_Fahrzeug_Daten$Dist_Gesamt), ])
    }
    if ("Median Materialstrom" %in% input$stat){
      vehicle[[length(vehicle) + 1]] <- append(vehicle, filtered_Fahrzeug_Daten[which.min(abs(filtered_Fahrzeug_Daten$Dist_Gesamt - median(filtered_Fahrzeug_Daten$Dist_Gesamt, na.rm = TRUE))), ])
    }
    
    vehicle
  })
  
  #funktion zum erstellen der Visualisierung des Materialstroms
  visualize_path <- function(map, vehicle, color, label){
    
    # Einzelteil-Transportlinien zum Motor-Werk
    motor_werk <- c(vehicle$ID_Motor_Werk_Laengengrad, vehicle$ID_Motor_Werk_Breitengrad)
    if("Einzelteilwerk zu Komponentenwerk" %in% input$ebenen){
      for (i in 1:4) {
        m_teil_lng <- vehicle[[paste0("T", i, "_Motor_Werk_Laengengrad")]]
        m_teil_lat <- vehicle[[paste0("T", i, "_Motor_Werk_Breitengrad")]]
      
        map <- map %>%
          addPolylines(lng = c(m_teil_lng, motor_werk[1]), lat = c(m_teil_lat, motor_werk[2]), color = color, weight = 2, opacity = 0.7, label = label)
      }
    }
    
    # Einzelteil-Transportlinien zum Schaltung-Werk
    schaltung_werk <- c(vehicle$ID_Schaltung_Werk_Laengengrad, vehicle$ID_Schaltung_Werk_Breitengrad)
    if("Einzelteilwerk zu Komponentenwerk" %in% input$ebenen){
      for (i in 1:3) {
        s_teil_lng <- vehicle[[paste0("T", i, "_Schaltung_Werk_Laengengrad")]]
        s_teil_lat <- vehicle[[paste0("T", i, "_Schaltung_Werk_Breitengrad")]]
        
        map <- map %>%
          addPolylines(lng = c(s_teil_lng, schaltung_werk[1]), lat = c(s_teil_lat, schaltung_werk[2]), color = color, weight = 2, opacity = 0.7, label = label)
      }
    }
    
    # Komponenten-Transportlinien zum Fahrzeug-Werk
    fahrzeug_werk <- c(vehicle$ID_Fahrzeug_Werk_Laengengrad, vehicle$ID_Fahrzeug_Werk_Breitengrad)
    if("Komponentenwerk zu OEM" %in% input$ebenen){
      map <- map %>%
        addPolylines(lng = c(motor_werk[1], fahrzeug_werk[1]), lat = c(motor_werk[2], fahrzeug_werk[2]), color = color, weight = 2, opacity = 0.7, label = label) %>%
        addPolylines(lng = c(schaltung_werk[1], fahrzeug_werk[1]), lat = c(schaltung_werk[2], fahrzeug_werk[2]), color = color, weight = 2, opacity = 0.7, label = label)
    }
   
    # Fahrzeug-Transportlinie zum Verteilerzentrum
    verteilerzentrum <- c(vehicle$Laengengrad_Landeshauptstadt, vehicle$Breitengrad_Landeshauptstadt)
    if("OEM zu Verteilerzentrum" %in% input$ebenen){
      map <- map %>%
        addPolylines(lng = c(fahrzeug_werk[1], verteilerzentrum[1]), lat = c(fahrzeug_werk[2], verteilerzentrum[2]), color = color, weight = 2, opacity = 0.7, , label = label) 
    }
    
    return(map)
  }
  
  # Erstelle eine Karte mit Materialflüssen für eingegebene ID
  output$map <- renderLeaflet({
    map <- leaflet() %>%
      addProviderTiles("OpenStreetMap") %>%
      setView(lng = 10.5, lat = 51.0, zoom = 6)  # Deutschland zentrieren
  
    # Materialfluss für Fahrzeug
    vehicle_color = "blue"
    vehicle_label = paste("Fahrzeug", input$id)
    if (input$id != "" && input$id %in% Fahrzeug_Daten$ID_Fahrzeug) {
    map <- visualize_path(map, selected_vehicle(), vehicle_color, vehicle_label)
    }
    
    stat_labels <- input$stat
    if (is.null(stat_labels)) {
      stat_colors <- NULL
    } else {
      stat_colors <- c("green", "red", "pink")
    }
    if (!is.null(input$stat)) {
      i <- 1
      for (vehicle in stat_vehicle()){
        color <- stat_colors[i] 
        map <- visualize_path(map, vehicle, color, paste(stat_labels[i]))
        i <- i + 1
      }
    }
    
    map <- map %>%
      addLegend(position = "topright", 
                colors = c(vehicle_color, stat_colors[1:length(stat_labels)]), 
                labels = c(vehicle_label, stat_labels),
                title = "Materialstrom-Kategorien")
  
    map
  })
  
  #Erstellen des Boxplots
  output$boxplot <- renderPlot({
    
    #df_rest <- Fahrzeug_Daten %>%
      
      #select()
    vehicle_label <- paste("Fahrzeug", input$id)
    plot_data_vehicle  <- selected_vehicle() %>%
      select(Dist_T1_Motor, Dist_T2_Motor, Dist_T3_Motor, Dist_T4_Motor, Dist_T1_Schaltung, Dist_T2_Schaltung, Dist_T3_Schaltung, Dist_Motor_Fahrzeug, Dist_Schaltung_Fahrzeug, Dist_OEM_Vertrieb) %>%
      pivot_longer(cols = everything(), names_to = "name", values_to = "Distanz")
    
    ggplot() +
      geom_boxplot(data = plot_data_vehicle, aes(x = "Fahrzeug", y = Distanz)) +
      xlab(paste("Fahrzeug", input$id))
      
    
  })
  
  output$table <- renderTable({
    head(Fahrzeug_Daten)
  })
}

shinyApp(ui = ui, server = server)