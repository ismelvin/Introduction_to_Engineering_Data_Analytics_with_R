# Liste der benötigten Pakete
required_packages <- c("shiny", "leaflet", "readr","shinythemes","geosphere","dplyr", "tidyr", "ggplot2", "plotly")

# Überprüfen und installieren (falls notwendig)
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

path <- file.path(getwd(), "Finaler_datensatz_Gruppe_14.csv")
Fahrzeug_Daten <- read_delim(path, ";", col_names = TRUE)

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
  #shinythemes::themeSelector(),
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
      plotlyOutput("sankeyplot"),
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
    
    plot_ebenen <- c()
    if("Einzelteilwerk zu Komponentenwerk" %in% input$ebenen){
      plot_ebenen <- c(plot_ebenen, "Dist_Teile")
    }
    if("Komponentenwerk zu OEM" %in% input$ebenen){
      plot_ebenen <- c(plot_ebenen, "Dist_Komponenten")
    }
    if("OEM zu Verteilerzentrum" %in% input$ebenen){
      plot_ebenen <- c(plot_ebenen, "Dist_OEM_Vertrieb")
    }
    
    if (length(plot_ebenen) == 0) {
      return(ggplot() + theme_void() + ggtitle("Keine Ebenen ausgewählt"))
    }
    
    print("Ausgewählte Ebenen:")
    print(plot_ebenen)
    
    
    plot_data  <- Fahrzeug_Daten %>%
      select(Typ, all_of(plot_ebenen)) %>%
      pivot_longer(cols = all_of(plot_ebenen), names_to = "Ebene", values_to = "Distanz") 
        
    
    print("Struktur von plot_data nach pivot_longer():")
    print(tail(plot_data))
    
    ggplot(data = plot_data, aes(x = as.factor(Typ), y = Distanz)) +
      geom_boxplot()
  })
  
  
  
  
  
  
  output$sankeyplot <- renderPlotly({
    # Mit plotly das ggplot nen extra Packet aus einem Github benötigt
    
    #------------------------------------------------
    
    # Aktueller Code ist in der Datei Sankey weil ich dort die Variablen und Df genauer betrachten kann
    # um herauszufinden was schief läuft
    
    #------------------------------------------------
    
    Werke_Output <- list(
      Fahrzeug_Daten$T3_Schaltung_Werk_ORT, Fahrzeug_Daten$T2_Schaltung_Werk_ORT, Fahrzeug_Daten$T1_Schaltung_Werk_ORT,
      Fahrzeug_Daten$T4_Motor_Werk_ORT, Fahrzeug_Daten$T3_Motor_Werk_ORT, Fahrzeug_Daten$T2_Motor_Werk_ORT, Fahrzeug_Daten$T1_Motor_Werk_ORT,
      Fahrzeug_Daten$ID_Schaltung_Werk_ORT, Fahrzeug_Daten$ID_Motor_Werk_ORT
    )
    
    Werke_Input <- list(
      Fahrzeug_Daten$ID_Schaltung_Werk_ORT, Fahrzeug_Daten$ID_Schaltung_Werk_ORT, Fahrzeug_Daten$ID_Schaltung_Werk_ORT,
      Fahrzeug_Daten$ID_Motor_Werk_ORT, Fahrzeug_Daten$ID_Motor_Werk_ORT, Fahrzeug_Daten$ID_Motor_Werk_ORT, Fahrzeug_Daten$ID_Motor_Werk_ORT,
      Fahrzeug_Daten$ID_Fahrzeug_Werk_ORT, Fahrzeug_Daten$ID_Fahrzeug_Werk_ORT
    )
    
    value_nodes <- rep(5, length(Werke_Output))
    
    unique_vals <- unique(c(unlist(Werke_Output), unlist(Werke_Input)))
    
    assign_numbers <- function(lst) {
      return(lapply(lst, function(x) match(x, unique_vals) -1))
    }
    
    Werke_Input <- unlist(assign_numbers(Werke_Input))
    Werke_Output <- unlist(assign_numbers(Werke_Output))
    
    max_index <- length(unique_vals) - 1
    if (any(Werke_Output > max_index) | any(Werke_Input > max_index)) {
      print("Ungültige Indizes!")
    }
    
    unused_nodes <- setdiff(0:(length(unique_vals) - 1), c(Werke_Output, Werke_Input))
    if (length(unused_nodes) > 0) {
      print("Unbenutzte Knoten: ")
      print(unique_vals[unused_nodes + 1])
    }
    
    
    
    fig <- plot_ly(
      type = "sankey",
      orientation = "h",
      
      node = list(
        label = as.vector(unique_vals),
        color = rep("blue", length(unique_vals)),
        pad = 5,
        thickness = 10,
        line = list(
          color = "black",
          width = 0.25
        )
      ),
      
      link = list(
        source = Werke_Output,
        target = Werke_Input,
        value = value_nodes
      )
    )
    
    
    fig <- fig %>% layout(
      title = "Materialfluss von Bauteihersteller zu OEM-Werk",
      font = list(
        size = 10
      )
    )
    
    fig
  })
  
  
  
  
  
  
  
  
  output$table <- renderTable({
    head(Fahrzeug_Daten)
  })
}

shinyApp(ui = ui, server = server)