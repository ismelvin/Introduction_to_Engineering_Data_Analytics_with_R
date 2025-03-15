# Liste der benötigten Pakete
required_packages <- c("shiny", "leaflet", "readr","shinythemes","geosphere","dplyr", "tidyr", "ggplot2", "plotly")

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
  
  
  # Erstelle das Materialflussdiagramm als Sankey-Plot
  # Für diesen Plot wird plotly statt ggplot2 verwendet da ggplot2 kein geom für Sankey-Plots besitzt
  output$sankeyplot <- renderPlotly({
    # Erstelle eine Liste Werke_Output bestehend aus Ortsnamen mit allen Instanzen wo ein Werk ein Bauteil des Fahrzeuges versandt hat
    Werke_Output <- list(
      Fahrzeug_Daten$T3_Schaltung_Werk_ORT, Fahrzeug_Daten$T2_Schaltung_Werk_ORT, Fahrzeug_Daten$T1_Schaltung_Werk_ORT,
      Fahrzeug_Daten$T4_Motor_Werk_ORT, Fahrzeug_Daten$T3_Motor_Werk_ORT, Fahrzeug_Daten$T2_Motor_Werk_ORT, Fahrzeug_Daten$T1_Motor_Werk_ORT,
      Fahrzeug_Daten$ID_Schaltung_Werk_ORT, Fahrzeug_Daten$ID_Motor_Werk_ORT
    )
    # Erstelle eine Liste Werke_Input bestehend aus Ortsnamen mit allen Instanzen wo ein Werk ein Bauteil des Fahrzeuges erhalten hat
    # Da diese Werke für das produzierende Produkt mehrere Bauteile erhalten, werden diese Spalten so oft eingefügt wie das Produkt Teile erhält
    Werke_Input <- list(
      Fahrzeug_Daten$ID_Schaltung_Werk_ORT, Fahrzeug_Daten$ID_Schaltung_Werk_ORT, Fahrzeug_Daten$ID_Schaltung_Werk_ORT,
      Fahrzeug_Daten$ID_Motor_Werk_ORT, Fahrzeug_Daten$ID_Motor_Werk_ORT, Fahrzeug_Daten$ID_Motor_Werk_ORT, Fahrzeug_Daten$ID_Motor_Werk_ORT,
      Fahrzeug_Daten$ID_Fahrzeug_Werk_ORT, Fahrzeug_Daten$ID_Fahrzeug_Werk_ORT
    )

    # Erstelle zwei Vektoren, welche jeweils jeden Wert von der jeweil betrachteten Listen exakt einmal beinhaltet
    unique_output <- unique(unlist(Werke_Output))
    unique_input <-unique(unlist(Werke_Input))
    
    # Erstelle einen Vektoren, welche jeden Wert von der beiden betrachteten Listen exakt einmal beinhaltet
    unique_vals <- unique(c(unlist(Werke_Output), unlist(Werke_Input)))
    
    # Nutze unique_vals, unique_output und unique_input um jedem Werk eine Farbe zuzuordnen.
    # Blau für Tier1-Werke
    # Hellblau für Tier2-Werke
    # Dunkelblau für Tier3-Werke
    unique_color <- vector()
    for (e in unique_vals) {
      if ((e %in% unique_input) & (e %in% unique_output)){
        unique_color <- append(unique_color, "blue")
      } else if (e %in% unique_input) {
        unique_color <- append(unique_color, "darkblue")
      } else {
        unique_color <- append(unique_color, "lightblue")
      }
    }
    
    # Nutze unique_vals um eine Funktion zu erhalten, welche jedem Werk einen Index zu weist
    assign_numbers <- function(lst) {
      return(lapply(lst, function(x) match(x, unique_vals) -1))
    }
    
    # Nutze die Funktion assign_numbers() um die Ortsnamen in Werke_Input und Werke_Output
    # mit dem Werkindizes zu ersetzen
    Werke_Input <- unlist(assign_numbers(Werke_Input))
    Werke_Output <- unlist(assign_numbers(Werke_Output))
    
    # Erstelle ein Dataframe aus beiden Spalten und zähle wie oft jede Zeile vorkommt
    df <- data.frame(Werke_Output, Werke_Input) %>% count(Werke_Output, Werke_Input)
    
    # Teile das Data Frame wieder auf
    # die neue Spalte welche durch count entsteht gibt an wieviele Teile von Werk A nach Werk B geliefert wurden
    Werke_Input <- df$Werke_Input
    Werke_Output <- df$Werke_Output
    Werke_count <- df$n
    
    # Entferne das nicht mehr benötigt Dataframe
    df <- NULL
    
    # Definiere die x- und y-Koordinaten der Werke im Plot um eine übersichtliche Grafik zu schaffen
    x_pos = c(0, 0, 0, 0, 0.3, 0.3, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0.6, 0.6, 0.6, 0.6, 0.6, 0.6, 0.3, 0.3, 1, 1, 1, 1)
    y_pos = c(0.95, 1, 0.9, 0.875, 0.8, 0.73, 0.85, 0.2, 0.075, 0.05, 0, 0.175, 0.5, 0.3, 0.35, 0.25, 0.5, 0.475, 0.1, 0.2, 0.25, 0.3, 0.35, 0.4, 1, 0.9, 0.7, 0.6, 0.5, 0.4)
  
    # Erstelle die Logik vom Plot
    fig <- plot_ly(
      # Definiere das es ein Sankey-Plot ist
      type = "sankey",
      # Orientiere es horiental damit das Diagramm leichter zu lesen ist
      orientation = "h",
      
      # Definiere alle Knoten (Werke) im Diagramm
      node = list(
        # Definiere die oben erstellten Label
        label = as.vector(unique_vals),
        # Definiere die oben erstellten Farben
        color = unique_color,
        # Definiere die oben erstellten Positionen
        x = x_pos,
        y = y_pos,
        # Definiere den mindest Abstand zwischen den Knoten
        pad = 10,
        # Definiere die Breite der Knoten
        thickness = 5,
        # Definiere den Rahmen der Knoten
        line = list(
          color = "black",
          width = 1
        )
      ),
      
      # Definiere die Verbindungen zwischen den Knoten
      link = list(
        # Definiere ausliefernde Werke
        source = Werke_Output,
        # Definiere erhaltende Werke
        target = Werke_Input,
        # Definiere wie viel Transport vom source-Knoten zum target-Knoten erfolgt
        value = Werke_count,
        # Definiere die Farbe der Pfade
        color = rep("rgba(150, 150, 150, 0.25)", length(Werke_Output))
      )
    )
    
    # Erstelle das umliegende Layout des Plot
    fig <- fig %>% layout(
      title = "Materialfluss von Bauteihersteller zu OEM-Werk",
      font = list(size = 10)
    )
    
    # Gebe den Plot zurück
    fig
  })
  

  output$table <- renderTable({
    head(Fahrzeug_Daten)
  })
}

shinyApp(ui = ui, server = server)