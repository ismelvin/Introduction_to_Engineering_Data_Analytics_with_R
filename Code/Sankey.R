# Liste der benötigten Pakete
required_packages <- c("shiny", "leaflet", "readr","shinythemes","geosphere","dplyr", "tidyr", "ggplot2", "plotly", "sfo")

# Überprüfen und installieren (falls notwendig)
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

path <- file.path(getwd(), "Finaler_datensatz_Gruppe_14.csv")
Fahrzeug_Daten <- read_delim(path, ";", col_names = TRUE)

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

value_nodes <- rep(3, length(Werke_Output))

unique_vals <- unique(c(unlist(Werke_Output), unlist(Werke_Input)))

assign_numbers <- function(lst) {
  return(lapply(lst, function(x) match(x, unique_vals) -1))
}

#print(unique_vals)
#print(Werke_Input)
#print(Werke_Output)
#print(unique(unlist(Werke_Input)))
#print(unique(unlist(Werke_Output)))

Werke_Input <- unlist(assign_numbers(Werke_Input))
Werke_Output <- unlist(assign_numbers(Werke_Output))

#print(unique(unlist(Werke_Input)))
#print(unique(unlist(Werke_Output)))

df <- data.frame(Werke_Output, Werke_Input) %>% count(Werke_Output, Werke_Input)


Werke_Input <- df$Werke_Input
Werke_Output <- df$Werke_Output
Werke_count <- df$n


fig <- plot_ly(
  type = "sankey",
  orientation = "h",
  
  node = list(
    label = as.vector(unique_vals),
    color = rep("blue", length(unique_vals)),
    pad = 3,
    thickness = 3,
    line = list(
      color = "black",
      width = 0.25
    )
  ),
  
  link = list(
    source = Werke_Output,
    target = Werke_Input,
    value = Werke_count
  )
)


fig <- fig %>% layout(
  title = "Materialfluss von Bauteihersteller zu OEM-Werk",
  font = list(size = 10)
)

fig