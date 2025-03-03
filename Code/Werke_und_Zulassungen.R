# Lädt Packete
library(readr)
library(tidyverse)

# Deklariere Pfade
path0 <- file.path(getwd(), "Erstellte_Daten", "Fahrzeuge", "Fahrzeuge_2015_Whole.csv")
path1 <- file.path(getwd(), "Data", "Zulassungen", "Zulassungen_alle_Fahrzeuge.csv")
path2 <- file.path(getwd(), "Data", "Geodaten", "Geodaten_Gemeinden_v1.2_2017-08-22_TrR.csv")

print(path1)

path1 <- "C:/Users/jorda/Documents/IDA/case-study/Data/Zulassungen/Zulassungen_alle_Fahrzeuge.csv"
path1 <- "C:/Users/jorda/Documents/IDA/case-study/Data/Zulassungen/Zulassungen_alle_Fahrzeuge.csv"

# Lade Datensätze
Fahrzeuge <- read_delim(path0, ";", col_names = TRUE)
Zulassungen <- read_delim(path1, ";", col_names = TRUE)

# Zulassungsorte hinzufügen
Fahrzeuge <- Fahrzeuge %>%
  left_join(Zulassungen, by = c("ID_Fahrzeug" = "IDNummer"))
Fahrzeuge$...1 <- NULL
Fahrzeuge$Zulassung <- NULL
