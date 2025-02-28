# Lädt Packete
library(readr)
library(lubridate)
library(tidyverse)

# Relative Pfade
# Hier werden alle Pfade definiert. getwd() holt den Pfad zum Projektordner (wenn es über das Projekt geöffnet wird.)
path0 <- file.path(getwd(), "Erstellte_Daten", "Fahrzeuge", "Fahrzeuge_2015_Bestandteile.csv")
path1 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K1BE1.csv")
path2 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K1BE2.csv")
path3 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K1DI1.csv")
path4 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K1DI2.csv")
path5 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K2LE1.csv")
path6 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K2LE2.csv")
path7 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K2ST1.csv")
path8 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K2ST2.csv")
path9 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K3AG1.csv")
path10 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K3AG2.csv")
path11 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K3SG1.csv")
path12 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K3SG2.csv")
path13 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K4.csv")
path14 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K5.csv")
path15 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K6.csv")
path16 <- file.path(getwd(), "Data", "Komponente", "Bestandteile_Komponente_K7.csv")

# Lädt die Datei welche die Fahrzeug Info beinhaltet und speichert diese als Dataframe
Fahrzeuge_2015 <- read_delim(path0, ";", col_names = TRUE) 

# Definiert neue Spaltennamen für Dataframe zur spätere verwendung
new_col_names <- c("X1", "T1", "T2", "T3", "T4", "ID_Bestandeil")

# Lädt die ganzen Bestandteildatein
Bestandeile_K1BE1 <- read_delim(path1, ";", col_names = TRUE)
Bestandeile_K1BE2 <- read_delim(path2, ";", col_names = TRUE)
Bestandeile_K1DI1 <- read_delim(path3, ";", col_names = TRUE)
Bestandeile_K1DI2 <- read_delim(path4, ";", col_names = TRUE)
Bestandeile_K2LE1 <- read_delim(path5, ";", col_names = TRUE)
Bestandeile_K2LE2 <- read_delim(path6, ";", col_names = TRUE)
Bestandeile_K2ST1 <- read_delim(path7, ";", col_names = TRUE)
Bestandeile_K2ST2 <- read_delim(path8, ";", col_names = TRUE)
Bestandeile_K3AG1 <- read_delim(path9, ";", col_names = TRUE)
Bestandeile_K3AG2 <- read_delim(path10, ";", col_names = TRUE)
Bestandeile_K3SG1 <- read_delim(path11, ";", col_names = TRUE)
Bestandeile_K3SG2 <- read_delim(path12, ";", col_names = TRUE)
Bestandeile_K4 <- read_delim(path13, ";", col_names = TRUE)
Bestandeile_K5 <- read_delim(path14, ";", col_names = TRUE)
Bestandeile_K6 <- read_delim(path15, ";", col_names = TRUE)
Bestandeile_K7 <- read_delim(path16, ";", col_names = TRUE)


# Weißt den Dataframes neue Spaltennamen zu
colnames(Bestandeile_K1BE1) <- new_col_names
colnames(Bestandeile_K1BE2) <- new_col_names
colnames(Bestandeile_K1DI1) <- new_col_names
colnames(Bestandeile_K1DI2) <- new_col_names
colnames(Bestandeile_K2LE1) <- new_col_names
colnames(Bestandeile_K2LE2) <- new_col_names
colnames(Bestandeile_K2ST1) <- new_col_names
colnames(Bestandeile_K2ST2) <- new_col_names
colnames(Bestandeile_K3AG1) <- new_col_names
colnames(Bestandeile_K3AG2) <- new_col_names
colnames(Bestandeile_K3SG1) <- new_col_names
colnames(Bestandeile_K3SG2) <- new_col_names
colnames(Bestandeile_K4) <- new_col_names
colnames(Bestandeile_K5) <- new_col_names
colnames(Bestandeile_K6) <- new_col_names
colnames(Bestandeile_K7) <- new_col_names


# Fügt alle Dataframes zu einem zusammen.
# Funktioniert nicht weil es eine unterschiedliche ANzahl an Spalten gibt.
Bestandteile <- union(Bestandeile_K1BE1, Bestandeile_K1BE2)
Bestandteile <- union(Bestandteile, Bestandeile_K1DI1)
Bestandteile <- union(Bestandteile, Bestandeile_K1DI2)
Bestandteile <- union(Bestandteile, Bestandeile_K2LE1)
Bestandteile <- union(Bestandteile, Bestandeile_K2LE2)
Bestandteile <- union(Bestandteile, Bestandeile_K2ST1)
Bestandteile <- union(Bestandteile, Bestandeile_K2ST2)
Bestandteile <- union(Bestandteile, Bestandeile_K3AG1)
Bestandteile <- union(Bestandteile, Bestandeile_K3AG2)
Bestandteile <- union(Bestandteile, Bestandeile_K3SG1)
Bestandteile <- union(Bestandteile, Bestandeile_K3SG2)
Bestandteile <- union(Bestandteile, Bestandeile_K4)
Bestandteile <- union(Bestandteile, Bestandeile_K5)
Bestandteile <- union(Bestandteile, Bestandeile_K6)
Bestandteile <- union(Bestandteile, Bestandeile_K7)



