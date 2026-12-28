# Automotive Supply Chain Case Study (R / Shiny)

A group project developed as part of the 6 ECTS module Introduction to Engineering Data Analytics with R at the Technische Universität Berlin (Winter Semester 2024/25). The case study comprises data analysis in R for a fictitious automotive manufacturer and its supply chain.

> **Note:** The course datasets and the final merged dataset (`Finaler_Datensatz_Gruppe_14.csv`) are not included because of their size. The `Data` and `Erstellte_Daten` folders are kept as empty placeholders (via `.gitkeep`), so the code cannot be run end to end from this repository alone.

## The task

In the scenario, a fictitious car manufacturer ("OEM1") wants a sustainability certificate and needs to know how far its vehicles, and everything built into them, travel before reaching the customer. The route runs from part suppliers to component suppliers, to the OEM plant, to a distribution centre in the state capital, and finally to the customer.

The analysis is limited to vehicles produced in 2015, their engines and transmissions, and the parts in those components.

The case study includes:

- **A tidy dataset** combining production, bill-of-materials, registration and geographic data (`Finaler_Datensatz_Gruppe_14.csv`)
- **A Shiny app** with:
  - an interactive map of Germany showing straight-line material flows, searchable by vehicle ID
  - the longest, shortest and median total routes
  - interactive box plots comparing distances by vehicle type, component and part
  - a diagram of the material flow from part manufacturer to OEM
  - a table of the underlying data
- **R Markdown reports** documenting the analysis

A second set of general tasks included modelling the distribution of logistics delays for one component (K7), along with data queries and questions on database design.

## Data overview

| Category | Files | Contents |
|---|---|---|
| Parts (`Einzelteile`) | 38 CSV/TXT | Part ID, manufacturer, plant, production date, failure information. Delimiters vary between TXT files. |
| Components (`Komponente`) | 32, mostly CSV | Component production data and bills of materials linking components to parts |
| Vehicles (`Fahrzeug`) | 10 | Vehicle production data, bills of materials and a failure analysis |
| Geodata (`Geodaten`) | 4 CSV, 1 Excel | Postcodes, municipalities and plant locations with coordinates, plus climate zones |
| Registrations (`Zulassung`) | 1 | Vehicle ID, municipality and registration date |
| Logistics delay (`Logistikverzug`) | 2 CSV | Goods receipt dates, manufacturer, plant and failure flag |

IDs encode the item type, manufacturer, plant and serial number. For example, `1-201-2011-3` is the third part of type T1 made by manufacturer 201 in plant 2011.

## Technologies

- [R](https://cran.r-project.org/)
- [RStudio](https://posit.co/download/rstudio-desktop/)
- [tidyverse](https://www.tidyverse.org/)
- [Shiny](https://shiny.posit.co/)
- [R Markdown](https://rmarkdown.rstudio.com/)
- [tidyverse style guide](https://style.tidyverse.org/).

---

*University coursework – Technische Universität Berlin, Winter Semester 2024/25.*
