df1 <- read.csv("JC-201906-citibike-tripdata.csv", stringsAsFactors = FALSE)
df2 <- read.csv("JC-201907-citibike-tripdata.csv", stringsAsFactors = FALSE)
df3 <- read.csv("JC-201908-citibike-tripdata.csv", stringsAsFactors = FALSE)

df <- rbind(df1, df2, df3)


  df <- df[df$gender %in% c(1, 2), ]
df$gender_factor <- factor(df$gender, 
                           levels = c(1, 2), 
                           labels = c("Mężczyźni", "Kobiety"))

df$age <- 2019 - df$birth.year

df <- df[df$age >= 16 & df$age <= 85, ]

df$age_group <- cut(df$age, 
                    breaks = c(-Inf, 30, 50, Inf), 
                    labels = c("Młodzi (16-30)", "Dorośli (31-50)", "Seniorzy (51+)"),
                    ordered_result = TRUE)

df$distance_proxy <- sqrt((df$end.station.latitude - df$start.station.latitude)^2 + 
                            (df$end.station.longitude - df$start.station.longitude)^2)

df <- df[df$distance_proxy > 0, ]

df$speed_proxy <- df$distance_proxy / df$tripduration
df$speed_proxy <- df$speed_proxy * 111 * 3600

predkosc_agregacja <- aggregate(df$speed_proxy, 
                                by = list(Plec = df$gender_factor, Wiek = df$age_group), 
                                FUN = mean)
colnames(predkosc_agregacja)[3] <- "Srednia_Predkosc_km/h"
print(predkosc_agregacja)

df$tripduration_min <- df$tripduration / 60
czas_agregacja <- aggregate(df$tripduration_min, 
                            by = list(Typ = df$usertype, Plec = df$gender_factor), 
                            FUN = median)
colnames(czas_agregacja)[3] <- "Mediana_Czasu_Minuty"
czas_agregacja$Mediana_Czasu_Minuty <- round(czas_agregacja$Mediana_Czasu_Minuty, 1)
print(czas_agregacja)

par(mar = c(5, 5.5, 4, 2) + 0.1)

boxplot(df$age ~ df$gender_factor, 
        main = "Rozkład wieku użytkowników Citi Bike",
        xlab = "Płeć użytkownika",        
        ylab = "Wiek (lata)",
        col = c("lightblue", "pink"),    
        las = 1,                           
        frame.plot = FALSE,                
        outline = FALSE)                    

grid(nx = NA, ny = NULL, col = "lightgray", lty = "dotted")

podzielone_grupy <- split(df$tripduration, df$age_group)
liczba_przejazdow <- sapply(podzielone_grupy, length)
liczba_przejazdow_tys <- liczba_przejazdow / 1000

bp <- barplot(liczba_przejazdow_tys, 
              main = "Liczba przejazdów według grupy wiekowej", 
              xlab = "Grupa wiekowa",
              ylab = "Liczba przejazdów (w tysiącach)", 
              col = c("navy", "violet", "royalblue"), 
              las = 1,
              border = NA,                             
              ylim = c(0, max(liczba_przejazdow_tys) * 1.15)) 

text(x = bp, 
     y = liczba_przejazdow_tys, 
     label = round(liczba_przejazdow_tys, 1), 
     pos = 3,         # pos = 3 oznacza "nad punktem"
     cex = 0.9,       # Wielkość czcionki
     col = "black")

print(predkosc_agregacja)


library(shiny)
library(leaflet)

trasy_all <- aggregate(df$tripduration,
                       by = list(
                         usertype = df$usertype,
                         start_name = df$start.station.name,
                         start_lat = df$start.station.latitude,
                         start_lon = df$start.station.longitude,
                         end_name = df$end.station.name,
                         end_lat = df$end.station.latitude,
                         end_lon = df$end.station.longitude
                       ),
                       FUN = length) 

colnames(trasy_all)[8] <- "liczba_przejazdow"

ui <- fluidPage(
  
  titlePanel("Ulubione trasy rowerzystów w NYC"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      selectInput(inputId = "wybor_uzytkownika",        
                  label = "Wybierz, kogo chcesz sprawdzić:",
                  choices = c("Turyści" = "Customer",       
                              "Stali bywalcy" = "Subscriber"))
    ),
    
    mainPanel(
      
      leafletOutput(outputId = "gotowa_mapa", height = "600px")
      
    )
  )
)


server <- function(input, output) {
  
  output$gotowa_mapa <- renderLeaflet({
    
    tylko_wybrani <- trasy_all[trasy_all$usertype == input$wybor_uzytkownika, ]

    kolejnosc <- order(tylko_wybrani$liczba_przejazdow, decreasing = TRUE)
    posortowane <- tylko_wybrani[kolejnosc, ]
    
    top_10 <- posortowane[1:10, ]
    
    if (input$wybor_uzytkownika == "Customer") {
      kolor_trasy <- "violet" 
    } else {
      kolor_trasy <- "darkcyan" 
    }
    
    moja_mapa <- leaflet()
    moja_mapa <- addProviderTiles(moja_mapa, providers$CartoDB.Positron)
    moja_mapa <- setView(moja_mapa, lng = -73.97, lat = 40.76, zoom = 12)
    
    for (i in 1:10) {
      
      tekst_po_kliknieciu <- paste("Start:", top_10$start_name[i], 
                                   " | Koniec:", top_10$end_name[i], 
                                   " | Przejazdy:", top_10$liczba_przejazdow[i])
      
      moja_mapa <- addPolylines(map = moja_mapa,
                                lat = c(top_10$start_lat[i], top_10$end_lat[i]), 
                                lng = c(top_10$start_lon[i], top_10$end_lon[i]), 
                                color = kolor_trasy,                            
                                weight = 4,                                      
                                popup = tekst_po_kliknieciu)                  
    }
    
    return(moja_mapa)
    
  })
}



write.csv(predkosc_agregacja, file = "Tabela_Predkosc.csv", row.names = FALSE)
write.csv(czas_agregacja, file = "Tabela_Czas.csv", row.names = FALSE)
write.csv(trasy_all, file = "Trasy_Wszystkie.csv", row.names = FALSE)
tabela_wiek <- data.frame(Grupa_Wiekowa = names(liczba_przejazdow), 
                          Liczba_Przejazdow_Tys = liczba_przejazdow_tys)
write.csv(tabela_wiek, file = "Tabela_Wiek_Przejazdy.csv", row.names = FALSE)
dane_do_boxplota <- as.data.frame(boxplot(df$age ~ df$gender_factor, plot = FALSE)$stats)

shinyApp(ui = ui, server = server)
