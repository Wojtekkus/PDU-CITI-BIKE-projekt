setwd("C:/Users/48504/Desktop/pdu")

df1 <- read.csv("202301-citibike-tripdata_1.csv", check.names = FALSE)
df2 <- read.csv("202304-citibike-tripdata_1.csv", check.names = FALSE)
df3 <- read.csv("202307-citibike-tripdata_1.csv", check.names = FALSE)
data <- rbind(df1,df2,df3)

library(dplyr)


starty <- data %>%
  group_by(start_station_name) %>%
  summarise(wyjazdy = n()) %>%
  rename(stacja = start_station_name)

konce <- data %>%
  group_by(end_station_name) %>%
  summarise(przyjazdy = n()) %>%
  rename(stacja = end_station_name)

bilans <- merge(starty, konce, by = "stacja", all = TRUE)

bilans$wyjazdy[is.na(bilans$wyjazdy)] <- 0
bilans$przyjazdy[is.na(bilans$przyjazdy)] <- 0

bilans$nadwyzka <- bilans$przyjazdy - bilans$wyjazdy
bilans$deficyt <- bilans$wyjazdy - bilans$przyjazdy
zapelnione_stacje <- bilans %>%
  filter(stacja != "", !is.na(stacja)) %>%
  arrange(desc(nadwyzka)) %>%
  head(10) %>%
  arrange(nadwyzka)
puste_stacje <- bilans %>%
  filter(stacja != "",!is.na(stacja)) %>%
  arrange(desc(deficyt)) %>%
  head(10) %>%
  arrange(deficyt)
?par
par(mar = c(5, 15, 4, 2))
barplot(
  zapelnione_stacje$nadwyzka, 
  names.arg = zapelnione_stacje$stacja, 
  las = 1,              
  horiz = TRUE,         
  col = "#3182bd",      
  main = "Top 10 zapełnionych stacji (nadwyżka rowerów)",
  xlab = "Liczba rowerów do wywiezienia",
  cex.names = 0.8
)
#najwięcej - 8 Ave & W 33 St
#stacja znajduje się obok Penn Station w okolicy komercyjnej - Nowojorczycy przyjeżdzają na stację rowerem, a z niej odjeżdzają pociągiem na przedmieścia.
par(mar = c(5, 15, 4, 2))
barplot(
  puste_stacje$deficyt, 
  names.arg = puste_stacje$stacja, 
  las = 1, horiz = TRUE, 
  col = "#e34a33",
  main = "Top 10 pustych stacji (deficyt rowerów)",
  xlab = "Liczba brakujących rowerów",
  cex.names = 0.8
)
#najwięcej - W 43 St & 10 Ave
#stacja w Hell's Kitchen znajduje się obok wieżowców mieszkalnych - rano mieszkańcy biorą rower i jadą do pracy