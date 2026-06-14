setwd("C://Users//Krystian//Desktop//pdu")

df1 <- read.csv("JC-202301-citibike-tripdata.csv", check.names = FALSE)
df2 <- read.csv("JC-202302-citibike-tripdata.csv", check.names = FALSE)
df3 <- read.csv("JC-202303-citibike-tripdata.csv", check.names = FALSE)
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

write.csv(zapelnione_stacje, "Zapelnione_Stacje_Krystian.csv", row.names = FALSE)
write.csv(puste_stacje, "Puste_Stacje_Krystian.csv", row.names = FALSE)
