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

czarne_dziury <- bilans %>%
  filter(stacja != "", !is.na(stacja)) %>%
  arrange(desc(nadwyzka)) %>%
  head(10)

?par
par(mar = c(5, 15, 4, 2))
barplot(
  czarne_dziury$nadwyzka, 
  names.arg = czarne_dziury$stacja, 
  las = 1,              
  horiz = TRUE,         
  col = "#3182bd",      
  main = "Top 10 Czarnych Dziur",
  xlab = "Liczba rowerów do wywiezienia",
  cex.names = 0.8
)
