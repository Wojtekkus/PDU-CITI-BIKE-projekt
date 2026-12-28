df1 <- read.csv("JC-202301-citibike-tripdata.csv", check.names = FALSE)
df2 <- read.csv("JC-202304-citibike-tripdata.csv", check.names = FALSE)
df3 <- read.csv("JC-202307-citibike-tripdata.csv", check.names = FALSE)

df_all <- rbind(df1, df2, df3)
df_all$date <- as.Date(df_all$started_at)

library(dplyr)
df_agg_dplyr <- df_all %>%
  group_by(date) %>%
  summarise(
    popyt = n(), 
    .groups = "drop") %>%
  arrange(date)
head(df_agg_dplyr)

df_agg_dplyr$dzien_tyg <- strftime(df_agg_dplyr$date, "%u")
df_agg_dplyr$czy_weekend <- df_agg_dplyr$dzien_tyg %in% c("6", "7") #czy weekend
url_pogoda <- "https://archive-api.open-meteo.com/v1/archive?latitude=40.7128&longitude=-74.0060&start_date=2023-01-01&end_date=2023-07-31&daily=temperature_2m_mean,precipitation_sum&timezone=America%2FNew_York&format=csv"
pogoda_nyc <- read.csv(url_pogoda, skip = 3) #3 parametry niepotrzebne
names(pogoda_nyc) <- c("date", "temperatura_avg", "opady_mm")
pogoda_nyc$date <- as.Date(pogoda_nyc$date)

#czy pada czy nie (opady < 1 nie wazne)
pogoda_nyc$czy_padalo <- as.integer(pogoda_nyc$opady_mm > 1.0)

df_model <- df_agg_dplyr %>%
  left_join(pogoda_nyc, by = "date")
df_model$licznik_dni <- as.numeric(difftime(df_model$date, min(df_model$date), units = "days"))
head(df_model)


?lm
#linear model
regresja_liniowa <- lm(popyt ~ licznik_dni + czy_weekend + temperatura_avg + czy_padalo, data = df_model)
regresja_liniowa

df_model$prognoza <- predict(regresja_liniowa, df_model)
head(df_model)

plot(df_model$date, df_model$popyt, 
     type = "l", 
     col = "darkgray", 
     lwd = 2, 
     xlab = "Miesiące 2023", 
     ylab = "Popyt", 
     main = "Analiza Predykcyjna",
     las = 1)


lines(df_model$date, df_model$prognoza, 
      col = adjustcolor("red", alpha.f = 0.6), 
      lwd = 2)

legend("topleft", 
       legend = c("Rzeczywisty popyt", "Prognoza modelu"),
       col = c("darkgray", adjustcolor("red", alpha.f = 0.6)),
       lwd = c(2, 2), 
       bty = "n")


nrow(df_all)       # liczba przejazdów
nrow(df_model)     # liczba dni
summary(regresja_liniowa)$r.squared

# walidacja krzyżowa: 5 grup dni, każda raz jest zbiorem testowym
set.seed(1)
grupa <- sample(rep(1:5, length.out = nrow(df_model)))
df_model$prognoza_cv <- NA
for (k in 1:5) {
  m <- lm(popyt ~ licznik_dni + czy_weekend + temperatura_avg + czy_padalo,
          data = df_model[grupa != k, ])
  df_model$prognoza_cv[grupa == k] <- predict(m, df_model[grupa == k, ])
}
mean(abs(df_model$popyt - df_model$prognoza_cv))      # średni błąd (MAE)
mean(abs(df_model$popyt - mean(df_model$popyt)))      # błąd, gdyby zawsze podawać średnią
mean(df_model$popyt)                                  # średnia liczba przejazdów dziennie

