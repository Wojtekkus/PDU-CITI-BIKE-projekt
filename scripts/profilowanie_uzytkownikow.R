df1 <- read.csv("dane/JC-201906-citibike-tripdata.csv", stringsAsFactors = FALSE)
df2 <- read.csv("dane/JC-201907-citibike-tripdata.csv", stringsAsFactors = FALSE)
df3 <- read.csv("dane/JC-201908-citibike-tripdata.csv", stringsAsFactors = FALSE)

df <- rbind(df1, df2, df3)

df <- df[df$gender %in% c(1, 2), ]
df$gender_factor <- factor(df$gender, 
                           levels = c(1, 2), 
                           labels = c("Mężczyźni", "Kobiety"))

df$age <- 2019 - df$birth.year

# Usuwam błędne dane (np. ludzi mających > 100 lat - zdarzają się roczniki 1890)
df <- df[df$age >= 16 & df$age <= 85, ]

df$age_group <- cut(df$age, 
                    breaks = c(-Inf, 30, 50, Inf), 
                    labels = c("Młodzi (16-30)", "Dorośli (31-50)", "Seniorzy (51+)"),
                    ordered_result = TRUE)

df$distance_proxy <- sqrt((df$end.station.latitude - df$start.station.latitude)^2 + 
                            (df$end.station.longitude - df$start.station.longitude)^2)

# Odrzucamy przejazdy "w miejscu" (start i koniec na tej samej stacji), 
# żeby nie zepsuły średniej prędkości
df <- df[df$distance_proxy > 0, ]

df$speed_proxy <- df$distance_proxy / df$tripduration
df$speed_proxy <- df$speed_proxy * 111 * 3600

# Hipoteza: Czy mężczyźni jeżdżą średnio szybciej (wyższa prędkość) i dłuższe trasy niż kobiety,
# i czy zależy to od grupy wiekowej?

# Średnia prędkość w zależności od płci i grupy wiekowej
predkosc_agregacja <- aggregate(df$speed_proxy, 
                                by = list(Plec = df$gender_factor, Wiek = df$age_group), 
                                FUN = mean)
colnames(predkosc_agregacja)[3] <- "Srednia_Predkosc_km/h"
print(predkosc_agregacja)

# Czas trwania przejazdu w zależności od typu użytkownika i płci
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
