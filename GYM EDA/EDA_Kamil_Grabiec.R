install.packages("gapminder")
install.packages("dplyr")
install.packages("ggplot2")
install.packages("ggcorrplot")
library(gapminder)
library(dplyr)
library(ggplot2)

#W mojej analizie bede skupiał sie jedynie na wpływie róznego typu treningu na wygląd sylwetki, usuwam wiec kolumny które w mojej ocenie nie są istotnymi parametrami 
kolumny_do_usuniecia <- c("Max_BPM", "Avg_BPM", "Resting_BPM", "Water_Intake", "Calories_Burned", "Session_Duration")
gym_members_exercise_tracking <- gym_members_exercise_tracking[, !(names(gym_members_exercise_tracking) %in% kolumny_do_usuniecia)]

head(gym_members_exercise_tracking)
summary(gym_members_exercise_tracking)



#opis danych
#Player_Age - wiek gracza w latach
#Player_Weight - waga gracza w kilogramach
#Player_Height - wzrost gracza w centymetrach
#Previous_Injuries - zero jedynkowy wspołczynik czy gracz miał wcześniej kontuzje (1) lub nie miał kontuzji(0)
#Training_Intensity - liczba od 0 do 1 określająca intestywność treningów 
#Recovery_Time - liczba dni potrzebnych do wyleczenia kontuzji
#Likelihood_of_Injury - zero jedynkowy wspołczynik czy zawodnik w przyszłości dozna kolejnej koztuzji

#Rokład płci oraz typów treningu 
ggplot(gym_members_exercise_tracking, aes(x = "", fill = Gender)) +
  geom_bar(width = 1, stat = "count") +
  coord_polar("y", start = 0) +
  labs(title = "Rozkład płci", fill = "płeć") +
  theme_void() +
  theme(legend.position = "right")

#Rozkład typu treningów
ggplot(gym_members_exercise_tracking, aes(x = "", fill = Workout_Type)) +
  geom_bar(width = 1, stat = "count") +
  coord_polar("y", start = 0) +
  labs(title = "Rozkład typu treningu", fill = "Typ treningu") +
  theme_void() +
  theme(legend.position = "right")



#stworzenie nowej zmieniej BMI
beztłuszowa_masa <- gym_members_exercise_tracking$Weight * (1 - (gym_members_exercise_tracking$Fat_Percentage/100))
FFMI <- beztłuszowa_masa / (gym_members_exercise_tracking$Height)^2
FFMI_znormalizowane <- FFMI + 6.1 * (1.8 - gym_members_exercise_tracking$Height)

gym_members_exercise_tracking1 <- gym_members_exercise_tracking %>%
  mutate(FFMI = FFMI_znormalizowane)
head(gym_members_exercise_tracking1)

#Rozkład FFMI w wsród badanych sportwców 
gym_members_exercise_tracking1$Experience_Level_grupa <- factor(
  gym_members_exercise_tracking1$Experience_Level,
  levels = c(1, 2, 3),  # Kolejność wartości
  labels = c("początkujący", "średnio zaawansowany", "zaawansowany"))
  
ggplot(gym_members_exercise_tracking1, aes(x = Experience_Level_grupa)) +
  geom_bar(color = "black", fill = "skyblue") +
  labs(title = "Rozkład BMI wśród zawodników", x = "Kategoria BMI", y = "Liczba zawodników") +
  theme_minimal()

#sprawdzenie koleracji miedzy współczynikami 
dane_numeryczne <- gym_members_exercise_tracking[, sapply(gym_members_exercise_tracking, is.numeric)]
str(dane_numeryczne)
library(ggcorrplot)
macierz_korelacji <- cor(dane_numeryczne, use = "complete.obs")
ggcorrplot(macierz_korelacji, lab = TRUE, colors = c("red", "white", "blue"))

#sprawdzenie zależności miedzy typem treningu a FFMI
ggplot(gym_members_exercise_tracking, aes(x = Workout_Type, y = FFMI, fill = Workout_Type)) +
  geom_boxplot() +
  labs(title = "Porównanie FFMI dla różnych typów treningu", x = "Typ Treningu", y = "FFMI") +
  theme_minimal()


Rozkład 
```{r}
ggplot(gym_members_exercise_tracking, aes(x = Experience_Level, y = Fat_Percentage, color = Gender)) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.6) +
  labs(
    title = "Różnice w Fat_Percentage w zależności od płci i poziomu zaawansowania",
    x = "Poziom zaawansowania",
    y = "Procent tkanki tłuszczowej (%)",
    color = "Płeć"
  ) +
  theme_minimal()
```

```{r}
gym_members_exercise_tracking$Age_Group <- cut(
  gym_members_exercise_tracking$Age,
  breaks = c(17, 25, 35, 45, 70), # Przedziały wiekowe
  labels = c("17-25", "26-35", "36-45", "46-70"),
  right = TRUE
)

# Wykres liczby sportowców w każdej grupie wiekowej
ggplot(gym_members_exercise_tracking, aes(x = Age_Group)) +
  geom_bar(fill = "skyblue", color = "black") +
  labs(
    title = "Liczba sportowców w różnych grupach wiekowych",
    x = "Grupa wiekowa",
    y = "Liczba osób"
  ) +
  theme_minimal()


```




### Rozkład wieku osób na siłowni 
```{r}
ggplot(gym_members_exercise_tracking1, aes(Age, BMI)) +
  geom_point()
```
