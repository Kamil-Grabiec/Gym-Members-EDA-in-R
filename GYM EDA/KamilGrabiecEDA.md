---
title: "Kamil Grabiec EDA"
output: 
 html_document:
    keep_md: true
    toc: true
    toc_float: true
    number_sections: true
---
<style>
body {
  background-color: #1F1F1F; 
  color: White;              
}

.tocify {
  color: #1F1F1F; 
  background-color: LightGray;
}

.tocify a {
  color: red;            
  text-decoration: none; 
  background-color: LightGray;
  text-align: center;
}

.tocify a:hover {
  color: darkred; 
}
</style>

## Wstęp \



Biblioteki użyte poczas analizy 

``` r
library(gapminder)
library(dplyr)
library(ggplot2)
library(readxl)
library(ggcorrplot)
```

Importuje baze danych do R studio

``` r
gym_members_exercise_tracking <- read_xlsx("gym_members_exercise_tracking.xlsx")
```

W mojej analizie skupiam sie na kwestiach sylwetkowych oraz wieku i preferencji klientów, usuwam wiec kolumny które w mojej ocenie nie bedą mi potrzebne.

``` r
kolumny_do_usuniecia <- c("Max_BPM", "Avg_BPM", "Resting_BPM", "Water_Intake", "Calories_Burned", "Session_Duration")
gym_members_exercise_tracking <- gym_members_exercise_tracking[, !(names(gym_members_exercise_tracking) %in% kolumny_do_usuniecia)]
```

## Wyjaśnienie danych

``` r
head(gym_members_exercise_tracking)
```

```
## # A tibble: 6 × 9
##     Age Gender Weight Height Workout_Type Fat_Percentage Workout_Frequency
##   <dbl> <chr>   <dbl>  <dbl> <chr>                 <dbl>             <dbl>
## 1    56 Male     88.3   1.71 Yoga                   12.6                 4
## 2    46 Female   74.9   1.53 HIIT                   33.9                 4
## 3    32 Female   68.1   1.66 Cardio                 33.4                 4
## 4    25 Male     53.2   1.7  Strength               28.8                 3
## 5    38 Male     46.1   1.79 Strength               29.2                 3
## 6    56 Female   58     1.68 HIIT                   15.5                 5
## # ℹ 2 more variables: Experience_Level <dbl>, BMI <dbl>
```

``` r
summary(gym_members_exercise_tracking)
```

```
##       Age           Gender              Weight           Height     
##  Min.   :18.00   Length:973         Min.   : 40.00   Min.   :1.500  
##  1st Qu.:28.00   Class :character   1st Qu.: 58.10   1st Qu.:1.620  
##  Median :40.00   Mode  :character   Median : 70.00   Median :1.710  
##  Mean   :38.68                      Mean   : 73.85   Mean   :1.723  
##  3rd Qu.:49.00                      3rd Qu.: 86.00   3rd Qu.:1.800  
##  Max.   :59.00                      Max.   :129.90   Max.   :2.000  
##  Workout_Type       Fat_Percentage  Workout_Frequency Experience_Level
##  Length:973         Min.   :10.00   Min.   :2.000     Min.   :1.00    
##  Class :character   1st Qu.:21.30   1st Qu.:3.000     1st Qu.:1.00    
##  Mode  :character   Median :26.20   Median :3.000     Median :2.00    
##                     Mean   :24.98   Mean   :3.322     Mean   :1.81    
##                     3rd Qu.:29.30   3rd Qu.:4.000     3rd Qu.:2.00    
##                     Max.   :35.00   Max.   :5.000     Max.   :3.00    
##       BMI       
##  Min.   :12.32  
##  1st Qu.:20.11  
##  Median :24.16  
##  Mean   :24.91  
##  3rd Qu.:28.56  
##  Max.   :49.84
```

``` r
any(is.na(gym_members_exercise_tracking))
```

```
## [1] FALSE
```

Opis danych: \
Age – Wiek klienta siłowni (w latach) \
Gender – Płeć klienta (mężczyzna, kobieta) \
Weight – Waga klienta siłowni (w kilogramach) \
Height – Wzrost klienta siłowni (w metrach) \
Workout_Type – Typ treningu (np. cardio, yoga, siłowy, HIIT) \
Fat_Percentage – Poziom tkanki tłuszczowej \
Workout_Frequency – Częstotliwość treningów w ciągu tygodnia (dni/tydzień) \
Experience_Level – Poziom zaawansowania (początkujący, średniozaawansowany, zaawansowany) \
BMI – Współczynnik BMI, obliczany na podstawie wzrostu i wagi \

## Analiza danych
### Rozkład płci

``` r
ggplot(gym_members_exercise_tracking, aes(x = "", fill = Gender)) +
  geom_bar(width = 1, stat = "count") +
  coord_polar("y", start = 0) +
  labs(title = "Rozkład płci", fill = "płeć") +
  theme_void() +
  theme(legend.position = "right")
```

![](KamilGrabiecEDA_files/figure-html/unnamed-chunk-4-1.png)<!-- -->
\
\
Przeważającą grupę klientów siłowni stanowią mężczyźni, co może sugerować, że przywiązują większą wagę do swojej sprawności fizycznej niż kobiety.

### Rozkład typów treningu

``` r
ggplot(gym_members_exercise_tracking, aes(x = "", fill = Workout_Type)) +
  geom_bar(width = 1, stat = "count") +
  coord_polar("y", start = 0) +
  labs(title = "Rozkład typu treningu", fill = "Typ treningu") +
  theme_void() +
  theme(legend.position = "right")
```

![](KamilGrabiecEDA_files/figure-html/unnamed-chunk-5-1.png)<!-- -->
\
\
Typy treningów wybierane przez klientów siłowni są rozłożone w miarę równomiernie, przy czym trening siłowy cieszy się niewielką przewagą.

### Rozkład płci w zależności od typu treningu

``` r
ggplot(gym_members_exercise_tracking, aes(x = Workout_Type, fill = Gender)) +
  geom_bar(position = "stack", color = "black") +
  labs(
    title = "Typ treningu i płeć",
    x = "Typ treningu",
    y = "Liczba osób",
    fill = "Płeć"
  ) +
  theme_minimal()
```

![](KamilGrabiecEDA_files/figure-html/unnamed-chunk-6-1.png)<!-- -->
\
\
Nie ma istotnej zależności między typem treningu a płcią osób, które go wybierają.




### Stworzenie zmienej FFMI

``` r
beztłuszowa_masa <- gym_members_exercise_tracking$Weight * (1 - (gym_members_exercise_tracking$Fat_Percentage/100))
FFMI <- beztłuszowa_masa / (gym_members_exercise_tracking$Height)^2
FFMI_znormalizowane <- FFMI + 6.1 * (1.8 - gym_members_exercise_tracking$Height)

gym_members_exercise_tracking1 <- gym_members_exercise_tracking %>%
  mutate(FFMI = FFMI_znormalizowane)
head(gym_members_exercise_tracking1)
```

```
## # A tibble: 6 × 10
##     Age Gender Weight Height Workout_Type Fat_Percentage Workout_Frequency
##   <dbl> <chr>   <dbl>  <dbl> <chr>                 <dbl>             <dbl>
## 1    56 Male     88.3   1.71 Yoga                   12.6                 4
## 2    46 Female   74.9   1.53 HIIT                   33.9                 4
## 3    32 Female   68.1   1.66 Cardio                 33.4                 4
## 4    25 Male     53.2   1.7  Strength               28.8                 3
## 5    38 Male     46.1   1.79 Strength               29.2                 3
## 6    56 Female   58     1.68 HIIT                   15.5                 5
## # ℹ 3 more variables: Experience_Level <dbl>, BMI <dbl>, FFMI <dbl>
```
FFMI – indeks beztłuszczowej masy ciała, który opisuje ilość masy mięśniowej w stosunku do wagi i wzrostu. Jest to wskaźnik bardziej precyzyjny niż BMI, szczególnie w przypadku osób o wyższej kondycji fizycznej i większej masie mięśniowej.

### Rozkład FFMI wsród badanych klientów

``` r
ggplot(gym_members_exercise_tracking, aes(x = FFMI)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 1, fill = "skyblue", color = "black") +
  geom_density(color = "black", linewidth = 1.2) +
  labs(
    title = "Rozkład FFMI wśród klientów",
    x = "FFMI",
    y = "Gęstość"
  ) +
  theme_minimal()
```

![](KamilGrabiecEDA_files/figure-html/unnamed-chunk-8-1.png)<!-- -->
\
\
Widać, że przeważająca większość klientów siłowni mieści się w średnim zakresie dla współczynnika FFMI. Ciekawym zjawiskiem są jednak przypadki, w których FFMI przekracza wartość 28. Tak wysoki wynik może sugerować stosowanie sterydów anabolicznych lub występowanie rzadkich zaburzeń genetycznych, które blokują produkcję miostatyny

### Rozkład poziomu zaawansowania

``` r
gym_members_exercise_tracking1$Experience_Level_grupa <- factor(
  gym_members_exercise_tracking1$Experience_Level,
  levels = c(1, 2, 3), 
  labels = c("początkujący", "średnio zaawansowany", "zaawansowany"))
  
ggplot(gym_members_exercise_tracking1, aes(x = Experience_Level_grupa)) +
  geom_bar(color = "black", fill = "skyblue") +
  labs(title = "Rozkład poziomu zaawansowania", x = "Poziom zaawanasowania", y = "Liczba klientów") +
  theme_minimal()
```

![](KamilGrabiecEDA_files/figure-html/unnamed-chunk-9-1.png)<!-- -->
\ 
\
Jak widać na wykresie, największą grupę klientów siłowni stanowią osoby o średniozaawansowanym poziomie, podczas gdy najmniej osób znajduje się w kategorii zaawansowanej.

### Koleracja miedzy danymi

``` r
dane_numeryczne <- gym_members_exercise_tracking1[, sapply(gym_members_exercise_tracking1, is.numeric)]
macierz_korelacji <- cor(dane_numeryczne,)
ggcorrplot(macierz_korelacji, lab = TRUE, colors = c("red", "white", "blue"))
```

![](KamilGrabiecEDA_files/figure-html/unnamed-chunk-10-1.png)<!-- -->
\
\
Na heatmapie widać silną korelację między zmiennymi FFMI a BMI, co jest oczywiste, ponieważ oba te wskaźniki są obliczane na podstawie wzrostu i wagi sportowców. Zaskakująca natomiast jest korelacja między długością stażu a częstotliwością treningu oraz poziomem tkanki tłuszczowej.

### Długość stażu a czestotliwość 

``` r
ggplot(gym_members_exercise_tracking1, aes(x = Experience_Level, y = Workout_Frequency)) +
  geom_point(color = "skyblue", size = 2) +
  geom_smooth(method = "lm", color = "black") +
  labs(title = "Zależność między długością stażu a czestotliwością treningów",
       x = "Poziom zawansowania",
       y = "Liczba dni na siłowni") +
  theme_minimal()
```

![](KamilGrabiecEDA_files/figure-html/unnamed-chunk-11-1.png)<!-- -->
\
\
Na wykresie liniowym widać, że wraz z nabywaniem większego stażu treningowego, czas spędzany na siłowni rośnie. Może to świadczyć o tym, że regularne ćwiczenia stają się dla klientów nawykiem, a aktywność fizyczna wywołuje wydzielanie endorfin, które motywują do częstszych wizyt.

### Długość stażu a poziom tkanki tłuszczowej

``` r
ggplot(gym_members_exercise_tracking, aes(x = Experience_Level, y = Fat_Percentage, color = Gender)) +
  geom_jitter(width = 0.2, size = 2) +
  labs(
    title = "Różnice poziomu tkanki tłuszczowej w zależności od zaawansowania i płci",
    x = "Poziom zaawansowania",
    y = "Procent tkanki tłuszczowej",
    color = "Płeć"
  ) +
  theme_minimal()
```

![](KamilGrabiecEDA_files/figure-html/unnamed-chunk-12-1.png)<!-- -->
\
\
Między osobami początkującymi a średniozaawansowanymi nie ma istotnej różnicy, natomiast u osób zaawansowanych widać znaczący spadek poziomu tkanki tłuszczowej. Warto również zauważyć, że kobiety zazwyczaj mają wyższy poziom tkanki tłuszczowej niż mężczyźni.


### Rozkład gestości wieku klientów


``` r
ggplot(gym_members_exercise_tracking1, aes(x = Age)) +
  geom_density(fill = "skyblue", color = "black") +
  labs(
    title = "Rozkład gęstości wieku wśród klientów",
    x = "Wiek",
    y = "Gęstość"
  ) +
  theme_minimal()
```

![](KamilGrabiecEDA_files/figure-html/unnamed-chunk-13-1.png)<!-- -->
\
\
Na wykresie widać, że najliczniejszą grupą bywalców siłowni są osoby starsze.

##  Zakonczenie
Przeprowadzona analiza wykazała, że aktywność klientów siłowni to nie tylko efekt ich indywidualnych preferencji, ale również ciekawy obszar do zgłębiania zależności między różnymi czynnikami. Wyniki mogą posłużyć jako punkt wyjścia do dalszych badań, na przykład w kontekście efektywności różnych typów treningów lub przygotowaniu indiwidualnej stategi dla siłowni. Analiza ujawnia także interesujące trendy wśród klientów siłowni, na przykład to że im ktoś ma dłuży staż tym wiecej razy odwiedza siłownia.
