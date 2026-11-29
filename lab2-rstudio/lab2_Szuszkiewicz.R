# Laboratorium 2 w RStudio: ile czasu w sieci? Model, który przewiduje
# Imię i nazwisko:
# Zapisz ten plik jako lab2_Nazwisko.R i oddaj go w Moodle.
#
# Pod każdym pytaniem wpisz kod, a pod kodem jedno zdanie odpowiedzi w komentarzu.
# Całe laboratorium robisz w domu, pytania po kolei. Treść pytań:
# https://i-sulzhi.github.io/r-krok-po-kroku/lab/lab2.html

# Dane: Adapted from ESS Rounds 1-11 (European Social Survey ERIC), licencja CC BY-NC-SA 4.0.
# Plik ess_polska.sav to tylko Polska i 19 z 2747 zmiennych; wartości bez zmian.
# Pełne dane są bezpłatne na https://ess.sikt.no. Kurs nie jest związany z ESS ERIC.

# Jeśli pakiet nie jest zainstalowany, uruchom raz w konsoli:
# install.packages(c("tidyverse", "haven", "caret"))
library(haven)
library(dplyr)
library(caret)

ess <- read_sav("lab2-rstudio/ess_polska.sav")


# ---- Pytanie 1. Dane ------------------------------------------------------------
net <- ess |> filter(essround == 11) |> 
  select(agea, netustm, gndr, eduyrs) |>
  zap_labels() |> filter(!is.na(agea), !is.na(netustm))

nrow(net)

# Odpowiedź: pozostało 1039 takich osób.


# ---- Pytanie 2. Podział na uczące i testowe --------------------------------------
set.seed(2026)
nr <- sample(nrow(net)*0.8)
uczace <- net[nr, ]
testowe <- net[-nr, ]

createDataPartition(net$netustm, p = 0.8, list = FALSE)

nrow(uczace)
nrow(testowe)

# Odpowiedź: W części uczące jest 831 osób a w części testowe 208 - podział jest 80/20


# ---- Pytanie 3. Prosta ze sprawdzianem krzyżowym --------------------------------
kontrola <- trainControl(method = "cv", number = 5)
set.seed(2026)
m <- train(netustm ~ agea, data = uczace, method = "lm", trControl = kontrola)
m

# Odpowiedź: RMSE wynosi około 175.5 minut — oznacza to, że prognozy 
#           modelu mylą się średnio o około 175.5 minuty 
#           (prawie 3 godziny) względem rzeczywistego czasu w internecie

# ---- Pytanie 4. Prognoza dla testowych -------------------------------------------
prognozy <- predict(m, testowe)
RMSE(prognozy, testowe$netustm)

# Odpowiedź: Tak, wynik jest blisko — RMSE wynosi około 165 minut (jest o ok. 10 minut niższe niż w sprawdzianie krzyżowym). 
#            Nie jest dokładnie taki sam, ponieważ błąd policzono na innej, mniejszej grupie osób (zbiór testowy mógł losowo mieć 
#            mniej wartości odstających), a końcowy model był uczony na całym zbiorze uczącym.


# ---- Pytanie 5. Bez modelu -------------------------------------------------------


# Odpowiedź:


# ---- Pytanie 6. Krzywa -----------------------------------------------------------


# Odpowiedź:


# ---- Pytanie 7. Inna metoda ------------------------------------------------------


# Odpowiedź:


# ---- Pytanie 8. Więcej zmiennych -------------------------------------------------


# Odpowiedź:


# ---- Pytanie 9. Tak albo nie -----------------------------------------------------


# Odpowiedź:


# ---- Pytanie 10. Prognoza i trzy zdania do raportu -------------------------------


# Odpowiedź:
