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

# Odpowiedź: RMSE wynosi około 175.5 minut - prognozy modelu mylą się średnio o około 175.5 minuty 
#           (prawie 3 godziny) względem rzeczywistego czasu w internecie

# ---- Pytanie 4. Prognoza dla testowych -------------------------------------------
prognozy <- predict(m, testowe)
RMSE(prognozy, testowe$netustm)

# Odpowiedź: Tak, wynik jest blisko — RMSE wynosi około 165 minut (jest o ok. 10 minut niższe niż w sprawdzianie krzyżowym). 
#            Nie jest dokładnie taki sam, ponieważ błąd policzono na innej, mniejszej grupie osób (zbiór testowy mógł losowo mieć 
#            mniej wartości odstających), a końcowy model był uczony na całym zbiorze uczącym.


# ---- Pytanie 5. Bez modelu -------------------------------------------------------
a <- rep(mean(uczace$netustm), nrow(testowe))
RMSE(a, testowe$netustm)

# Odpowiedź: Błąd prognozy bez modelu (sama średnia) wynosi 176,86 minuty, 
# a modelu z wiekiem (lm) na zbiorze testowym 164,97 minuty. Tak, wiek pomaga 
# przewidywać czas w sieci – zmniejsza błąd RMSE o ok. 11,9 minuty (prawie 12 minut).

# ---- Pytanie 6. Krzywa -----------------------------------------------------------
set.seed(2026)
n <- train(netustm ~ poly(agea, 5), data = uczace, method = "lm", trControl = kontrola)
n


# Odpowiedź: Błąd RMSE w krzywej wyniosło 175.6434 a przy prostej 175.454. Rożnica jest bardzo niewielka.
# Może być to spowodowane tym, że danych treningowych jest na tyle wiele, że prosta nie ma jak zbytnio 
# wykszywić się i do niech dopasować (co mogło by skutkować przzeuczeniem) i przypomina bardziej prostą.


# ---- Pytanie 7. Inna metoda ------------------------------------------------------
set.seed(2026)
k <- train(netustm ~ agea, data = uczace, method = "knn", trControl = kontrola)
k
pred_knn <- predict(k, testowe)
pred_lm <- predict(m, testowe)
postResample(pred = pred_knn, obs = testowe$netustm)
postResample(pred = pred_lm, obs = testowe$netustm)

# Odpowiedź: W sprawdzaniu krzyżowym lepsza jest regresja liniowa (tam błąd RMSE wynosi 176.43 a najmniejsze RMSE podane
# przez knn wynosi 181.32). Na zbiorze testowym knn ma niższe RMSE (158.295 do 164.97)Mimo to wybrałam by model lm,
# pownieważ wyboru modelu należy dokonywać wyłącznie na podstawie sprawdzianu krzyżowego, a nie zbioru testowego (aby uniknąć przeuczenia do zbioru testowego).


# ---- Pytanie 8. Więcej zmiennych -------------------------------------------------
uczace <- uczace |> filter(!is.na(eduyrs))
g <- train(netustm ~ agea + gndr, data = uczace, method = "lm", trControl = kontrola)
g
e <- train(netustm ~ agea + eduyrs, data = uczace, method = "lm", trControl = kontrola)
e

# Odpowiedź: Eduyrs (ukończone lata edukacji) lepiej obniża pomyłkę w sprawdzianie krzyżwoym niż płeć. Edukacja obniża REMS o 176.43 - 171.74 = 4.69 [min]
# a płeć podwyższa błąd o 176.43 -  176.75 = -0.32 (obniża o 0.32 min).


# ---- Pytanie 9. Tak albo nie -----------------------------------------------------
uczace  <- uczace  |> mutate(duzo = factor(ifelse(netustm > 180, "tak", "nie")))
testowe <- testowe |> mutate(duzo = factor(ifelse(netustm > 180, "tak", "nie")))

set.seed(2026)
m_glm <- train(duzo ~ agea, data = uczace, method = "glm", trControl = kontrola)
m_glm

prognozy <- predict(m_glm, newdata = testowe)

# Trafność modelu vs reguła „każdemu nie”
mean(prognozy == testowe$duzo)
mean(testowe$duzo == "nie")

# Tabela pomyłek
table(prognozy, testowe$duzo)

# Odpowiedź: Trafność modelu na zbiorze testowym wynosi 66,3%, czyli więcej niż daje reguła „każdemu nie” (53,4%). Spośród 97 osób korzystających z sieci 
# ponad 3 godziny model poprawnie rozpoznał 52 (45 przeoczył). Model pomaga (poprawia trafność o ok. 13 p.p.), ale działa umiarkowanie, bo gubi prawie 
# połowę intensywnych użytkowników.

# ---- Pytanie 10. Prognoza i trzy zdania do raportu -------------------------------
predict(m, data.frame(agea = 35))

# Odpowiedź: Wybieram prostą regresję liniową (netustm ~ agea), która dla 35-latka przewiduje ok. 257 minut w sieci dziennie. U nowych osób model myli 
# się średnio o ok. 165 minut (RMSE na zbiorze testowym; 175 minut w 5-krotnym sprawdzianie krzyżowym). Model nie potrafi dokładnie przewidzieć wyniku 
# konkretnej osoby, ponieważ podaje tylko średnią dla jej wieku i pomija inne czynniki.
