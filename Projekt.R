#Analiza czynnikow wplywajacych na liczbe mieszkan oddanych do uzytkowania w polskich powiatach

library(dplyr)
library(corrplot)
library(boot)
library(car)

#Wczytywanie i przygotowanie danych


#Mieszkania oddane do uzytkowania
mieszkania <- read.csv("dane1.csv", sep = ";", dec = ",")
head(mieszkania)
mieszkania <- mieszkania[, -4]
mieszkania <- mieszkania[-1, ]
colnames(mieszkania) <- c("Kod", "Nazwa", "Mieszkania")
mieszkania <- mieszkania[!grepl("0000$", mieszkania$Kod), ] #usuniecie wojewodztw

#Przecietne miesieczne wynagrodzenie brutto w zl
wynagrodzenia <- read.csv("dane2.csv", sep = ";", dec = ",")
head(wynagrodzenia)
wynagrodzenia <- wynagrodzenia[, -4]
wynagrodzenia <- wynagrodzenia[-1, ]
colnames(wynagrodzenia) <- c("Kod", "Nazwa", "Wynagrodzenie")
wynagrodzenia <- wynagrodzenia[!grepl("0000$", wynagrodzenia$Kod), ]

#Liczba podmiotow gospodarki narodowej wpisanych do rejestru REGON
firmy <- read.csv("dane3.csv", sep = ";", dec = ",")
head(firmy)
firmy <- firmy[, -4]
firmy <- firmy[-1, ]
colnames(firmy) <- c("Kod", "Nazwa", "Firmy")
firmy <- firmy[!grepl("0000$", firmy$Kod), ]

#Stopa bezrobocia rejestrowanego w %
bezrobocie <- read.csv("dane4.csv", sep = ";", dec = ",")
head(bezrobocie)
bezrobocie <- bezrobocie[, -4]
bezrobocie <- bezrobocie[-1, ]
colnames(bezrobocie) <- c("Kod", "Nazwa", "Bezrobocie")
bezrobocie <- bezrobocie[!grepl("0000$", bezrobocie$Kod), ]

dane <- mieszkania %>%
  left_join(wynagrodzenia, by = "Kod") %>%
  left_join(firmy, by = "Kod") %>%
  left_join(bezrobocie, by = "Kod")
dane <- dane %>% select(Kod, Nazwa = Nazwa.x, Mieszkania, Wynagrodzenie, Firmy, Bezrobocie)
head(dane)

sum(is.na(dane))
#brak pustych danych



#Sprawdzenie danych



shapiro.test(dane$Mieszkania)
hist(dane$Mieszkania)

dane$Mieszkania_log <- log(dane$Mieszkania)
shapiro.test(dane$Mieszkania_log)
hist(dane$Mieszkania_log)
#pomimo p-value nadal ponizej 5% transformacja poprawia symetrie rozkladu, co widac po wyzszej wartosci statystyki W

shapiro.test(dane$Wynagrodzenie)
hist(dane$Wynagrodzenie)
dane$Wynagrodzenie_log <- log(dane$Wynagrodzenie)
shapiro.test(dane$Wynagrodzenie_log)
hist(dane$Wynagrodzenie_log)
#w dalszej analizie uzywamy Wynagrodzenie_log, poniewaz transformacja poprawia symetrie rozkladu

shapiro.test(dane$Firmy)
hist(dane$Firmy)
dane$Firmy_log <- log(dane$Firmy)
shapiro.test(dane$Firmy_log)
hist(dane$Firmy_log)

shapiro.test(dane$Bezrobocie)
hist(dane$Bezrobocie)
dane$Bezrobocie_log <- log(dane$Bezrobocie)
shapiro.test(dane$Bezrobocie_log)
hist(dane$Bezrobocie_log)




#Korelacja i permutacje



dane_test <- dane %>% select(
  Mieszkania    = Mieszkania_log,
  Wynagrodzenie = Wynagrodzenie_log,
  Bezrobocie    = Bezrobocie_log,
  Firmy         = Firmy_log
)
corrplot(cor(dane_test))


#Mieszkania_log i Wynagrodzenie_log
set.seed(123)
x <- dane$Mieszkania_log
y <- dane$Wynagrodzenie_log
S <- abs(cor(x, y))
n <- length(x)
wyniki1 <- numeric(10000)
for(i in 1:10000){
  y2 <- sample(y, size = n)
  wyniki1[i] <- abs(cor(x, y2))
}
sum(wyniki1 > S) / 10000
hist(wyniki1)


#Mieszkania_log i Bezrobocie_log
set.seed(123)
x <- dane$Mieszkania_log
y <- dane$Bezrobocie_log
S <- abs(cor(x, y))
n <- length(x)
wyniki2 <- numeric(10000)
for(i in 1:10000){
  y2 <- sample(y, size = n)
  wyniki2[i] <- abs(cor(x, y2))
}
sum(wyniki2 > S) / 10000
hist(wyniki2)


#Mieszkania_log i Firmy_log
set.seed(123)
x <- dane$Mieszkania_log
y <- dane$Firmy_log
S <- abs(cor(x, y))
n <- length(x)
wyniki3 <- numeric(10000)
for(i in 1:10000){
  y2 <- sample(y, size = n)
  wyniki3[i] <- abs(cor(x, y2))
}
sum(wyniki3 > S) / 10000
hist(wyniki3)


#Wynagrodzenie_log i Bezrobocie_log
set.seed(123)
x <- dane$Wynagrodzenie_log
y <- dane$Bezrobocie_log
S <- abs(cor(x, y))
n <- length(x)
wyniki4 <- numeric(10000)
for(i in 1:10000){
  y2 <- sample(y, size = n)
  wyniki4[i] <- abs(cor(x, y2))
}
sum(wyniki4 > S) / 10000
hist(wyniki4)


#Wynagrodzenie_log i Firmy_log
set.seed(123)
x <- dane$Wynagrodzenie_log
y <- dane$Firmy_log
S <- abs(cor(x, y))
n <- length(x)
wyniki5 <- numeric(10000)
for(i in 1:10000){
  y2 <- sample(y, size = n)
  wyniki5[i] <- abs(cor(x, y2))
}
sum(wyniki5 > S) / 10000
hist(wyniki5)


#Bezrobocie_log i Firmy_log
set.seed(123)
x <- dane$Bezrobocie_log
y <- dane$Firmy_log
S <- abs(cor(x, y))
n <- length(x)
wyniki6 <- numeric(10000)
for(i in 1:10000){
  y2 <- sample(y, size = n)
  wyniki6[i] <- abs(cor(x, y2))
}
sum(wyniki6 > S) / 10000
hist(wyniki6)



#Budowa modelu i bootstrap



model <- lm(Mieszkania_log ~ Wynagrodzenie_log + Bezrobocie_log + Firmy_log, data = dane)
summary(model)
#model log-log, wiec wspolczynniki interpretujemy jako elastycznosci:
#wzrost liczby firm o 1% wiaze sie ze wzrostem liczby mieszkan o ok. 1.109%
#wzrost stopy bezrobocia o 1% wiaze sie ze spadkiem liczby mieszkan o ok. 0.215%
#ujemny znak przy Wynagrodzenie_log wynika ze wspolliniosci z Firmy_log
#potwierdzonej testem permutacyjnym wyniki5, nie oznacza ze wynagrodzenia hamuja budownictwo

losowanie <- function(dane, indeksy){
  proba <- dane[indeksy, ]
  model_test <- lm(Mieszkania_log ~ Wynagrodzenie_log + Bezrobocie_log + Firmy_log, data = proba)
  return(coef(model_test))
}
set.seed(123)
wyniki_boot <- boot(data = dane, statistic = losowanie, R = 1000)
wyniki_boot


#Sposob 1 przedzialy percentylowe
boot.ci(wyniki_boot, type = "perc", index = 2)
boot.ci(wyniki_boot, type = "perc", index = 3)
boot.ci(wyniki_boot, type = "perc", index = 4)

#Sposob 2 porownanie bledow standardowych
boot_se <- apply(wyniki_boot$t, 2, sd)
tabela <- data.frame(
  Zmienna               = c("Intercept", "Wynagrodzenie_log", "Bezrobocie_log", "Firmy_log"),
  OrginalnyWspolczynnik = wyniki_boot$t0,
  OrginalneSe           = summary(model)$coefficients[, 2],
  BootSe                = boot_se,
  Statystyka_t_boot     = abs(wyniki_boot$t0 / boot_se)
)
print(tabela)

#Sprawdzenie zalozen modelu
plot(model)
#wykres residuals vs fitted sprawdza liniowos i homoskedastycznosc
#wykres Q-Q sprawdza normalnosc reszt
#wykres scale-location potwierdza jednorodnosc wariancji
#wykres residuals vs leverage wskazuje obserwacje wplywowe

#Sprawdzenie wspolliniosci
vif(model)
#VIF powyzej 10 wskazuje na problematyczna wspolliniosc
#VIF powyzej 5 jest sygnałem ostrzegawczym

coef_model <- summary(model)$coefficients
porownanie_finalne <- data.frame(
  Zmienna  = c("Wynagrodzenie_log", "Bezrobocie_log", "Firmy_log"),
  Estimate = round(coef_model[2:4, 1], 3),
  SE_Org   = round(coef_model[2:4, 2], 3),
  SE_Boot  = round(boot_se[2:4], 3),
  t_Org    = round(coef_model[2:4, 3], 2),
  t_Boot   = round(abs(wyniki_boot$t0[2:4] / boot_se[2:4]), 2)
)

#Analiza wynikow



#Wyniki permutacyjne
#Przeprowadzono testy permutacyjne na 10 000 losowan dla kazdej pary zmiennych
#W zadnej z 10 000 prob losowo wymieszane dane nie uzyskaly wspolczynnika korelacji
#zblizonego do wartosci oryginalnej, co swiadczy o tym, ze stwierdzone zaleznosci nie sa przypadkowe

#Wyniki sposob 1
#Przeprowadzono 1000 symulacji bootstrapowych i wyznaczono 95% przedzialy ufnosci
#metoda percentylowa dla kazdej zmiennej objasniajace
#W zadnym z uzyskanych przedzialow nie znalazla sie wartosc zero
#Kierunek wplywu kazdej zmiennej na liczbe mieszkan jest statystycznie stabilny
#i nie wynika z przypadkowego doboru proby

#Wyniki sposob 2
#Na podstawie 1000 symulacji bootstrapowych wyznaczono bootstrapowe bledy standardowe
#ktore posluzyli do obliczenia statystyk t-boot dla kazdej zmiennej
#Statystyki t-boot stanowia miare porownawcza z klasycznymi wynikami modelu
#Ich wysokie wartosci potwierdzaja, ze bootstrap odtwarza podobna sile efektow
#jak klasyczna regresja

#Porownanie metod
#Wszystkie trzy zastosowane metody daly spojne wyniki
#Testy permutacyjne wykazaly, ze zaleznosci w danych nie sa przypadkowe
#Sposob 1 potwierdzil, ze kierunek wplywu kazdej zmiennej jest stabilny
#Sposob 2 pokazal, ze bootstrapowe bledy standardowe sa zblizione do klasycznych
#co oznacza, ze model jest odporny na nieidealny rozklad danych wejsciowych
#Najsilniejszym czynnikiem wplywajacym na liczbe mieszkan okazala sie liczba firm
#co potwierdzily zgodnie wszystkie trzy metody

#Porownanie z klasycznym testem istotnosci
print(porownanie_finalne)
#Dla Bezrobocie_log i Firmy_log SE_Boot jest nieznacznie wyzszy od SE_Org
#Klasyczny model lekko niedoszacowal niepewnosc wynikajaca z nieregularnosci rozkladu
#Dla Wynagrodzenie_log SE_Boot jest nieznacznie nizszy od SE_Org
#Bootstrap wskazuje, ze wplyw tej zmiennej jest bardziej stabilny niz sugeruje klasyczny model
#We wszystkich przypadkach statystyki t-boot znacznie przekroczyly wartosc krytyczna 1.96
#co spojnie z przedzialami percentylowymi potwierdza istotnosc wszystkich trzech zmiennych
#Dominujaca rola liczby firm oraz stabilnosc pozostalych parametrow
#pozwalaja uznac model za wiarygodny i odporny na nieidealny rozklad danych
#
#Interpretacja elastycznosci w modelu log-log:
#wzrost liczby firm o 1% wiaze sie ze wzrostem liczby mieszkan o ok. 1.11%
#wzrost stopy bezrobocia o 1% wiaze sie ze spadkiem liczby mieszkan o ok. 0.22%
#wzrost wynagrodzenia o 1% wiaze sie ze zmiana liczby mieszkan o ok. -0.72%
#efekt cząstkowy przy kontroli pozostalych zmiennych, kierunek wynika ze wspolliniosci
