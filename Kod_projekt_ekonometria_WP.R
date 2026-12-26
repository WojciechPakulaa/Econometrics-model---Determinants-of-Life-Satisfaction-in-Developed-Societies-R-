#PRZYGOTOWANIE ŚRODOWISKA R ----
# Instalacja brakujących pakietów (tylko jeśli nie są zainstalowane)
pakiety <- c("readxl", "lmtest", "sandwich", "tseries", "stargazer", "car")
brakujace <- pakiety[!pakiety %in% installed.packages()[, "Package"]]
if (length(brakujace) > 0) install.packages(brakujace)

# Biblioteki
library(readxl)
library(lmtest)
library(sandwich)
library(tseries)
library(stargazer)
library(car)

# Wczytanie danych
df <- as.data.frame(read_excel("baza_danych.xlsx", sheet = "HDI 2019"))

#PIERWSZY MODEL + TESTOWANIE ----
# 1. Oszacowanie modelu bazowego (MNK)
model <- lm(log(Life_evaluation) ~ log(Gini_inequality) + I(log(Gini_inequality)^2) +
log(GDP_pc) + log(Urban) + GDP_growth + log(Air_pollution) + log(Social_support) +
log(Freedom) + Generosity + log(Corruption) + Temperature,
data = df)
summary(model)

# Obliczenie VIF 
vif(model)

# 2. Testy RESET fitted i regressor
resettest(model, type = "fitted")
resettest(model, type = "regressor")

# 3. Test Chowa (podział na grupy wg Europe)
m0 <- lm(formula(model), data = df[df$Europe == 0, ])
m1 <- lm(formula(model), data = df[df$Europe == 1, ])
k  <- length(coef(model))
n0 <- nrow(model.frame(m0))
n1 <- nrow(model.frame(m1))
rss_p <- sum(resid(model)^2)
rss_0 <- sum(resid(m0)^2)
rss_1 <- sum(resid(m1)^2)
F_chow <- ((rss_p - (rss_0 + rss_1)) / k) / ((rss_0 + rss_1) / (n0 + n1 - 2 * k))
p_chow <- pf(F_chow, k, n0 + n1 - 2 * k, lower.tail = FALSE)
c(F_chow = F_chow, p_value = p_chow)

# 4. Test White'a
yhat <- fitted(model)
white_aux <- lm(resid(model)^2 ~ yhat + I(yhat^2))
R2_white <- summary(white_aux)$r.squared
LM_white <- nrow(df) * R2_white
p_white  <- pchisq(LM_white, df = 2, lower.tail = FALSE)
c(LM_white = LM_white, p_value = p_white)

# 5. Test Breuscha-Pagana
bptest(model)

# 6. Test Jarque-Bery
jarque.bera.test(resid(model))

# 7. Wykres standaryzowanych reszt i dźwigni
plot(model, which = 5)

#Usuwanie nieistotnych zmiennych + sprawdzanie czy sąłącznie nieistotne ----
# 1. Urban
model_ogr1 <- lm(log(Life_evaluation) ~ log(HDI) + log(Gini_inequality) + I(log(Gini_inequality)^2) +
log(GDP_pc) + log(Gini_inequality):log(GDP_pc) + GDP_growth + log(Air_pollution) + log(Social_support) +
log(Freedom) + Generosity + log(Corruption) + Temperature,
data = df)
summary(model_ogr1)

#sprawdzamy czy zmienne wyrzucone z modelu były nieistotne statystycznie oddzielnie i łącznie
anova(model_ogr1, model)

# 2. GDP_growth
model_ogr2 <- lm(log(Life_evaluation) ~ log(Gini_inequality) + I(log(Gini_inequality)^2) +
log(GDP_pc) + log(Gini_inequality):log(GDP_pc) + log(Air_pollution) + log(Social_support) +
log(Freedom) + Generosity + log(Corruption) + Temperature,
data = df)
summary(model_ogr2)

#sprawdzamy czy zmienne wyrzucone z modelu były nieistotne statystycznie oddzielnie i łącznie
anova(model_ogr2, model_ogr1)
anova(model_ogr2, model)

# 3. Freedom
model_ogr3 <- lm(log(Life_evaluation) ~ log(Gini_inequality) + I(log(Gini_inequality)^2) +
log(GDP_pc) + log(Air_pollution) + log(Social_support) + Generosity + log(Corruption) + Temperature,
data = df)
summary(model_ogr3)

#sprawdzamy czy zmienne wyrzucone z modelu były nieistotne statystycznie oddzielnie i łącznie
anova(model_ogr3, model_ogr2)
anova(model_ogr3, model)

# 4. Air_pollution
model_ogr4 <- lm(log(Life_evaluation) ~ log(Gini_inequality) + I(log(Gini_inequality)^2) +
log(GDP_pc) + log(Social_support) + Generosity + log(Corruption) + Temperature,
data = df)
summary(model_ogr4)

#sprawdzamy czy zmienne wyrzucone z modelu były nieistotne statystycznie oddzielnie i łącznie
anova(model_ogr4, model_ogr3)
anova(model_ogr4, model)

# 5. Temperature
model_ogr5 <- lm(log(Life_evaluation) ~ log(Gini_inequality) + I(log(Gini_inequality)^2) +
log(GDP_pc) + log(Social_support) + Generosity + log(Corruption),
data = df)
summary(model_ogr5)

#sprawdzamy czy zmienne wyrzucone z modelu były nieistotne statystycznie oddzielnie i łącznie
anova(model_ogr5, model_ogr4)
anova(model_ogr5, model)

# 6. Gini^2
model_ogr6 <- lm(log(Life_evaluation) ~ log(Gini_inequality) +
log(GDP_pc) + log(Social_support) + Generosity + log(Corruption),
data = df)
summary(model_ogr6)

#sprawdzamy czy zmienne wyrzucone z modelu były nieistotne statystycznie oddzielnie i łącznie
anova(model_ogr6, model_ogr5)
anova(model_ogr6, model)

# 7. Gini
model_ogr7 <- lm(log(Life_evaluation) ~ log(GDP_pc) + log(Social_support) + Generosity + log(Corruption),
data = df)
summary(model_ogr7)

#sprawdzamy czy zmienne wyrzucone z modelu były nieistotne statystycznie oddzielnie i łącznie
anova(model_ogr7, model_ogr6)
anova(model_ogr7, model_ogr5)
anova(model_ogr7, model_ogr4)
anova(model_ogr7, model_ogr3)
anova(model_ogr7, model_ogr2)
anova(model_ogr7, model_ogr1)
anova(model_ogr7, model)

#ok mamy finalny model w którym wszystkie zmienne są ważne, robimy testy

#TESTY FINALNEGO MODELU ----
model_final <- model_ogr7
summary(model_final)

# 1. Obliczenie VIF
vif(model_final)

# 2. Testy RESET fitted i regressor
resettest(model_final, type = "fitted")
resettest(model_final, type = "regressor")

# 3. Test Chowa (podział na grupy wg Europe)
m0 <- lm(formula(model_final), data = df[df$Europe == 0, ])
m1 <- lm(formula(model_final), data = df[df$Europe == 1, ])
k  <- length(coef(model_final))
n0 <- nrow(model.frame(m0))
n1 <- nrow(model.frame(m1))
rss_p <- sum(resid(model_final)^2)
rss_0 <- sum(resid(m0)^2)
rss_1 <- sum(resid(m1)^2)
F_chow <- ((rss_p - (rss_0 + rss_1)) / k) / ((rss_0 + rss_1) / (n0 + n1 - 2 * k))

p_chow <- pf(F_chow, k, n0 + n1 - 2 * k, lower.tail = FALSE)
c(F_chow = F_chow, p_value = p_chow)

# 4. Test White'a
yhat <- fitted(model_final)
white_aux <- lm(resid(model_final)^2 ~ yhat + I(yhat^2))
R2_white <- summary(white_aux)$r.squared
LM_white <- nrow(df) * R2_white
p_white <- pchisq(LM_white, df = 2, lower.tail = FALSE)

c(LM_white = LM_white, p_value = p_white)

# 5. Test Breuscha-Pagana
bptest(model_final)

# 6. Test Jarque-Bery
jarque.bera.test(resid(model_final))

# 7. Wykres standaryzowanych reszt i dźwigni
plot(model_final, which = 5)

# model_final zdaje wszystkie testy oprócz chowa
# z testu chowa wynika że warto podzielić model na grupy. dodajemy do modelu interakcje ze zmienną Europe

# MODEL Z PODZIAŁEM NA EUROPĘ ----
model_final_eur <- lm(
log(Life_evaluation) ~ log(GDP_pc) + log(Social_support) + Generosity + log(Corruption) + Europe +
log(GDP_pc):Europe + log(Social_support):Europe + Generosity:Europe + log(Corruption):Europe,
data = df
)
summary(model_final_eur)

# test łączny, czy interakcje z Europe w ogóle coś wnoszą
anova(model_final, model_final_eur)

# Obliczenie VIF dla zmiennych w modelu
vif(model_final_eur)

# 2. Testy RESET (fitted i regressor)
resettest(model_final_eur, type = "fitted")
resettest(model_final_eur, type = "regressor")

# 3. Test Chowa (podział na grupy wg Europe)
m0 <- lm(formula(model_final_eur), data = df[df$Europe == 0, ])
m1 <- lm(formula(model_final_eur), data = df[df$Europe == 1, ])
k  <- length(coef(model_final_eur))
n0 <- nrow(model.frame(m0))
n1 <- nrow(model.frame(m1))
rss_p <- sum(resid(model_final_eur)^2)
rss_0 <- sum(resid(m0)^2)
rss_1 <- sum(resid(m1)^2)
F_chow <- ((rss_p - (rss_0 + rss_1)) / k) / ((rss_0 + rss_1) / (n0 + n1 - 2 * k))

p_chow <- pf(F_chow, k, n0 + n1 - 2 * k, lower.tail = FALSE)
c(F_chow = F_chow, p_value = p_chow)

# 4. Test White'a (regresja pomocnicza kwadratów reszt na dopasowane wartości i ich kwadrat)
yhat <- fitted(model_final_eur)
white_aux <- lm(resid(model_final_eur)^2 ~ yhat + I(yhat^2))
R2_white <- summary(white_aux)$r.squared
LM_white <- nrow(df) * R2_white
p_white <- pchisq(LM_white, df = 2, lower.tail = FALSE)

c(LM_white = LM_white, p_value = p_white)

# 5. Test Breuscha-Pagana
bptest(model_final_eur)

# 6. Test Jarque-Bery
jarque.bera.test(resid(model_final_eur))

# 7. Wykres standaryzowanych reszt i dźwigni
plot(model_final_eur, which = 5)

#OGRANICZANIE MODELU EUR ----
#wywalamy zmienne nieistotne statystycznie
model_final_eur1 <- lm(
log(Life_evaluation) ~ log(GDP_pc) + log(Social_support) + Generosity + Europe +
log(GDP_pc):Europe + log(Social_support):Europe + Generosity:Europe + log(Corruption):Europe,
data = df
)
summary(model_final_eur1)

# test łączny
anova(model_final_eur, model_final_eur1)
anova(model_final, model_final_eur1)

#wywalamy zmienne nieistotne statystycznie
model_final_eur2 <- lm(
log(Life_evaluation) ~ log(Social_support) + Generosity + Europe +
log(GDP_pc):Europe + log(Social_support):Europe + Generosity:Europe + log(Corruption):Europe,
data = df)
summary(model_final_eur2)

# test łączny
anova(model_final_eur2, model_final_eur1)
anova(model_final_eur2, model_final_eur)

# 1. Obliczenie VIF
vif(model_final_eur2)

# 2. Testy RESET fitted i regressor
resettest(model_final_eur2, type = "fitted")
resettest(model_final_eur2, type = "regressor")

# 3. Test Chowa (podział na grupy wg Europe, bez sensu bo mamy ten podział już zastosowany ale no cóż)
m0 <- lm(formula(model_final_eur2), data = df[df$Europe == 0, ])
m1 <- lm(formula(model_final_eur2), data = df[df$Europe == 1, ])
k  <- length(coef(model_final_eur2))
n0 <- nrow(model.frame(m0))
n1 <- nrow(model.frame(m1))
rss_p <- sum(resid(model_final_eur2)^2)
rss_0 <- sum(resid(m0)^2)
rss_1 <- sum(resid(m1)^2)
F_chow <- ((rss_p - (rss_0 + rss_1)) / k) / ((rss_0 + rss_1) / (n0 + n1 - 2 * k))

p_chow <- pf(F_chow, k, n0 + n1 - 2 * k, lower.tail = FALSE)
c(F_chow = F_chow, p_value = p_chow)

# 4. Test White'a
yhat <- fitted(model_final_eur2)
white_aux <- lm(resid(model_final_eur2)^2 ~ yhat + I(yhat^2))
R2_white <- summary(white_aux)$r.squared
LM_white <- nrow(df) * R2_white
p_white <- pchisq(LM_white, df = 2, lower.tail = FALSE)

c(LM_white = LM_white, p_value = p_white)

# 5. Test Breuscha-Pagana
bptest(model_final_eur2)

# 6. Test Jarque-Bery
jarque.bera.test(resid(model_final_eur2))

# 7. Wykres standaryzowanych reszt i dźwigni
plot(model_final_eur2, which = 5)
plot(model_final_eur, which = 5)
plot(model_final, which = 5)
# wychodzi na to, że Japonia i Korea Płd to bad leverege pointsy dla Eur2, ale jest już interakcja z Europą, chcę żeby te obserwacje zostały. Nie wywalam ich

# 8. HC0, HC3, WMNK, SUMNK
se_hc0 <- sqrt(diag(vcovHC(model_final_eur2, type = "HC0")))
se_hc3 <- sqrt(diag(vcovHC(model_final_eur2, type = "HC3")))

coeftest(model_final_eur2, vcov = vcovHC(model_final_eur2, type = "HC0"))
coeftest(model_final_eur2, vcov = vcovHC(model_final_eur2, type = "HC3"))

#hobbystycznie sprawdzimy test reset dla modelu z odporną macierzą kowariancji HC0
resettest(
model_final_eur2,
power = 2:3,
type = "fitted",
vcov = function(x) vcovHC(x, type = "HC0")
)

# WMNK (wagi odwrotnie proporcjonalne do kwadratu Social_support jako przykład, nie mamy heteroskedastyczności i tak)
wmnk <- lm(formula(model_final_eur2), data = df, weights = 1 / (df$Social_support^2))
summary(wmnk)

# SUMNK
pom_form <- update(formula(model_final_eur2), log(pmax(resid(model_final_eur2)^2, 1e-12)) ~ .)
pom <- lm(pom_form, data = df)
sumnk <- lm(formula(model_final_eur2), data = df, weights = 1 / exp(fitted(pom)))
summary(sumnk)

# 9. Tabela publikacyjna modeli
stargazer(
model, model_final, model_final_eur, model_final_eur2,
type = "text",
column.labels = c("Basic", "Final", "Eur1", "Eur2"),
digits = 4
)

# 10. Tabela publikacyjna: WMNK, SUMNK
stargazer(
model_final_eur2, wmnk, sumnk,
type = "text",
column.labels = c("EurHC0", "WMNK", "SUMNK"),
se = list(se_hc0, NULL, NULL),
digits = 4
)

