rm(list=ls())
if (!"readxl" %in% installed.packages()) install.packages("readxl"); library(readxl)
if (!"mFilter" %in% installed.packages()) install.packages("mFilter"); library(mFilter)
if (!"forecast" %in% installed.packages()) install.packages("forecast"); library(forecast)
if (!"vars" %in% installed.packages()) install.packages("vars"); library(vars)
if (!"plotrix" %in% installed.packages()) install.packages("plotrix"); library(plotrix)
if (!"tseries" %in% installed.packages()) install.packages("tseries"); library(tseries)
if (!"urca" %in% installed.packages()) install.packages("urca"); library(urca)
if (!"ggplot2" %in% installed.packages()) install.packages("ggplot2"); library(ggplot2)
if (!"car" %in% installed.packages()) install.packages("car"); library(car)
if (!"svars" %in% installed.packages()) install.packages("svars"); library(svars)
if (!"tidyr" %in% installed.packages()) install.packages("tidyr"); library(tidyr)
if (!"dplyr" %in% installed.packages()) install.packages("dplyr"); library(dplyr)
if (!"forcats" %in% installed.packages()) install.packages("forcats"); library(forcats)
if (!"zoo" %in% installed.packages()) install.packages("zoo"); library(zoo)
if (!"reshape2" %in% installed.packages()) install.packages("reshape2"); library(reshape2)
if (!"plotrix" %in% installed.packages()) install.packages("plotrix"); library(plotrix)

#wykres GDP real
GDP <- read_excel("C:/Users/mikol/OneDrive/Pulpit/Praca Licencjacka/GDP.xlsx")
ggplot(GDP, aes(x = LATA, y = `Euro (w milionach)`)) +
  geom_line(color = "black", size = 1) +
  theme_minimal() +
  labs(
    title = NULL,
    x = NULL,
    y = NULL
  ) +
  scale_x_continuous(
    breaks = seq(GDP$LATA[2], max(GDP$LATA), by = 4)
  ) +
  scale_y_continuous(
    labels = function(x) x / 1e6
  )

#Wczytywanie danych
data <- read_excel("C:/Users/mikol/OneDrive/Pulpit/Praca Licencjacka/data2.xlsx")
data <- ts(data, start=c(1999,1), frequency = 4)
plot(data, main = "Dane kwartalne", col = "blue", lwd = 1.5)
summary(data)
str(data)
library(lubridate)

# Tworzymy ramkę danych
data_df <- as.data.frame(data)

# Tworzymy zmienną kwartału
quarters <- seq(as.Date("1999-01-01"), by = "3 months", length.out = 104)
data_df$Quarter <- quarters

# Przekształcenie danych do formatu długiego
data_long <- data_df %>%
  pivot_longer(cols = c(CPI_ENERGY, REER, CONSUMPTION, PRODUCTION, GDP), 
               names_to = "Variable", 
               values_to = "Value") %>%
  mutate(
    # Ustawiamy zmienne w żądanej kolejności
    Variable = factor(Variable, levels = c("CPI_ENERGY", "REER", "CONSUMPTION", "PRODUCTION", "GDP"))
  )

# Rysowanie wykresu
ggplot(data_long, aes(x = Quarter, y = Value)) +
  geom_line(color = "black") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  facet_wrap(~ Variable, ncol = 1, scales = "free_y", strip.position = "left") +
  theme_minimal() +
  labs(x = NULL, y = NULL, title = NULL) +
  theme(
    strip.text.y.left = element_text(angle = 90, hjust = 0.5, size = 9), # zmienne na osi Y
    strip.placement = "outside",
    plot.title = element_text(size = 16, hjust = 0.5),
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    panel.spacing = unit(1, "lines")
  ) + scale_x_date(
    breaks = as.Date(c("1999-01-01", "2004-01-01", "2009-01-01", "2014-01-01", "2019-01-01", "2024-01-01")),
    labels = c("1999", "2004", "2009", "2014", "2019", "2024")
  )


# Testowanie stacjonarności
test_stationarity <- function(series) {
  print(adf.test(series))  # Test Dickeya-Fullera
  print(kpss.test(series))  # Test KPSS
}
test_stationarity(data[, 1]) # stacjonarna obydwa testy
test_stationarity(data[, 2]) # stacjonarna obydwa testy
test_stationarity(data[, 3]) # stacjonarna obydwa testy
test_stationarity(data[, 4]) # stacjonarna obydwa testy
test_stationarity(data[, 5]) # stacjonarna obydwa testy

# MODEL PEŁNE DANE (1999-2024) #################################################
VARselect(data, lag.max = 4, type = "const")

model_VAR <- VAR(data, p = 3, type = "const")  # dla lag = 3
summary(model_VAR)

# Test Portmanteu
serial_test1 <- serial.test(model_VAR, type = "PT.asymptotic")
print(serial_test1) # brak autokorelacji

# Test Breusch-Godfrey (LM test)
Lagrange1 <- serial.test(model_VAR, type = "BG")
print(Lagrange1)

# Test stabliności
macierzA <- Bcoef(model_VAR)[,-ncol(Bcoef(model_VAR))]
macierzA_dol <- cbind(diag((model_VAR$p-1)*model_VAR$K), array(0, dim=c((model_VAR$p-1)*model_VAR$K, model_VAR$K)))
macierzA <- rbind(macierzA, macierzA_dol)

# Obliczanie wartości własnych macierzy przejścia
wartosci <- eigen(macierzA)$values

# Wykres wartości własnych
plot(Re(wartosci), Im(wartosci), 
     xlim = c(min(Re(wartosci), -1.2), max(Re(wartosci), 1.2)), 
     ylim = c(min(Im(wartosci), -1.2), max(Im(wartosci), 1.2)), 
     pch = 21, col = "red", bg = "orange", 
     xlab = "Część rzeczywista", ylab = "Część urojona", 
     main = "Stabilność modelu VAR - Eigenvalues",
     cex = 0.8)

draw.circle(0, 0, 1)
abline(h = 0, col = "gray")
abline(v = 0, col = "gray")

# MODEL NIEPEŁNE DANE (1999-2020) ##############################################

# Podział danych
train_data <- data[1:88, ]  # Pierwsze 84 obserwacje
test_data <- data[89:104, ] # Ostatnie 16 obserwacji

VARselect(train_data, lag.max = 4, type = "const")

model_VAR_train <- VAR(train_data, p = 3, type = "const")
summary(model_VAR_train)
coef(model_VAR_train)

# Test Portmanteu
serial_test2 <- serial.test(model_VAR_train, type = "PT.asymptotic")
print(serial_test2) # brak autokorelacji

# Test Breusch-Godfrey (LM test)
Lagrange2 <- serial.test(model_VAR_train, type = "BG")
print(Lagrange2) # lekka autokorelacja

# Test stabliności
macierzB <- Bcoef(model_VAR_train)[,-ncol(Bcoef(model_VAR_train))]
macierzB_dol <- cbind(diag((model_VAR_train$p-1)*model_VAR_train$K), array(0, dim=c((model_VAR_train$p-1)*model_VAR_train$K, model_VAR_train$K)))
macierzB <- rbind(macierzB, macierzB_dol)

# Obliczanie wartości własnych macierzy przejścia
wartosci <- eigen(macierzB)$values

# Wykres wartości własnych
plot(Re(wartosci), Im(wartosci), 
     xlim = c(min(Re(wartosci), -1.2), max(Re(wartosci), 1.2)), 
     ylim = c(min(Im(wartosci), -1.2), max(Im(wartosci), 1.2)), 
     pch = 21, col = "red", bg = "orange", 
     xlab = "Część rzeczywista", ylab = "Część urojona", 
     main = "Stabilność modelu VAR train - Wartości własne",
     cex = 0.8)

draw.circle(0, 0, 1)
abline(h = 0, col = "gray")
abline(v = 0, col = "gray")

# Ustawienie wykresów obok siebie
par(mfrow = c(1, 2))

# Test stabilności dla modelu VAR
macierzA <- Bcoef(model_VAR)[,-ncol(Bcoef(model_VAR))]
macierzA_dol <- cbind(diag((model_VAR$p-1)*model_VAR$K), array(0, dim=c((model_VAR$p-1)*model_VAR$K, model_VAR$K)))
macierzA <- rbind(macierzA, macierzA_dol)

# Obliczanie wartości własnych macierzy przejścia
wartosci1 <- eigen(macierzA)$values

# Wykres wartości własnych modelu VAR
plot(Re(wartosci1), Im(wartosci1), 
     xlim = c(min(Re(wartosci1), -1.2), max(Re(wartosci1), 1.2)), 
     ylim = c(min(Im(wartosci1), -1.2), max(Im(wartosci1), 1.2)), 
     pch = 21, col = "red3", bg = "red3", 
     xlab = "Część rzeczywista", ylab = "Część urojona", 
     main = "Model_VAR",
     cex = 0.8)
draw.circle(0, 0, 1)
abline(h = 0, col = "gray")
abline(v = 0, col = "gray")

# Test stabilności dla modelu VAR_train
macierzB <- Bcoef(model_VAR_train)[,-ncol(Bcoef(model_VAR_train))]
macierzB_dol <- cbind(diag((model_VAR_train$p-1)*model_VAR_train$K), array(0, dim=c((model_VAR_train$p-1)*model_VAR_train$K, model_VAR_train$K)))
macierzB <- rbind(macierzB, macierzB_dol)

# Obliczanie wartości własnych macierzy przejścia
wartosci2 <- eigen(macierzB)$values

# Wykres wartości własnych modelu VAR_train
plot(Re(wartosci2), Im(wartosci2), 
     xlim = c(min(Re(wartosci2), -1.2), max(Re(wartosci2), 1.2)), 
     ylim = c(min(Im(wartosci2), -1.2), max(Im(wartosci2), 1.2)), 
     pch = 21, col = "red3", bg = "red3", 
     xlab = "Część rzeczywista", ylab = "Część urojona", 
     main = "Model_VAR_train",
     cex = 0.8)
draw.circle(0, 0, 1)
abline(h = 0, col = "gray")
abline(v = 0, col = "gray")

# Resetowanie układu wykresów do domyślnego
par(mfrow = c(1, 1))

# Prognoza ex-post na 16 kwartałów
forecast_VAR <- predict(model_VAR_train, n.ahead = 16, ci = 0.95)
str(forecast_VAR)
# Pobranie prognoz dla GDP_change
forecast_GDP <- as.data.frame(forecast_VAR$fcst$GDP)
print(forecast_GDP)

# Pobranie rzeczywistych wartości GDP_change
actual_GDP <- test_data[, "GDP"]  

# Pobranie prognozowanych wartości
predicted_GDP <- forecast_GDP[, 1] 


comparison_matrix <- cbind(actual_GDP, predicted_GDP)
colnames(comparison_matrix) <- c("Actual", "Predicted")
print(comparison_matrix)

lower_bound <- forecast_VAR$fcst$GDP[, 2]  #  dolny 95% przedział ufności
upper_bound <- forecast_VAR$fcst$GDP[, 3]  #  górny 95% przedział ufności
comparison_df <- data.frame(
  Quarter = 1:nrow(comparison_matrix),
  Actual = actual_GDP,
  Predicted = predicted_GDP,
  Lower = lower_bound,
  Upper = upper_bound
)
comparison_df$Quarter <- as.yearqtr(comparison_df$Quarter, format = "%Y Q%q")

start_quarter_post <- as.yearqtr("2021 Q1", format = "%Y Q%q") 
comparison_df$Quarter <- seq(start_quarter_post, by = 0.25, length.out = nrow(comparison_df))

# Użycie yearqtr w formie stringów
comparison_df$Quarter <- as.yearqtr(comparison_df$Quarter)

# Tworzymy wykres
ggplot(comparison_df, aes(x = Quarter)) +
  # Przedział ufności
  geom_ribbon(aes(ymin = Lower, ymax = Upper), fill = "grey", alpha = 0.2) +
  # Linia rzeczywista
  geom_line(aes(y = Actual, color = "Rzeczywista"), size = 1) +
  # Linia prognozowana
  geom_line(aes(y = Predicted, color = "Prognozowana"), size = 1, linetype = "dashed") +
  labs(title = NULL,
       x = NULL,
       y = NULL) +
  scale_color_manual(name = "Dynamika PKB:", values = c("Rzeczywista" = "black", "Prognozowana" = "red3")) +
  scale_x_yearqtr(
    breaks = comparison_df$Quarter[seq(1, length(comparison_df$Quarter), by = 2)],  # Wybieramy co 4. kwartał
    labels = format(comparison_df$Quarter[seq(1, length(comparison_df$Quarter), by = 2)], "%Y Q%q")
  ) +
  theme_minimal() +
  theme(
    legend.position = c(0.85, 0.85), # pozycja legendy wewnątrz wykresu
    legend.background = element_rect(fill = "white", color = "gray80"),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  )

# Błędy prognozy
prediction_error <- actual_GDP - predicted_GDP
plot(prediction_error, type = "o", col = "darkred", pch = 16, lwd = 2,
     xlab = "Kwartały", ylab = "Błąd prognozy", main = "Błędy prognozy ex-post")
abline(h = 0, col = "black", lty = 2)

# Wyliczenie RMSE (Root Mean Squared Error)
rmse <- sqrt(mean((actual_GDP - predicted_GDP)^2))
print(paste("RMSE: ", round(rmse, 4)))              #mały błąd rmse

# Mean Error (ME)
ME <- mean(comparison_df$Actual - comparison_df$Predicted)
cat("Mean Error (ME): ", ME, "\n")

# Mean Absolute Error (MAE)
MAE <- mean(abs(comparison_df$Actual - comparison_df$Predicted))
cat("Mean Absolute Error (MAE): ", MAE, "\n")

# Root Mean Squared Error (RMSE)
RMSE <- sqrt(mean((comparison_df$Actual - comparison_df$Predicted)^2))
cat("Root Mean Squared Error (RMSE): ", RMSE, "\n")

# Mean Absolute Percentage Error (MAPE)
MAPE <- mean(abs((comparison_df$Actual - comparison_df$Predicted) / comparison_df$Actual)) * 100
cat("Mean Absolute Percentage Error (MAPE): ", MAPE, "%\n")

# Funkcja do obliczenia sMAPE
calculate_sMAPE <- function(actual, predicted) {
  return(mean(2 * abs(actual - predicted) / (abs(actual) + abs(predicted)) * 100, na.rm = TRUE))
}

# Funkcja do obliczenia MASE
calculate_MASE <- function(actual, predicted) {
  # Obliczanie błędów prognozy
  errors <- abs(actual - predicted)
  
  # Obliczanie błędu na podstawie prostego modelu
  naive_errors <- abs(diff(actual))
  
  # MASE
  mase <- mean(errors / mean(naive_errors), na.rm = TRUE)
  return(mase)
}

# Obliczanie sMAPE
sMAPE_result <- calculate_sMAPE(comparison_df$Actual, comparison_df$Predicted)
cat("sMAPE:", sMAPE_result, "\n")

# Obliczanie MASE
MASE_result <- calculate_MASE(comparison_df$Actual, comparison_df$Predicted)
cat("MASE:", MASE_result, "\n")


# Prognoza ex-ante #############################################################

start_year <- 1999  # rok początkowy danych
start_quarter <- 1

# indeksy kwartałów
num_obs <- nrow(data) 
all_quarters <- seq(from = as.yearqtr(start_year + (start_quarter - 1) / 4), 
                    by = 0.25, length.out = num_obs)

# ostatni dostępny kwartał
last_known_quarter <- tail(all_quarters, 1)

# sekwencja przyszłych kwartałów
forecast_horizon <- 8  # Prognoza na 2 lata 
future_quarters <- seq(from = last_known_quarter + 0.25, by = 0.25, length.out = forecast_horizon)

forecast_VAR_ex_ante <- predict(model_VAR, n.ahead = forecast_horizon, ci = 0.95)


forecast_df <- data.frame(
  Quarter = as.character(future_quarters),  
  Predicted = forecast_VAR_ex_ante$fcst$GDP[, 1],
  Lower_CI = forecast_VAR_ex_ante$fcst$GDP[, 2],
  Upper_CI = forecast_VAR_ex_ante$fcst$GDP[, 3]
)

forecast_df$Quarter <- as.yearqtr(forecast_df$Quarter, format = "%Y Q%q")

# Wizualizacja
ggplot(forecast_df, aes(x = Quarter)) +
  geom_line(aes(y = Predicted, color = "Prognozowana"), size = 1, linetype = "dashed") +
  geom_ribbon(aes(ymin = Lower_CI, ymax = Upper_CI), fill = "grey", alpha = 0.3) +
  labs(title = NULL,
       x = NULL,
       y = NULL) +
  scale_x_continuous(breaks = as.numeric(forecast_df$Quarter), labels = format(forecast_df$Quarter, "%Y Q%q")) +
  scale_color_manual(name = "Dynamika PKB:", values = c("Prognozowana" = "red3")) +
  theme_minimal() +
  theme(
    legend.position = c(0.85, 0.85), # pozycja legendy wewnątrz wykresu
    legend.background = element_rect(fill = "white", color = "gray80"),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  )

### VAR IRF & FEVD #############################################################

plot(irf(model_VAR_train, impulse = "CPI_ENERGY", response = "GDP", n.ahead = 15, boot = TRUE))
plot(irf(model_VAR_train, impulse = "REER", response = "GDP", n.ahead = 15, boot = TRUE))
plot(irf(model_VAR_train, impulse = "CONSUMPTION", response = "GDP", n.ahead = 15, boot = TRUE))
plot(irf(model_VAR_train, impulse = "PRODUCTION", response = "GDP", n.ahead = 15, boot = TRUE))
plot(irf(model_VAR_train, impulse = "GDP", response = "GDP", n.ahead = 15, boot = TRUE))

# Zbiorcze obliczanie IRF GDP_change dla różnych impulsów
irf_CPI <- irf(model_VAR_train, impulse = "CPI_ENERGY", response = "GDP", n.ahead = 15, boot = TRUE)
irf_REER <- irf(model_VAR_train, impulse = "REER", response = "GDP", n.ahead = 15, boot = TRUE)
irf_Final_Consump <- irf(model_VAR_train, impulse = "CONSUMPTION", response = "GDP", n.ahead = 15, boot = TRUE)
irf_Prod_Volume <- irf(model_VAR_train, impulse = "PRODUCTION", response = "GDP", n.ahead = 15, boot = TRUE)
irf_GDP <- irf(model_VAR_train, impulse = "GDP", response = "GDP", n.ahead = 15, boot = TRUE)

# Data frame dla wszystkich IRF
irf_df <- data.frame(
  Quarter = 1:15,  # 12 kwartałów
  CPI_ENERGY = irf_CPI$irf$CPI_ENERGY[1:15, 1],  # Odpowiedzi na szok CPI_ENERGY
  REER = irf_REER$irf$REER[1:15, 1],  # Odpowiedzi na szok REER_change
  CONSUMPTION = irf_Final_Consump$irf$CONSUMPTION[1:15, 1],  # itd...
  PRODUCTION = irf_Prod_Volume$irf$PRODUCTION[1:15, 1],
  GDP = irf_GDP$irf$GDP[1:15, 1]
)

# Przekształcenie danych do formatu long
library(reshape2)
irf_df_long <- melt(irf_df, id.vars = "Quarter", variable.name = "Impulse", value.name = "Response")

# Wykres odpowiedzi GDP_change na różne impulsy
ggplot(irf_df_long, aes(x = Quarter, y = Response, color = Impulse, group = Impulse)) +
  geom_line(size = 1.2) +
  scale_color_manual(values = c("cyan", "blue", "green", "red", "black")) + 
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey", size = 1) +  
  labs(title = "IRF dla wszystkich zmiennych",
       x = "Horyzont (kwartały)",
       y = "Odpowiedź GDP_change na szok") +
  theme_minimal() +
  theme(legend.title = element_blank())


# FEVD
fevd_result <- fevd(model_VAR_train, n.ahead = 15)

# Data frame
fevd_df <- do.call(cbind, lapply(fevd_result, as.data.frame))  # Połączenie wyników w jeden DataFrame

# Numeracja kwartałów
fevd_df$Quarter <- 1:nrow(fevd_df)
fevd_long <- melt(fevd_df, id.vars = "Quarter")

# Podział na zmienne zależne i szokowe
fevd_long$Dependent_Var <- gsub("\\..*", "", fevd_long$variable)
fevd_long$Shock_Var <- gsub(".*\\.", "", fevd_long$variable)

# Kolejność zmiennych zależnych w wykresie
fevd_long$Dependent_Var <- factor(fevd_long$Dependent_Var, 
                                  levels = c("CPI_ENERGY", "REER", "CONSUMPTION", 
                                             "PRODUCTION", "GDP"))

# Odwrócenie kolejności zmiennych w legendzie
fevd_long$Shock_Var <- factor(fevd_long$Shock_Var, 
                              levels = rev(c("GDP", 
                                             "PRODUCTION", 
                                             "CONSUMPTION", 
                                             "REER", 
                                             "CPI_ENERGY")))

# Wizualizacja FEVD za pomocą ggplot
ggplot(fevd_long, aes(x = Quarter, y = value, fill = Shock_Var)) +
  geom_bar(stat = "identity", position = "stack") +  # Wykres słupkowy (stacked bar)
  labs(title = "FEVD dla wszystkich zmiennych",
       x = "Horyzont (Kwartały)",
       y = "Procentowy udział szoku") +
  facet_wrap(~Dependent_Var, scales = "free_y") +  # Osobny wykres dla każdej zmiennej
  scale_fill_manual(name = "Szok",
                    values = c("CPI_ENERGY" = "cyan", 
                               "REER" = "blue", 
                               "CONSUMPTION" = "green", 
                               "PRODUCTION" = "red", 
                               "GDP" = "black"),
                    limits = c("CPI_ENERGY",
                               "REER",
                               "CONSUMPTION",
                               "PRODUCTION",
                               "GDP")) + 
  theme_minimal()

# Walidacja krzyżowa prognozy dynamicznej ######################################

# Liczba kwartałów do przodu
forecast_horizon_cv <- 16  

# Lista na prognozy
all_forecasts <- list()

# Kopia zbioru treningowego i testowego
train_data_cv <- train_data  
test_data_cv <- test_data    

# Maksymalna liczba iteracji
max_iterations <- nrow(test_data_cv)

# Pętla przesuwająca zbiór treningowy o 1 obserwację w każdej iteracji
for (step in 1:max_iterations) {
  
  # Sprawdzenie, czy dodano nową obserwację do zbioru treningowego
  print(paste("Iteracja:", step, 
              "Długość zbioru treningowego:", nrow(train_data_cv), 
              "Długość zbioru testowego:", nrow(test_data_cv)))
  
  # Estymacja nowego modelu VAR na nowym zbiorze treningowym
  model_VAR_cv <- VAR(train_data_cv, p = 3, type = "const")  
  
  # Macierz na prognozy
  dynamic_forecast_cv <- matrix(NA, nrow = forecast_horizon_cv, ncol = ncol(train_data_cv))
  colnames(dynamic_forecast_cv) <- colnames(train_data_cv)
  
  # Aktualizacja wejściowych wartości rzeczywistych
  forecast_input_cv <- as.matrix(tail(train_data_cv, 3))  
  print("Początkowe wartości forecast_input_cv:")
  print(forecast_input_cv)  # Sprawdzenie wartości wejściowych
  
  for (i in 1:forecast_horizon_cv) {
    new_forecast <- predict(model_VAR_cv, n.ahead = 1, ci = 0.95, dumvar = forecast_input_cv)
    
    # Zapisanie prognoz
    dynamic_forecast_cv[i, "GDP_change"] <- new_forecast$fcst$GDP_change[1, 1]  
    
    # Sprawdzenie czy prognoza się zmienia
    if (i == 1) {
      print(paste("Prognoza dla pierwszego kwartału w iteracji", step, ":", dynamic_forecast_cv[i, "GDP_change"]))
    }
    
    # Aktualizacja forecast_input_cv dla kolejnej iteracji
    forecast_input_cv <- rbind(forecast_input_cv[-1, ], dynamic_forecast_cv[i, , drop = FALSE])
  }
  
  # Tworzenie DataFrame z prognozami
  forecast_df_cv <- data.frame(
    Quarter = seq(as.yearqtr("2021 Q1", format = "%Y Q%q") + (step - 1) * 0.25, 
                  by = 0.25, length.out = forecast_horizon_cv),
    Predicted = dynamic_forecast_cv[, "GDP_change"]
  )
  
  # Zapisanie prognozy do listy
  all_forecasts[[step]] <- forecast_df_cv  
  
  # Aktualizacja zbiorów
  if (nrow(test_data_cv) > 0) {  
    train_data_cv <- rbind(train_data_cv, test_data_cv[1, , drop = FALSE])  # **Dodanie pierwszej obserwacji do zbioru treningowego**
    test_data_cv <- test_data_cv[-1, , drop = FALSE]  # **Usunięcie pierwszej obserwacji**
  }
}

# Pobranie rzeczywistych wartości PKB
actual_GDP_cv <- data.frame(
  Quarter = seq(as.yearqtr("2021 Q1", format = "%Y Q%q"), by = 0.25, length.out = nrow(test_data)),
  Actual = test_data[, "GDP_change"]
)

# Tworzenie ramki danych z prognozami i numerem iteracji
all_forecasts_df <- do.call(rbind, all_forecasts)
all_forecasts_df$Iteration <- rep(1:length(all_forecasts), each = forecast_horizon_cv)

# Wykres prognoz dynamicznych (wąsy walidacji krzyżowej)
ggplot() +
  # Rysowanie prognoz dynamicznych dla każdej iteracji (szare linie)
  geom_line(data = all_forecasts_df, aes(x = Quarter, y = Predicted, group = Iteration), 
            color = "gray50", alpha = 0.3, size = 0.8) +
  # Rzeczywiste PKB (czarna linia)
  geom_line(data = actual_GDP_cv, aes(x = Quarter, y = Actual), color = "black", size = 1.2) +
  labs(title = "Wąsy prognoz dynamicznych (walidacja krzyżowa)",
       x = "Kwartały",
       y = "Prognozowana zmiana PKB q/q") +
  theme_minimal()

##############################

# Ustal liczbę okresów prognozy (np. 15)
n_ahead <- 15

# Funkcja do obliczenia skumulowanej IRF
cumulative_irf <- function(irf_result, n_ahead) {
  cIRF <- apply(irf_result$irf[1:n_ahead, , drop = FALSE], 2, cumsum)  # Sumowanie kolejnych odpowiedzi na szok
  return(cIRF)
}

# Obliczanie skumulowanych IRF dla różnych szoków na GDP_change
irf_CPI <- irf(model_VAR_train, impulse = "CPI_ENERGY", response = "GDP_change", n.ahead = n_ahead, boot = TRUE)
irf_REER <- irf(model_VAR_train, impulse = "REER_change", response = "GDP_change", n.ahead = n_ahead, boot = TRUE)
irf_Final_Consump <- irf(model_VAR_train, impulse = "Final_consumption_expenditures_change", response = "GDP_change", n.ahead = n_ahead, boot = TRUE)
irf_Prod_Volume <- irf(model_VAR_train, impulse = "Production_volume_change", response = "GDP_change", n.ahead = n_ahead, boot = TRUE)
irf_GDP <- irf(model_VAR_train, impulse = "GDP_change", response = "GDP_change", n.ahead = n_ahead, boot = TRUE)

# Oblicz skumulowane IRF
cumulative_irf_CPI <- cumulative_irf(irf_CPI, n_ahead)
cumulative_irf_REER <- cumulative_irf(irf_REER, n_ahead)
cumulative_irf_Final_Consump <- cumulative_irf(irf_Final_Consump, n_ahead)
cumulative_irf_Prod_Volume <- cumulative_irf(irf_Prod_Volume, n_ahead)
cumulative_irf_GDP <- cumulative_irf(irf_GDP, n_ahead)

# Stworzenie data frame do wizualizacji
cumulative_irf_df <- data.frame(
  Quarter = 1:n_ahead,
  CPI_ENERGY = cumulative_irf_CPI[, 1],
  REER_change = cumulative_irf_REER[, 1],
  Final_Consump = cumulative_irf_Final_Consump[, 1],
  Production_Volume = cumulative_irf_Prod_Volume[, 1],
  GDP_change = cumulative_irf_GDP[, 1]
)

# Przekształcenie na długi format
cumulative_irf_long <- reshape(cumulative_irf_df, varying = c("CPI_ENERGY", "REER_change", "Final_Consump", "Production_Volume", "GDP_change"),
                               v.names = "Response", times = c("CPI_ENERGY", "REER_change", "Final_Consump", "Production_Volume", "GDP_change"),
                               timevar = "Impulse", direction = "long")

# Wizualizacja skumulowanych IRF
library(ggplot2)

ggplot(cumulative_irf_long, aes(x = Quarter, y = Response, color = Impulse, group = Impulse)) +
  geom_line(size = 1.2) +
  scale_color_manual(values = c("black", "red", "green", "blue", "cyan")) +
  labs(title = "Skumulowane IRF dla różnych impulsów na GDP_change",
       x = "Kwartały",
       y = "Skumulowana odpowiedź na szok (GDP_change)") +
  theme_minimal() +
  theme(legend.title = element_blank())  # Usunięcie tytułu legendy


