library(tidyverse)
library(broom) #Tabellen
library(ggplot2)

#Daten laden, für Tests im Skript
# Qurato copy & paste

skater_stats <- read_csv("game_skater_stats.csv")
player_info <- read_csv("player_info.csv")
str(skater_stats)
str(player_info)
data_merged <- skater_stats |>
  left_join(player_info, by = "player_id") |> 
  select(player_id, primaryPosition, goals, shots, hits, height_cm, weight, shootsCatches, timeOnIce)

final_data <- data_merged %>%
  filter(primaryPosition != "G") %>%
  # dplyr::select verhindert Konflikte mit anderen Paketen wie MASS
  mutate(primaryPosition = as.factor(primaryPosition),
         # Gewicht in kg 
         weight_kg = round(weight * 0.453592, digits = 1),
         timeOnIce_min = timeOnIce / 60
  )

str(final_data)



# Lineare Regression

mlr_M <- lm(goals ~  shots + hits + primaryPosition + weight_kg, data = final_data)

#Zur Überprüfung zentraler Modellannahmen der multiplen linearen Regression werden im Folgenden diagnostische Residuenplost betrachtet. 
#Insbesondere erlaubt der Plot der Residuen gegen die fitted Werte eine Beurteilung der Linearitätsannahme und der Homoskedastizität, 
#also der Konstanz der Fehlerstreuung über den gesamten Wertebereich der Vorhersagen.

augment(mlr_M) %>%
  ggplot(aes(x = .fitted, y = .resid)) +
  geom_point(alpha = 0.4) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Residuals vs Fitted",
    subtitle = "Linearität und Homoskedastizität"
  ) +
  theme_minimal()

#Die Residuen zeigen eine ausgeprägte Struktur in Form mehrerer paralleler, schräg verlaufender Linien,
#was auf die diskrete Natur der Zielvariable "goals" zurückzuführen ist. Das widerspricht einer Linearitätsannahme.
#Es ist eine zunehmende Streuung der Residuen bei größeren vorhergesagten Werten erkennbar.
#Dies verletzt die Homoskedastizitätsannahme. Die Eignung eines linearen Regressionsmodells ist für diese Fragestellung also eingeschränkt.
#Beispielsweise wäre eine Poisson-Regression angemessener.

#Es wird die Verteilungsannahme der Fehlerterme untersucht.
#Dafür werden die standardisierten Residuen mit einer theoretischen Normalverteilung verglichen.
#Der Quantil-Quantli-Plot dient der Identifikation von systemischen Abweichungen von der Annahma der Normalverteilung.
#Diese ist insbesondere für Inferenzverfahren (Konfidenzintevalle und Hypothesentests) relevant.

augment(mlr_M) %>%
  ggplot(aes(sample = .std.resid)) +
  stat_qq() +
  stat_qq_line(color = "red") +
  labs(title = "Q-Q-Plot der Residuen") +
  theme_minimal()

#Es zeigen sich deutliche systematische Abweichungen von der theoretischen Normalverteilung in den Randbereichen.
#Die Residuen folgen der roten Linie nur im zentralen Bereich annähernd. Die meisten Beobachtungen liegen bei kleinen Werten.
#Die Struktur verletzt die Normalverteilungsannahme der Fehlerterme.
#Aussagen auf Basis des linearen Regressionsmodells sinid also nur eingeschränkt interpretierbar.


#Unabhängigkeit der Residuen begründen















library(tidyverse)
library(broom) #Tabellen
library(ggplot2)


skater_stats <- read_csv("game_skater_stats.csv")
player_info <- read_csv("player_info.csv")

# Daten mergen
data_merged <- skater_stats %>%
  left_join(player_info, by = "player_id") %>%
  select(player_id, primaryPosition, goals, shots, hits, timeOnIce, weight)

# Reinigung

final_data <- data_merged %>%
  filter(primaryPosition != "G") %>%
  mutate(primaryPosition = as.factor(primaryPosition),
         # Gewicht in kg 
         weight_kg = round(weight * 0.453592, digits = 1)
  ) %>%
  drop_na() # Entferne Zeile mit fehlenden Werten

str(final_data)

# Aggregation

player_stats <- final_data %>%
  group_by(player_id, primaryPosition) %>%
  summarise(
    games_played = n(), # Wie oft gespielt?
    avg_goals = mean(goals),
    avg_shots = mean(shots),
    avg_hits = mean(hits),
    avg_timeOnIce_min = mean(timeOnIce) / 60,
    weight_kg = mean(weight_kg) # sollte unverändert bleiben
  ) %>%
  
  ungroup() %>%
  filter(games_played >= 15) # mindest Anzahl an Spielen

str(player_stats)


# MLR-Modell

mlr_M2 <- lm(avg_goals ~ avg_timeOnIce_min + avg_shots + avg_hits + weight_kg + primaryPosition, data = player_stats)

augment(mlr_M2) %>%
  ggplot(aes(x = .fitted, y = .resid)) +
  geom_point(alpha = 0.4) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Residuals vs Fitted",
    subtitle = "Linearität und Homoskedastizität"
  ) +
  theme_minimal()


augment(mlr_M2) %>%
  ggplot(aes(sample = .std.resid)) +
  stat_qq() +
  stat_qq_line(color = "red") +
  labs(title = "Q-Q-Plot der Residuen") +
  theme_minimal()

#Unabhängigkeit der Residuen begründen

#Multikolinearität
library(car)
vif(mlr_M)