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

summary(mlr_M2)

tidy(mlr_M2) 


# Plots

# Kein Boxplot, da floats und keine ints

ggplot(player_stats, aes(x = avg_shots, y = avg_goals, color = primaryPosition)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Spieler-Analyse",
    subtitle = "Durchschnittswert pro Spiel", # jeder Spieler = 1 Punkt
    x = "Durchschnittliche Schüsse pro Spiel",
    y = "Durchschnittliche Tore pro Spiel"
  ) +
  theme_minimal()


# Koeffizientenplot "Analog" zum 1. Modell

tidy(mlr_M2, conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  ggplot(aes(x = estimate, y = reorder(term, estimate), xmin = conf.low, xmax = conf.high)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") + 
  geom_point(size = 3, color = "darkgreen") + 
  geom_errorbarh(height = 0.2, color = "gray50") +
  labs(
    title = "Was macht einen Spieler über die Saison erfolgreich?",
    subtitle = "Einflussfaktoren auf den Durchschnitts-Torerfolg",
    x = "Einflussstärke (Beta-Koeffizienten aus der Formel)",
    y = ""
  ) +
  theme_minimal()



# Für den Quarto Bericht
library(knitr)

tidy(mlr_M2) %>%
  select(term, estimate, p.value) %>%
  mutate(across(where(is.numeric), \(x) round(x,10))) %>% # Rundung
  kable(caption = "Ergebnisse der Regressionsanalyse")

