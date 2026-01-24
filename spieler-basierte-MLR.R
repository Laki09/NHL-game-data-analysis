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
    avg_timeOnIce = mean(timeOnIce),
    weight_kg = mean(weight_kg) # sollte unverändert bleiben
  ) %>%
  
  ungroup() %>%
  filter(games_played >= 15) # mindest Anzahl an Spielen

str(player_stats)


# MLR-Modell

mlr_M2 <- lm(avg_goals ~ avg_timeOnIce + avg_shots + avg_hits + weight_kg + primaryPosition, data = player_stats)

summary(mlr_M2)

tidy(mlr_M2) 


