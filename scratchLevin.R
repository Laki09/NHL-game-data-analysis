#scratch

library(tidyverse)
library(broom) #Tabellen
library(ggplot2)
# library(ggfortify) #Optional für Plots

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
         weight_kg = round(weight * 0.453592, digits = 1)
  )

str(final_data)



# Lineare Regression

mlr_M <- lm(goals ~ timeOnIce + shots + hits + primaryPosition + weight_kg, data = final_data)

summary(mlr_M)

tidy(mlr_M)


# Plots / Analyse

ggplot(final_data, aes(x = shots, y = goals, color = primaryPosition)) +
  geom_jitter(aplha = 0.1, width = 0.2, height = 0.2) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
  labs(
    title = "Wer viel schießt, trifft viel?",
    subtitle = "Zusammenhang zwischen Torschüssen und Toren nach Position",
    x = "Anzahl Schüsse pro Spiel",
    y = "Anzahl Tore pro Spiel",
    color = "Position"
  ) +
  theme_minimal()




