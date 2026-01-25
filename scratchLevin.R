#scratch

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

mlr_M <- lm(goals ~ timeOnIce_min + shots + hits + primaryPosition + weight_kg, data = final_data)

summary(mlr_M)

tidy(mlr_M)


# Plots / Analyse

# Scatter-Plot
ggplot(final_data, aes(x = shots, y = goals, color = primaryPosition)) +
  geom_jitter(alpha = 0.1, width = 0.2, height = 0.2) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
  labs(
    title = "Wer viel schießt, trifft viel?",
    subtitle = "Zusammenhang zwischen Torschüssen und Toren nach Position",
    x = "Anzahl Schüsse pro Spiel",
    y = "Anzahl Tore pro Spiel",
    color = "Position"
  ) +
  theme_minimal()

# Alternative zum SCATTERPLOT: Boxplot - besser?
# Frage: Unterscheidet sich das Schussverhalten je nach Torerfolg?

ggplot(final_data, aes(x = as.factor(goals), y = shots, fill = as.factor(goals))) +
  geom_boxplot(alpha = 0.7, show.legend = FALSE) + 
  labs(
    title = "Zusammenhang Anzahl Schüsse und erzielten Toren",
    subtitle = "Anzahl der Schüsse pro Spiel, gruppiert nach erzielten Toren",
    x = "Erzielte Tore im Spiel",
    y = "Abgegebene Schüsse"
  ) +
  theme_minimal()


# Coefficient Plot für Abschnitt 4
tidy(mlr_M, conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  ggplot(aes(x= estimate, y = reorder(term, estimate))) +
  # 0 rausnehmen
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  #Fehlerbalken, Konfidenz
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2, color = "gray50") +
  #Schätzwerte als Punkte
  geom_point(size = 3, color = "darkblue") +
  labs(
    title = "Was treibt den Torerfolg?",
    subtitle = "Einflussfaktoren aus der Multiplen Regression (Rechts = Positiv, Links = Negativ)",
    x = "Einflussstärke (Beta-Koeffizienten aus der Formel)",
    y = ""
    ) +
  theme_minimal()



# Für den Quarto Bericht
library(knitr)

tidy(mlr_M) %>%
  select(term, estimate, p.value) %>%
  mutate(across(where(is.numeric), \(x) round(x,10))) %>% # Rundung
  kable(caption = "Ergebnisse der Regressionsanalyse")




