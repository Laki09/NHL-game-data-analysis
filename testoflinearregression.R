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

#Unabhängigkeit der Residuen begründen

#Multikolinearität
library(car)
vif(mlr_M)