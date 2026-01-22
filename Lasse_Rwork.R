data <- read.csv("cancer_synthetic_10000.csv")
#nötige library laden
library(ggplot2)

# quickcheck ob normalverteilungsannahme erfüllt ist
ggplot(data, aes(x = log(Überlebensmonate), fill = Krebstyp)) +
  geom_density(color = "black", alpha = 0.8) +
  facet_wrap(~ Krebstyp) + theme_bw() +
  labs(title = "Verteilung der Überlebensmonate pro Krebsart",
       x = "Überlebensmonate", y = "Anzahl Patienten")
# Varianzhomogenität überprüfen

# (genauer von Marius überprüfen lassen)

# ANOVA: Hängt die Lebenserwartung vom Krebstyp ab?
# Nullhypothese: alle Erwartungswerte sind gleich
# Alternativhypothese: mindestens ein Erwartungswert unterscheidet sich

# 1. Unterscheiden sich die Mittelwerte überhaupt?

# 2. Globaler F-Test (Hauptteil der ANOVA)
  # "Statistik: der Weg zur Datenanalyse", Seite 504-507

# 3. Post-Hoc-Test (Turkey-Test)

# 5. Visualisierung
