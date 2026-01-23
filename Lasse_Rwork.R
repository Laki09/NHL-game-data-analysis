# daten von lars bekommen

#nötige library laden
library(ggplot2)
library(tidyverse)
library(dplyr)



# softcheck der annahmen

# hardcheck Varianzhomogenität

# Wenn p > 0.05, ist die Varianz gleich 

#hardcheck Normalverteilung Residuen
  # modell erstellen
 
  
  # Shapiro-Wilk Test
 
  # Wenn p > 0.05, Rückstände normalverteilt


# alles gut: ANOVA: Hängt die Anzahl der Todesfälle vom Krebstyp ab?
# Nullhypothese: alle Erwartungswerte sind gleich
# Alternativhypothese: mindestens ein Erwartungswert unterscheidet sich

#varianzen ungleich:
# Welch-ANOVA (robuster)


# Post-Hoc-Test (Tukey-Test)
# Nur nach einer signifikanten aov() sinnvoll


# Visualisierung der Unterschiede


