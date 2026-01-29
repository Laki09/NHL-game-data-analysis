# Nur wer schießt, gewinnt?

**Eine empirische Untersuchung zur Bedeutung von Schussfrequenz und Position für den Torerfolg in der NHL.**

Dieses Repository beinhaltet den Quellcode und die Analyse für unser Statistik-Projekt (R/Quarto). Wir untersuchen anhand von NHL-Daten, welche Faktoren (Schüsse, Eiszeit, Physis, Position) statistisch signifikanten Einfluss auf die Anzahl der erzielten Tore haben.

# Akademischer Kontext:
Dieses Projekt entstand im Rahmen des Moduls **"Einführung in die Wahrscheinlichkeitstheorie & Statistik"** an der **Technischen Universität München (TUM)**.

## Autoren
* Levin Back
* Lasse Funkel
* Lars Höll
* Florian Poschner
* Marius Prock

## Projektziele
Die Analyse gliedert sich in drei methodische Schritte:
1.  **Explorative Datenanalyse (EDA):** Identifikation von Mustern und Zusammenhängen (z. B. Eiszeit vs. Tore).
2.  **Varianzanalyse (ANOVA):** Untersuchung, ob sich die Torquoten zwischen den Spielpositionen (Center, Wing, Defense) signifikant unterscheiden (Welch-ANOVA & Games-Howell Post-hoc Test).
3.  **Multiple Lineare Regression (MLR):** Modellierung des Torerfolgs. Wir vergleichen dabei zwei Ansätze:
    * *Modell A:* Analyse auf Ebene einzelner Spiele (hohes Rauschen).
    * *Modell B:* Analyse auf Ebene aggregierter Saison-Durchschnittswerte (höhere Validität).

## Dateistruktur

```text
.*
├── report.qmd            # Die Haupt-Analysedatei (Quarto)
├── referenzen.bib         # Literaturverzeichnis (BibTeX)
├── README.md              # Projektbeschreibung
├── game_skater_stats.csv  # Datensatz 1 (muss ggf. heruntergeladen werden)
└── player_info.csv        # Datensatz 2 (muss ggf. heruntergeladen werden)
```


## R-Pakete
Folgende Bibliotheken werden für die Analyse verwendet:

```text
install.packages(c(
  "tidyverse",  # Datenmanipulation & ggplot2
  "quarto",     # Rendering
  "reshape2",   # Datenumformung
  "broom",      # Tidy Model Output
  "knitr",      # Tabellen & Rendering
  "patchwork",  # Layout für Plots
  "car",        # Levene-Test
  "rstatix",    # Games-Howell Test
  "kableExtra". # Formatierung
))
```

## Datenherkunft
Die Daten basieren auf dem Kaggle-Datensatz "NHL Game Data" von Martin Ellis.

Quelle: [Kaggle: NHL Game Data](https://www.kaggle.com/datasets/martinellis/nhl-game-data)

Benötigte Dateien:

1. game_skater_stats.csv

2. player_info.csv

Hinweis zur Reproduktion: Bitte laden Sie diese beiden Dateien herunter und legen Sie sie im Hauptverzeichnis des Projekts ab, damit das Skript funktioniert.

## Wichtige Ergebnisse (Zusammenfassung)
Position: Es gibt signifikante Unterschiede in der Torquote zwischen Verteidigern und Stürmern, jedoch kaum Unterschiede zwischen den Stürmer-Positionen (Center vs. Wings).
Regression:
Schüsse sind der stärkste Prädiktor für Tore.
Physisches Spiel (Hits) korreliert leicht negativ mit dem Torerfolg (wer checkt, hat den Puck nicht).
Die Aggregation der Daten auf Spielerebene verbessert die Modellgüte drastisch ($R^2 \approx 0.79$) und erfüllt die statistischen Annahmen (Normalverteilung der Residuen) deutlich besser als die Analyse von Einzelspielen.


## Lizenz & Referenzen
Dieses Projekt wurde für akademische Zwecke erstellt. Alle verwendeten Quellen und R-Pakete sind im Literaturverzeichnis des Berichts (referenzen.bib) aufgeführt.
