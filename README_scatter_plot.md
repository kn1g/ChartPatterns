# Rennfahrer Scatter Plot Generator

Dieses Python-Skript erstellt Scatter Plots mit Bubbles aus CSV-Daten von Rennfahrern.

## Features

- **Scatter Plot mit Bubbles**: X-Achse zeigt den Rang, Y-Achse zeigt UCI-Punkte (oder andere Spalte)
- **Team-Hervorhebung**: Jedes Team wird mit einer eigenen Farbe dargestellt und in der Legende aufgeführt
- **Team-Farbkodierung**: Jedes Team wird mit einer hellen, unterscheidbaren Farbe dargestellt
- **Saubere Darstellung**: Fokus auf Team-Farben ohne störende Rennen-Kreise
- **Einfache Legende**: Nur Team-Legende für bessere Übersichtlichkeit
- **Bubble-Größen**: Optionale Darstellung der Bubble-Größen basierend auf verschiedenen Spalten (z.B. Alter)

## Installation

1. Installiere die erforderlichen Pakete:
```bash
pip install -r requirements.txt
```

## Verwendung

### Einfache Verwendung
```python
python scatter_plot_races.py
```

### Anpassung der Y-Achse
```python
from scatter_plot_races import create_race_scatter_plot

# Mit UCI-Punkten (Standard) und Team-Hervorhebung
create_race_scatter_plot("cursor.csv", y_column='uci_points', highlight_teams=True)

# Mit einer anderen Spalte (falls vorhanden) und Team-Hervorhebung
create_race_scatter_plot("cursor.csv", y_column='start_least_quality_score', highlight_teams=True)

# Ohne Team-Hervorhebung (nur Rennen)
create_race_scatter_plot("cursor.csv", y_column='uci_points', highlight_teams=False)
```

### Erweitertes Scatter Plot mit Bubble-Größen
```python
from scatter_plot_races import create_enhanced_scatter_plot

# Bubble-Größe basierend auf Alter mit Team-Hervorhebung
create_enhanced_scatter_plot("cursor.csv", y_column='uci_points', bubble_size_column='age', highlight_teams=True)

# Ohne Team-Hervorhebung
create_enhanced_scatter_plot("cursor.csv", y_column='uci_points', bubble_size_column='age', highlight_teams=False)
```

## CSV-Datenformat

Die CSV-Datei sollte folgende Spalten enthalten:
- `rank`: Rang des Rennfahrers
- `race_name`: Name des Rennens
- `team_name`: Name des Teams (für Team-Hervorhebung)
- `uci_points`: UCI-Punkte (oder andere Y-Achsen-Spalte)
- `age`: Alter (optional, für Bubble-Größen)

## Ausgabe

Das Skript erstellt:
1. `race_scatter_plot.png`: Einfaches Scatter Plot mit ovalen Hervorhebungen
2. `enhanced_race_scatter_plot.png`: Erweitertes Scatter Plot mit Convex Hull

## Anpassungen

### Andere Y-Achsen-Spalten
Falls die Spalte `start_least_quality_score` nicht in deiner CSV vorhanden ist, kannst du andere verfügbare Spalten verwenden:
- `uci_points` (Standard)
- `age`
- `bonus` (falls numerisch)
- Jede andere numerische Spalte

### Farben und Styling
Das Skript verwendet automatisch verschiedene Farben für verschiedene Rennen. Du kannst die Farbpalette in der Funktion `plt.cm.Set3` oder `plt.cm.tab10` anpassen.

## Beispiel

Mit der bereitgestellten `cursor.csv` Datei werden zwei Diagramme erstellt:
1. Ein Scatter Plot mit Rang vs UCI-Punkten und Team-Hervorhebung
2. Ein erweitertes Diagramm mit Bubble-Größen basierend auf dem Alter und Team-Hervorhebung

Die Teams werden mit hellen, unterscheidbaren Farben dargestellt und in der Legende aufgeführt. Das Diagramm ist sauber und übersichtlich ohne störende Rennen-Kreise. 