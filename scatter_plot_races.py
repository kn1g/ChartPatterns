import pandas as pd
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.patches import Ellipse
import seaborn as sns

def create_race_scatter_plot(csv_file, y_column='uci_points', highlight_teams=True):
    """
    Erstellt ein Scatter Plot mit Bubbles aus CSV-Daten.
    
    Args:
        csv_file (str): Pfad zur CSV-Datei
        y_column (str): Spalte für Y-Achse (Standard: uci_points)
        highlight_teams (bool): Teams farblich hervorheben (Standard: True)
    """
    
    # CSV-Daten einlesen
    df = pd.read_csv(csv_file)
    
    # Daten bereinigen - leere Ränge entfernen
    df = df.dropna(subset=['rank'])
    df['rank'] = pd.to_numeric(df['rank'], errors='coerce')
    df = df.dropna(subset=['rank'])
    
    # Y-Spalte bereinigen
    if y_column in df.columns:
        df[y_column] = pd.to_numeric(df[y_column], errors='coerce')
        df = df.dropna(subset=[y_column])
    else:
        print(f"Warnung: Spalte '{y_column}' nicht gefunden. Verwende 'uci_points' als Fallback.")
        y_column = 'uci_points'
        df[y_column] = pd.to_numeric(df[y_column], errors='coerce')
        df = df.dropna(subset=[y_column])
    
    # Figure und Axes erstellen
    plt.figure(figsize=(14, 10))
    ax = plt.gca()
    
    if highlight_teams:
        # Farben für verschiedene Teams - hellere, unterscheidbarere Farben
        teams = df['team_name'].unique()
        # Verwende hellere, unterscheidbarere Farben
        bright_colors = ['#FF6B6B', '#4ECDC4', '#45B7D1', '#96CEB4', '#FFEAA7', 
                        '#DDA0DD', '#98D8C8', '#F7DC6F', '#BB8FCE', '#85C1E9',
                        '#F8C471', '#82E0AA', '#F1948A', '#85C1E9', '#D7BDE2']
        team_colors = bright_colors[:len(teams)]
        
        # Für jedes Team Punkte plotten
        for i, team in enumerate(teams):
            team_data = df[df['team_name'] == team]
            
            if len(team_data) == 0:
                continue
                
            # Scatter plot für dieses Team
            scatter = ax.scatter(team_data['rank'], team_data[y_column], 
                               s=100, alpha=0.8, c=[team_colors[i]], 
                               label=team, edgecolors='black', linewidth=1.5)
        

        
        # Diagramm formatieren
        plt.xlabel('Rang (Rank)', fontsize=12, fontweight='bold')
        plt.ylabel(y_column.replace('_', ' ').title(), fontsize=12, fontweight='bold')
        plt.title('Rennfahrer Performance: Rang vs ' + y_column.replace('_', ' ').title() + '\n(Farben = Teams)', 
                  fontsize=14, fontweight='bold')
        
        # Team-Legende
        plt.legend(bbox_to_anchor=(1.05, 1), loc='upper left', fontsize=10, title='Teams')
    
    else:
        # Ursprüngliche Logik ohne Team-Hervorhebung
        races = df['race_name'].unique()
        colors = plt.cm.Set3(np.linspace(0, 1, len(races)))
        
        for i, race in enumerate(races):
            race_data = df[df['race_name'] == race]
            
            if len(race_data) == 0:
                continue
                
            scatter = ax.scatter(race_data['rank'], race_data[y_column], 
                               s=100, alpha=0.7, c=[colors[i]], 
                               label=race, edgecolors='black', linewidth=1)
        
        plt.xlabel('Rang (Rank)', fontsize=12, fontweight='bold')
        plt.ylabel(y_column.replace('_', ' ').title(), fontsize=12, fontweight='bold')
        plt.title('Rennfahrer Performance: Rang vs ' + y_column.replace('_', ' ').title(), 
                  fontsize=14, fontweight='bold')
        plt.legend(bbox_to_anchor=(1.05, 1), loc='upper left', fontsize=10)
    
    # Grid hinzufügen
    plt.grid(True, alpha=0.3)
    
    # Layout anpassen
    plt.tight_layout()
    
    # Diagramm speichern und anzeigen
    plt.savefig('race_scatter_plot.png', dpi=300, bbox_inches='tight')
    plt.show()
    
    return df

def create_enhanced_scatter_plot(csv_file, y_column='uci_points', bubble_size_column='age', highlight_teams=True):
    """
    Erstellt ein erweitertes Scatter Plot mit verschiedenen Bubble-Größen.
    
    Args:
        csv_file (str): Pfad zur CSV-Datei
        y_column (str): Spalte für Y-Achse
        bubble_size_column (str): Spalte für Bubble-Größe
        highlight_teams (bool): Teams farblich hervorheben (Standard: True)
    """
    
    # CSV-Daten einlesen
    df = pd.read_csv(csv_file)
    
    # Daten bereinigen
    df = df.dropna(subset=['rank'])
    df['rank'] = pd.to_numeric(df['rank'], errors='coerce')
    df = df.dropna(subset=['rank'])
    
    if y_column in df.columns:
        df[y_column] = pd.to_numeric(df[y_column], errors='coerce')
        df = df.dropna(subset=[y_column])
    else:
        y_column = 'uci_points'
        df[y_column] = pd.to_numeric(df[y_column], errors='coerce')
        df = df.dropna(subset=[y_column])
    
    # Bubble-Größe berechnen
    if bubble_size_column in df.columns:
        df[bubble_size_column] = pd.to_numeric(df[bubble_size_column], errors='coerce')
        df = df.dropna(subset=[bubble_size_column])
        bubble_sizes = df[bubble_size_column] * 20  # Skalierung
    else:
        bubble_sizes = 100  # Standard-Größe
    
    # Figure erstellen
    plt.figure(figsize=(16, 12))
    ax = plt.gca()
    
    if highlight_teams:
        # Farben für verschiedene Teams - hellere, unterscheidbarere Farben
        teams = df['team_name'].unique()
        # Verwende hellere, unterscheidbarere Farben
        bright_colors = ['#FF6B6B', '#4ECDC4', '#45B7D1', '#96CEB4', '#FFEAA7', 
                        '#DDA0DD', '#98D8C8', '#F7DC6F', '#BB8FCE', '#85C1E9',
                        '#F8C471', '#82E0AA', '#F1948A', '#85C1E9', '#D7BDE2']
        team_colors = bright_colors[:len(teams)]
        
        # Für jedes Team Punkte plotten
        for i, team in enumerate(teams):
            team_data = df[df['team_name'] == team]
            
            if len(team_data) == 0:
                continue
            
            # Bubble-Größen für dieses Team
            if isinstance(bubble_sizes, pd.Series):
                team_bubble_sizes = bubble_sizes[team_data.index]
            else:
                team_bubble_sizes = bubble_sizes
            
            # Scatter plot für dieses Team
            scatter = ax.scatter(team_data['rank'], team_data[y_column], 
                               s=team_bubble_sizes, alpha=0.8, c=[team_colors[i]], 
                               label=team, edgecolors='black', linewidth=1.5)
        

        
        # Diagramm formatieren
        plt.xlabel('Rang (Rank)', fontsize=14, fontweight='bold')
        plt.ylabel(y_column.replace('_', ' ').title(), fontsize=14, fontweight='bold')
        plt.title(f'Rennfahrer Performance: Rang vs {y_column.replace("_", " ").title()}\n' +
                  f'Bubble-Größe: {bubble_size_column.replace("_", " ").title()}\n' +
                  f'(Farben = Teams)', 
                  fontsize=16, fontweight='bold')
        
        # Team-Legende
        plt.legend(bbox_to_anchor=(1.05, 1), loc='upper left', fontsize=12, title='Teams')
    
    else:
        # Ursprüngliche Logik ohne Team-Hervorhebung
        races = df['race_name'].unique()
        colors = plt.cm.tab10(np.linspace(0, 1, len(races)))
        
        for i, race in enumerate(races):
            race_data = df[df['race_name'] == race]
            
            if len(race_data) == 0:
                continue
            
            # Bubble-Größen für dieses Rennen
            if isinstance(bubble_sizes, pd.Series):
                race_bubble_sizes = bubble_sizes[race_data.index]
            else:
                race_bubble_sizes = bubble_sizes
            
            # Scatter plot
            plt.scatter(race_data['rank'], race_data[y_column], 
                       s=race_bubble_sizes, alpha=0.6, c=[colors[i]], 
                       label=race, edgecolors='black', linewidth=1)
            

        
        # Diagramm formatieren
        plt.xlabel('Rang (Rank)', fontsize=14, fontweight='bold')
        plt.ylabel(y_column.replace('_', ' ').title(), fontsize=14, fontweight='bold')
        plt.title(f'Rennfahrer Performance: Rang vs {y_column.replace("_", " ").title()}\n' +
                  f'Bubble-Größe: {bubble_size_column.replace("_", " ").title()}', 
                  fontsize=16, fontweight='bold')
        
        # Legende
        plt.legend(bbox_to_anchor=(1.05, 1), loc='upper left', fontsize=12)
    
    # Grid
    plt.grid(True, alpha=0.3)
    
    # Layout
    plt.tight_layout()
    
    # Speichern und anzeigen
    plt.savefig('enhanced_race_scatter_plot.png', dpi=300, bbox_inches='tight')
    plt.show()

if __name__ == "__main__":
    # Beispielaufruf mit der cursor.csv Datei
    csv_file = "cursor.csv"
    
    print("Erstelle Scatter Plot mit Team-Hervorhebung...")
    
    # Einfaches Scatter Plot mit Team-Hervorhebung
    df = create_race_scatter_plot(csv_file, y_column='uci_points', highlight_teams=True)
    
    print("\nErstelle erweitertes Scatter Plot mit Team-Hervorhebung...")
    
    # Erweitertes Scatter Plot mit Bubble-Größen basierend auf Alter und Team-Hervorhebung
    try:
        create_enhanced_scatter_plot(csv_file, y_column='uci_points', bubble_size_column='age', highlight_teams=True)
    except ImportError:
        print("scipy nicht verfügbar. Verwende einfaches Scatter Plot.")
        create_race_scatter_plot(csv_file, y_column='uci_points', highlight_teams=True)
    
    print(f"\nDaten verarbeitet: {len(df)} Datensätze")
    print(f"Verfügbare Spalten: {list(df.columns)}")
    print(f"Rennen gefunden: {df['race_name'].unique()}")
    print(f"Teams gefunden: {df['team_name'].unique()}") 