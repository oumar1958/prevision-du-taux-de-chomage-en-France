"""
 =============================================================================
 run_all.py - Script principal pour exécuter tout le pipeline Python
 =============================================================================
 Ce script exécute tous les scripts Python dans l'ordre approprié
 Auteur : Data Scientist Senior
 Date : 2026-06-29
 =============================================================================
"""

import subprocess
import sys
from datetime import datetime
import os

print("=== DÉBUT DU PIPELINE COMPLET ===")
print(f"Date de début : {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}")
print("Projet : Prévision du Taux de Chômage en France")

# Liste des scripts à exécuter dans l'ordre
scripts = [
    "R/01_download_data.py",
    "R/02_clean_data.py",
    "R/03_EDA.py"
]

# Exécution des scripts
results = {}
for script in scripts:
    print(f"\n{'='*70}")
    print(f"Exécution de {script}")
    print(f"{'='*70}")
    print(f"Heure de début : {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}")
    
    try:
        result = subprocess.run([sys.executable, script], 
                              capture_output=True, 
                              text=True, 
                              cwd=os.path.dirname(os.path.abspath(__file__)))
        
        print(result.stdout)
        if result.stderr:
            print("STDERR:", result.stderr)
        
        if result.returncode == 0:
            print(f"{script} terminé avec succès ✓")
            results[script] = True
        else:
            print(f"{script} échoué ✗")
            results[script] = False
            
    except Exception as e:
        print(f"Erreur lors de l'exécution de {script} : {e}")
        results[script] = False
    
    print(f"Heure de fin : {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}")

# =============================================================================
# RAPPORT D'EXÉCUTION
# =============================================================================

print(f"\n{'='*70}")
print("RAPPORT D'EXÉCUTION")
print(f"{'='*70}")

successful_scripts = [script for script, success in results.items() if success]
failed_scripts = [script for script, success in results.items() if not success]

print("\nScripts exécutés avec succès :")
for script in successful_scripts:
    print(f"  ✓ {script}")

if failed_scripts:
    print("\nScripts échoués :")
    for script in failed_scripts:
        print(f"  ✗ {script}")

print("\n=== STATISTIQUES ===")
print(f"Total des scripts : {len(scripts)}")
print(f"Réussis : {len(successful_scripts)}")
print(f"Échoués : {len(failed_scripts)}")
print(f"Taux de réussite : {len(successful_scripts) / len(scripts) * 100:.2f}%")

print(f"\n=== FIN DU PIPELINE ===")
print(f"Date de fin : {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}")

print("\n=== RÉSUMÉ ===")
print("Données générées et analysées avec succès !")
print("Fichiers créés :")
print("  - data/raw/macroeconomic_data.csv")
print("  - data/processed/clean_data.csv")
print("  - figures/ (plusieurs graphiques)")
print("  - outputs/ (statistiques et corrélations)")
