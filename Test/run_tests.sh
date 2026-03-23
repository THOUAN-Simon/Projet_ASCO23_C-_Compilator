#!/bin/bash

# ================= CONFIGURATION =================
LOG_FILE="$(pwd)/rapport_tests.txt"
COMMANDE_A_LANCER="../code/./cmoins"
# =================================================

DOSSIER_TESTS="$1"

if [ -z "$DOSSIER_TESTS" ]; then
    echo "Veuillez entrer le chemin absolu du dossier contenant les tests :"
    read DOSSIER_TESTS
fi

# Correction du chemin (gestion du tilde ~)
DOSSIER_TESTS="${DOSSIER_TESTS/#\~/$HOME}"

if [ ! -d "$DOSSIER_TESTS" ]; then
    echo "Erreur : Le dossier '$DOSSIER_TESTS' n'existe pas."
    exit 1
fi

# On vide le fichier log au départ
> "$LOG_FILE"

echo "Démarrage des tests..."
echo "Lecture des fichiers dans : $DOSSIER_TESTS"

for fichier_complet in "$DOSSIER_TESTS"/*; do
    
    if [ -f "$fichier_complet" ]; then
        
        nom_fichier=$(basename "$fichier_complet")
        
        echo "Traitement de : $nom_fichier"
        
        # 1. On exécute la commande
        # 2. On utilise 'sed' pour retirer UNIQUEMENT les codes couleurs (le texte reste)
        RETOUR=$($COMMANDE_A_LANCER "$fichier_complet" | sed 's/\x1b\[[0-9;]*m//g')
        
        {
            echo "$nom_fichier :"
            echo "--------------------------------------------------------------------------------"
            
            # Les guillemets ici sont CRUCIAUX pour garder la mise en forme (sauts de ligne)
            echo "$RETOUR"
            
            if [ -z "$RETOUR" ]; then
                echo "✅ Le retour du test est le retour attendu (Sortie vide)"
            fi
            
            echo "---------------------------------------------------------------------------------"
            echo "" 
            
        } >> "$LOG_FILE"
        
        # Pause de 1 seconde entre chaque test
        sleep 1
        
    fi
done

echo "Tests terminés. Voir le fichier : $LOG_FILE"