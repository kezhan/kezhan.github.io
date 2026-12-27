#!/bin/sh
# Toutes les vérifications de J'apprends à dessiner, trois à la fois. Depuis la racine du site, avec un serveur sur le port 8811 :
#   python3 -m http.server 8811 &      puis   sh jeu-dessin/outils/tout.sh [dossier des captures]
D="${1:-/tmp/atelier-captures}"; mkdir -p "$D"; J="node jeu-dessin/outils/jouer.js $D"
{ for T in 1180x820 390x844 844x390; do echo "--taille=$T --trois"; done; for T in 1180x820 820x1180 844x390 390x844; do for A in 4 7 9; do echo "--taille=$T --age=$A --sans-epreuves"; done; done
  for E in 1 2 3 5 6; do echo "--epreuve=$E --sans-parcours"; done; for A in 4 7 9; do echo "--epreuve=4 --age=$A --sans-parcours"; done
} | xargs -P 3 -I{} sh -c 'F="'"$D"'/journal$(echo "{}" | tr -d " ")"; '"$J"' {} > "$F.txt" 2>&1 && echo "bien   {}" || { echo "SOUCI  {}"; grep "!!" "$F.txt"; }'
