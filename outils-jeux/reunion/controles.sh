#!/bin/bash
# bash outils-jeux/reunion/controles.sh BASE ["script arguments"…] : contrôle ce qui a changé depuis BASE, plus les contrôles de tout le site, trois à la fois. Finit par TOUT PASSE ou ARRÊT (code 1).
# Les robots longs (jouer.js, par taille) se donnent en plus, un par argument. Trop long pour une commande : le lancer en arrière-plan dans un journal, et attendre la fin avant de publier.
cd "$(dirname "$0")/../.." || exit 1; ICI=outils-jeux/reunion; export RATE=$(mktemp -u); BASE=$1; shift
D=$(git diff --name-only "$BASE" HEAD | grep / | cut -d/ -f1 | sort -u | grep '^jeu-\|^univers$')
# les jeux traduits dont le code ou les textes ont changé : leurs écrans dans chaque langue
L=$({ printf '%s\n' $D; git diff --name-only "$BASE" HEAD | sed -n 's#^joueurs/textes/[a-z]*/\(jeu-.*\)\.js$#\1#p'; } | sort -u | while read -r d; do ls joueurs/textes/*/"$d".js >/dev/null 2>&1 && echo "$d"; done)
{ for d in $L; do echo "outils-jeux/langues.js ecrans $d"; done; printf '%s\n' outils-jeux/langues.js joueurs/outils/langue.js joueurs/verifier.js jeux/verifier.js outils-jeux/poids.js outils-jeux/trouver.js univers/verifier.js univers/verifier-reseau.js joueurs/outils/liens.js "outils-jeux/tickets.js verifier" outils-jeux/fumee.js
  for d in $D; do for o in tous voix petits-ecrans; do echo "outils-jeux/$o.js $d"; done; [ -f "$d/verifier.js" ] && [ "$d" != jeu-programme ] && [ "$d" != jeu-planetes ] && echo "$d/verifier.js"; done
  [[ "$D" == *jeu-planetes* ]] && for p in --serie=4 --serie=7 --serie=9 "--suite --sansmise" --mise=1180x820 --mise=1024x768 --mise=820x1180 --mise=390x844 --mise=844x390; do echo "jeu-planetes/verifier.js $p"; done
  for p in 1 2 3; do [[ "$D" == *jeu-programme* ]] && echo "jeu-programme/verifier.js --part=$p/3"; done; [ $# -gt 0 ] && printf '%s\n' "$@"; } | sort -u | xargs -P3 -L1 bash $ICI/un.sh || touch "$RATE"
[ -e "$RATE" ] && { rm -f "$RATE"; echo "ARRÊT : ne pas publier."; exit 1; }; echo "TOUT PASSE"
