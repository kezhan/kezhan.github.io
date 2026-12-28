#!/bin/bash
# bash outils-jeux/reunion/controles.sh BASE ["script arguments"…] : contrôle ce qui a changé depuis BASE, plus les contrôles de tout le site, trois à la fois. Finit par TOUT PASSE ou ARRÊT (code 1).
# Les robots longs (jouer.js, par taille) se donnent en plus, un par argument. Trop long pour une commande : le lancer en arrière-plan dans un journal, et attendre la fin avant de publier.
cd "$(dirname "$0")/../.." || exit 1; ICI=outils-jeux/reunion; export RATE=$(mktemp -u); BASE=$1; shift
D=$(git diff --name-only "$BASE" HEAD | grep / | cut -d/ -f1 | sort -u | grep '^jeu-\|^univers$')
{ printf '%s\n' joueurs/verifier.js jeux/verifier.js outils-jeux/poids.js outils-jeux/trouver.js univers/verifier.js univers/verifier-reseau.js joueurs/outils/liens.js "outils-jeux/tickets.js verifier" outils-jeux/fumee.js
  for d in $D; do for o in tous voix petits-ecrans; do echo "outils-jeux/$o.js $d"; done; [ -f "$d/verifier.js" ] && [ "$d" != jeu-programme ] && echo "$d/verifier.js"; done
  for p in 1 2 3; do [[ "$D" == *jeu-programme* ]] && echo "jeu-programme/verifier.js --part=$p/3"; done; [ $# -gt 0 ] && printf '%s\n' "$@"; } | sort -u | xargs -P3 -L1 bash $ICI/un.sh || touch "$RATE"
[ -e "$RATE" ] && { rm -f "$RATE"; echo "ARRÊT : ne pas publier."; exit 1; }; echo "TOUT PASSE"
