#!/bin/bash
# bash outils-jeux/reunion/reunir.sh BRANCHE : réunit origin/BRANCHE dans la branche du moment. Arbre propre exigé. Ne publie rien.
# Les conflits de js, css et html (deux jeux inscrits au même endroit) se règlent mot à mot (fin.py, avec git ; mots.py, très lent sur les longues lignes, reste en secours) ; ceux de sources.md gardent les deux côtés (deux.py) ; les fichiers fabriqués sont refaits. Le reste est à régler à la main : rien n'est commité tant qu'il reste une marque.
# Dit ensuite les lignes de l'autre branche qui ne sont plus là (PERDU) : à regarder une par une, une ligne changée des deux côtés est normale.
cd "$(dirname "$0")/../.." || exit 1; [ -z "$(git status --porcelain)" ] || { echo "Il reste des fichiers non commités."; exit 1; }
O=origin/$1; git fetch -q origin "$1" || exit 1; git rev-parse -q --verify "$O" >/dev/null || git fetch -q origin; B=$(git merge-base HEAD "$O"); git diff --stat "$B" "$O" | cut -c1-90 | tail -40
git merge --no-ff --no-edit "$O" 2>&1 | grep "CONFLICT\|Merge made\|up to date"; U=$(git ls-files -u | cut -f2 | sort -u)
M=$(echo "$U" | grep "\.js$\|\.css$\|\.html$" | grep -v cartes-des-jeux); [ -n "$M" ] && python3 outils-jeux/reunion/fin.py $M; echo "$U" | grep -q sources.md && python3 outils-jeux/reunion/deux.py outils-jeux/sources.md
for f in $M; do case $f in *.js) node --check "$f";; esac; echo "== $f"; git diff HEAD --word-diff=porcelain -- "$f" | grep "^[+-]" | cut -c1-240; done
if git grep -q '^<<<<<<< \|^>>>>>>> '; then echo "MARQUES à régler, puis git add -A et git commit --no-edit :"; git grep -n '^<<<<<<< \|^>>>>>>> '; exit 1; fi
node cartes/outils/cartes-des-jeux.js | tail -1; node outils-jeux/carte.js | tail -1; node outils-jeux/tickets.js ranger | tail -1; git add -A; git commit -q --no-edit 2>/dev/null || git commit -qm "Réunion de $1" -m "$TICKET_SIGNATURE" 2>/dev/null
for f in $(git diff --name-only --diff-filter=AM "$B" "$O" | grep -E "\.(js|md|json|html|css)$" | grep -v "precache\|cartes-des-jeux\|CARTE.md\|A_FAIRE\|DEMANDES"); do git diff "$B" "$O" -- "$f" | grep "^+" | grep -v "^+++" | sed 's/^+//;s/?v=[0-9a-z]*//g' | while IFS= read -r l; do [ ${#l} -gt 25 ] && ! sed 's/?v=[0-9a-z]*//g' "$f" 2>/dev/null | grep -qF -- "$l" && echo "PERDU $f: ${l:0:130}"; done; done
echo "Réuni : $(git rev-parse --short HEAD). Contrôles : bash outils-jeux/reunion/controles.sh $(git rev-parse --short "$B")"
