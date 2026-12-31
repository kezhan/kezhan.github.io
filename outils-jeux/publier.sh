#!/bin/bash
# bash outils-jeux/publier.sh            : arbre propre exigé. Réunit origin/pre-prod et origin/master (sans rebase), pousse pre-prod et la branche du moment. Rien ne part en ligne.
# bash outils-jeux/publier.sh en-ligne   : la même réunion, puis pousse master : le site se déploie. Deux fois par jour au plus : refusé si le dernier déploiement a moins de six heures.
# bash outils-jeux/publier.sh panne      : comme en-ligne, sans attendre. Seulement si le site en ligne est cassé.
# bash outils-jeux/publier.sh demande    : comme en-ligne, sans les six heures. Seulement si l'auteur du site a demandé lui-même, ce jour-là, une mise en ligne.
# bash outils-jeux/publier.sh quand      : dit l'âge du dernier déploiement, et ne touche à rien.
# N'emploie jamais la force. Demande : git, curl, et gh déjà connecté. Pourquoi : outils-jeux/tickets/roles/coordonner.md, « Le chemin vers le site ».
cd "$(dirname "$0")/.." || exit 1
R=repos/kezhan/kezhan.github.io/actions; U=https://kezhan.github.io; B=$(git branch --show-current); MODE=${1:-pre-prod}; ATTENTE=6
case "$MODE" in pre-prod|en-ligne|demande|panne|quand) ;; *) echo "Inconnu : $MODE. Choix : rien, en-ligne, demande, panne, quand."; exit 1;; esac
if [ "$MODE" != pre-prod ]; then
  git fetch -q origin master
  D=$(gh api "$R/runs?branch=master&per_page=1" --jq '.workflow_runs[0].created_at' 2>/dev/null); T=$(date -d "${D:-x}" +%s 2>/dev/null) || T=$(git log -1 --format=%ct origin/master)
  M=$(( ($(date +%s) - T) / 60 )); echo "Dernier déploiement : il y a $((M / 60)) h $((M % 60)) min."
  [ "$MODE" = quand ] && exit 0
  [ "$MODE" = en-ligne ] && [ $M -lt $((ATTENTE * 60)) ] && { echo "Trop tôt : $ATTENTE heures entre deux déploiements. Le travail attend dans pre-prod (bash outils-jeux/publier.sh)."; exit 1; }
fi
if [ "$MODE" = en-ligne ] || [ "$MODE" = demande ]; then    # ce que l'autre compte a ajouté depuis le contrôle ne part pas en ligne sans avoir été regardé
  git fetch -q origin pre-prod
  N=$(git log --no-merges --format='  %h %s' HEAD..origin/pre-prod); [ -n "$N" ] && { printf 'pre-prod a reçu du travail que cette branche n’a pas :\n%s\nLe réunir (bash outils-jeux/publier.sh), contrôler les jeux touchés, puis relancer.\n' "$N"; exit 1; }
fi
[ -z "$(git status --porcelain)" ] || { echo "Il reste des fichiers non commités."; exit 1; }
for i in 1 2 3; do
  git fetch -q origin master; git fetch -q origin pre-prod; A=$(git rev-parse origin/master)
  for b in pre-prod master; do git merge -q --no-edit "origin/$b" || { echo "CONFLIT avec $b : résoudre, git add, git commit --no-edit, puis relancer."; git status --short | grep '^U\|^.U'; exit 1; }; done
  git push -q origin HEAD:pre-prod && break
done
H=$(git rev-parse HEAD); [ -n "$B" ] && [ "$B" != master ] && [ "$B" != pre-prod ] && git push -q origin "HEAD:$B"
git fetch -q origin pre-prod; [ "$(git rev-parse origin/pre-prod)" = "$H" ] && echo "Dans pre-prod : $H" || { echo "pre-prod n'est pas à jour."; exit 1; }
for v in "univers/verifier.js" "univers/verifier-reseau.js" "joueurs/outils/liens.js" "outils-jeux/tickets.js verifier"; do node $v >/dev/null 2>&1 || echo "À réparer (un nouveau jeu sans sa place, son lien ou son ticket ?) : node $v"; done    # rapides, et souvent oubliés
[ "$MODE" = pre-prod ] && { echo "Rien n'est parti en ligne."; exit 0; }
git push -q origin HEAD:master; git fetch -q origin master
[ "$(git rev-parse origin/master)" = "$H" ] && echo "Poussé en ligne : $H" || { echo "master n'est pas à jour."; exit 1; }
for i in $(seq 36); do
  r=$(gh api "$R/runs?head_sha=$H&per_page=1" --jq '.workflow_runs[0]|.status+" "+(.conclusion//"")')
  case "$r" in completed*) break;; esac; sleep 12
done
echo "Déploiement : $r"
for i in $(seq 14); do curl -s "$U/academia/sw.js?$RANDOM" | cmp -s - <(git show "$H:academia/sw.js") && break; sleep 8; done
n=0; k=0    # les pages html diffèrent toujours : le déploiement y ajoute mesure.js
while read -r f; do n=$((n+1)); curl -s "$U/$f?$RANDOM" | cmp -s - <(git show "$H:$f") && k=$((k+1)) || echo "Diffère : $f"; done < <(git diff --name-only --diff-filter=d "$A" "$H" | grep -v '\.md$\|\.html$\|\.github')
echo "$k/$n fichiers identiques en ligne"
