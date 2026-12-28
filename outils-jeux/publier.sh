#!/bin/bash
# bash outils-jeux/publier.sh : arbre propre exigé. Réunit origin/master (sans rebase), pousse master et la branche du moment, attend le déploiement, compare le site en ligne aux fichiers.
# N'emploie jamais la force. Demande : git, curl, et gh déjà connecté.
cd "$(dirname "$0")/.." || exit 1
R=repos/kezhan/kezhan.github.io/actions; U=https://kezhan.github.io; B=$(git branch --show-current)
[ -z "$(git status --porcelain)" ] || { echo "Il reste des fichiers non commités."; exit 1; }
for i in 1 2 3; do
  git fetch -q origin master; A=$(git rev-parse origin/master)
  git merge -q --no-edit origin/master || { echo "CONFLIT : résoudre, git add, git commit --no-edit, puis relancer."; git status --short | grep '^U\|^.U'; exit 1; }
  git push -q origin HEAD:master && break
done
[ -n "$B" ] && [ "$B" != master ] && git push -q origin "HEAD:$B"
H=$(git rev-parse HEAD); git fetch -q origin master
[ "$(git rev-parse origin/master)" = "$H" ] && echo "Poussé : $H" || { echo "master n'est pas à jour."; exit 1; }
for i in $(seq 36); do
  r=$(gh api "$R/runs?head_sha=$H&per_page=1" --jq '.workflow_runs[0]|.status+" "+(.conclusion//"")')
  case "$r" in completed*) break;; esac; sleep 12
done
echo "Déploiement : $r"
for i in $(seq 14); do curl -s "$U/academia/sw.js?$RANDOM" | cmp -s - <(git show "$H:academia/sw.js") && break; sleep 8; done
n=0; k=0    # les pages html diffèrent toujours : le déploiement y ajoute mesure.js
while read -r f; do n=$((n+1)); curl -s "$U/$f?$RANDOM" | cmp -s - <(git show "$H:$f") && k=$((k+1)) || echo "Diffère : $f"; done < <(git diff --name-only --diff-filter=d "$A" "$H" | grep -v '\.md$\|\.html$\|\.github')
echo "$k/$n fichiers identiques en ligne"
