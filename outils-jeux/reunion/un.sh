#!/bin/bash
# un.sh SCRIPT [arguments] : lance un contrôle, dit son code et sa dernière ligne ; un échec laisse le fichier $RATE. Appelé par controles.sh.
o=$(node "$@" 2>&1); c=$?; echo "== $* code=$c $(echo "$o" | tail -1 | cut -c1-120)"
[ $c = 0 ] || { echo "$o" | grep -A4 '✗\|ÉCHEC\|RATÉ\|SOUCI\|!!\|^  ! ' | cut -c1-300 | head -14; touch "$RATE"; }
