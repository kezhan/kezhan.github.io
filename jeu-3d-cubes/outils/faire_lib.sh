#!/bin/bash
# Copie three.js (paquet npm `three`, licence MIT) dans lib/three.min.js : un seul module, sans CDN.
# À lancer depuis jeu-3d-cubes/. Le site n'a pas d'étape de build : ce fichier est rangé tel quel dans le dépôt.
set -e
T=$(mktemp -d); cp outils/three_entree.mjs "$T/"; (cd "$T" && npm init -y >/dev/null && npm install three@0.188.0 esbuild >/dev/null)
(cd "$T" && npx esbuild three_entree.mjs --bundle --format=esm --minify --legal-comments=inline --outfile=three.min.js)
cp "$T/three.min.js" lib/three.min.js; cp "$T/node_modules/three/LICENSE" lib/LICENSE-three.txt; rm -rf "$T"
