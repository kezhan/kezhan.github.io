#!/bin/sh
# Refait ../moteur/three.min.js : three.js (paquet npm `three`) + GLTFLoader + SkeletonUtils.clone,
# réunis et minifiés en un seul module ES, pour que le site n'ait ni CDN ni étape de build.
#   sh outils/moteur.sh        (demande node et npm ; travaille dans un dossier temporaire)
set -e
ici=$(cd "$(dirname "$0")" && pwd)
tmp=$(mktemp -d)
cd "$tmp"
npm init -y >/dev/null
npm install --no-audit --no-fund three@0.188.0 esbuild >/dev/null
cat > entree.js <<'JS'
export * from 'three';
export { GLTFLoader } from 'three/examples/jsm/loaders/GLTFLoader.js';
export { clone as clonerSquelette } from 'three/examples/jsm/utils/SkeletonUtils.js';
JS
npx esbuild entree.js --bundle --format=esm --minify --target=es2019 --legal-comments=inline --outfile="$ici/../moteur/three.min.js"
cp node_modules/three/LICENSE "$ici/../moteur/LICENSE-three.txt"
ls -l "$ici/../moteur/"
