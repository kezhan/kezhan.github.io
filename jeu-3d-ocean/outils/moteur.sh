#!/bin/sh
# Refait ../moteur/three.min.js : three.js (paquet npm `three`) + GLTFLoader + SkeletonUtils.clone,
# réunis et minifiés en un seul module ES, pour que le site n'ait ni CDN ni étape de build.
# Seuls les noms dont monde.js et galerie.html se servent sont exportés : esbuild jette le reste (656 Ko au lieu de 807).
# S'il manque un nom (« T.Truc is not a constructor »), l'ajouter à la liste ci-dessous et relancer.
#   sh outils/moteur.sh        (demande node et npm ; travaille dans un dossier temporaire)
set -e
ici=$(cd "$(dirname "$0")" && pwd)
tmp=$(mktemp -d)
cd "$tmp"
npm init -y >/dev/null
npm install --no-audit --no-fund three@0.188.0 esbuild >/dev/null
cat > entree.js <<'JS'
export { AdditiveBlending, AnimationMixer, BufferAttribute, BufferGeometry, CanvasTexture, Color, ConeGeometry, DirectionalLight, DoubleSide, Euler,
  Float32BufferAttribute, FogExp2, Group, HemisphereLight, InstancedMesh, Matrix4, Mesh, MeshBasicMaterial, MeshLambertMaterial, OrthographicCamera,
  PerspectiveCamera, Plane, PlaneGeometry, PointLight, Points, Quaternion, Raycaster, SRGBColorSpace, Scene, ShaderMaterial, SpotLight, Sprite,
  SpriteMaterial, Vector2, Vector3, WebGLRenderer } from 'three';
export { GLTFLoader } from 'three/examples/jsm/loaders/GLTFLoader.js';
export { clone as clonerSquelette } from 'three/examples/jsm/utils/SkeletonUtils.js';
JS
npx esbuild entree.js --bundle --format=esm --minify --target=es2019 --legal-comments=inline --outfile="$ici/../moteur/three.min.js"
cp node_modules/three/LICENSE "$ici/../moteur/LICENSE-three.txt"
ls -l "$ici/../moteur/"
