/* L'île des jeux en 3D.
 *
 * Ce que voit l'enfant :
 *   - une île qu'on fait tourner du doigt (ou à la souris), qu'on approche en pinçant ;
 *   - chaque jeu est un lieu : on le touche, la caméra y vole, une étiquette montre
 *     le nom et l'aperçu du jeu ; un second toucher (ou « Jouer ») ouvre le jeu ;
 *   - au doigt, si les lieux sont trop serrés pour viser (petit écran), le premier toucher approche la vue ;
 *   - l'île vit : le jour passe, les fenêtres s'allument la nuit, le train tourne,
 *     les bateaux naviguent, les cheminées fument, les moutons sautent ;
 *   - une voix dit le nom du jeu touché (bouton pour la couper, choix gardé dans localStorage « ile-des-jeux:muet »).
 *
 * Ce qui ne se voit pas : la qualité baisse seule sur un appareil lent, le dessin ralentit quand personne
 * ne touche l'île et s'arrête quand elle n'est plus à l'écran. Essais : outils/essai.js et outils/verifier.js.
 *
 * Les jeux viennent de jeux.js, les modèles de modeles/ile.glb (faits dans Blender,
 * voir outils/). La liste ordinaire (liste.js) reste la voie du clavier et des
 * lecteurs d'écran, et la page entière quand WebGL manque.
 */
import * as THREE from './lib/three.module.min.js';
import { GLTFLoader } from './lib/GLTFLoader.js';

const D = window.ILE_DES_JEUX;
const TAU = Math.PI * 2;
const $ = (id) => document.getElementById(id);
const zone = $('scene'), toile = $('toile');
const veutCalme = matchMedia('(prefers-reduced-motion: reduce)');
let calme = veutCalme.matches;                    /* mouvement réduit : ni vol, ni saut, ni baleine, et une île au ralenti */
if (veutCalme.addEventListener) veutCalme.addEventListener('change', () => { calme = veutCalme.matches; });
const V3 = (x, y, z) => new THREE.Vector3(x, y, z);
const lisse = (t) => { t = Math.min(1, Math.max(0, t)); return t * t * (3 - 2 * t); };
const SOUVENIR = 'ile-des-jeux:lieu';

function sans3d() {
  document.documentElement.classList.add('sans-3d');
}

let renderer = null;
try {
  renderer = new THREE.WebGLRenderer({antialias: true, powerPreference: 'high-performance'});
} catch (e) { renderer = null; }

/* Le modèle voyage compressé (ile.glb.gz, moins de la moitié du poids) ; un navigateur qui ne sait pas le déplier prend ile.glb.
 * Certains serveurs déplient eux-mêmes un .gz en route : on regarde donc ses deux premiers octets. */
function telecharger(url) {
  return fetch(url).then((r) => { if (!r.ok) throw new Error(url + ' : ' + r.status); return r.arrayBuffer(); });
}
function chercherModele() {
  if (typeof DecompressionStream !== 'function') return telecharger('modeles/ile.glb');
  return telecharger('modeles/ile.glb.gz').then((octets) => {
    const debut = new Uint8Array(octets, 0, 2);
    return debut[0] === 0x1f && debut[1] === 0x8b ? new Response(new Blob([octets]).stream().pipeThrough(new DecompressionStream('gzip'))).arrayBuffer() : octets;
  }).catch(() => telecharger('modeles/ile.glb'));
}

if (!renderer || !D) sans3d();
else {
  Promise.all([
    D.pret,
    chercherModele().then((octets) => new Promise((ok, non) => new GLTFLoader().parse(octets, '', ok, non)))
  ]).then(([, gltf]) => demarrer(gltf)).catch((e) => { console.error(e); D.pret.then(sans3d, sans3d); });     /* la liste d'abord, pour ne pas montrer une page vide */
}

/* ------------------------------------------------------------------------ */

function demarrer(gltf) {
  const canvas = renderer.domElement;
  canvas.setAttribute('aria-hidden', 'true');
  toile.appendChild(canvas);
  /* Le navigateur peut reprendre la carte graphique (onglet en veille, mémoire) : on attend son retour,
   * et si rien ne revient en quelques secondes, la liste ordinaire devient la page. */
  let contexte = true, attenteContexte = 0;
  canvas.addEventListener('webglcontextlost', (e) => {
    e.preventDefault();
    contexte = false;
    arreter();
    clearTimeout(attenteContexte);
    attenteContexte = setTimeout(sans3d, 4000);
  });
  canvas.addEventListener('webglcontextrestored', () => {
    clearTimeout(attenteContexte);
    contexte = true;
    document.documentElement.classList.remove('sans-3d');
    renderer.shadowMap.needsUpdate = true;
    tailler();
    reprendre();
  });
  renderer.shadowMap.type = THREE.PCFShadowMap;
  renderer.shadowMap.autoUpdate = false;

  const scene = new THREE.Scene();
  const camera = new THREE.PerspectiveCamera(34, 1, 1, 3000);
  const U = {uNuit: {value: 0}, uTemps: {value: 0}};

  /* Un seul matériau pour tout ce qui vient de Blender : couleur par sommet, facettes,
   * et les vitres (alpha 0 dans la couleur) qui s'allument avec la nuit. */
  const materiaux = [];
  function peint(couleur, sauts) {                /* sauts : les vec4 (x, z, sol, onde) des lieux fondus ensemble (voir « fondre ») */
    const m = new THREE.MeshLambertMaterial({vertexColors: true, flatShading: true, color: couleur == null ? 0xffffff : couleur});
    m.customProgramCacheKey = () => (sauts ? 'sauts' + sauts.length : 'peint');
    m.onBeforeCompile = (s) => {
      s.uniforms.uNuit = U.uNuit;
      if (sauts) {
        s.uniforms.uSauts = {value: sauts};
        s.vertexShader = `attribute float aLieu;\nuniform vec4 uSauts[${sauts.length}];\n` + s.vertexShader.replace('#include <begin_vertex>',
          `#include <begin_vertex>
          vec4 saut = uSauts[int(aLieu + 0.5)];
          transformed.xz = saut.xy + (transformed.xz - saut.xy) * (1.0 - saut.w * 0.07);
          transformed.y = saut.z + (transformed.y - saut.z) * (1.0 + saut.w * 0.14);`);
      }
      s.fragmentShader = 'uniform float uNuit;\n' + s.fragmentShader.replace('#include <emissivemap_fragment>',
        `#include <emissivemap_fragment>
        #ifdef USE_COLOR_ALPHA
          float vitre = 1.0 - vColor.a;
          diffuseColor.rgb = mix(diffuseColor.rgb, vec3(1.0, 0.8, 0.42), vitre * uNuit * 0.75);
          totalEmissiveRadiance += vitre * uNuit * vec3(1.0, 0.66, 0.25) * 1.25;
        #endif`);
    };
    materiaux.push(m);
    return m;
  }
  const MAT = peint();

  /* ----- lumières, ciel, mer ------------------------------------------- */

  const hemi = new THREE.HemisphereLight(0xffffff, 0x888888, 1.4);
  const soleil = new THREE.DirectionalLight(0xffffff, 2.4);
  soleil.castShadow = true;
  Object.assign(soleil.shadow.camera, {left: -95, right: 95, top: 95, bottom: -95, near: 60, far: 420});
  soleil.shadow.camera.updateProjectionMatrix();
  soleil.shadow.bias = -0.0012;
  scene.add(hemi, soleil, soleil.target);

  const ciel = new THREE.Mesh(new THREE.SphereGeometry(1400, 24, 12), new THREE.ShaderMaterial({
    side: THREE.BackSide, depthWrite: false,
    uniforms: {uHaut: {value: new THREE.Color()}, uBas: {value: new THREE.Color()}, uAstre: {value: V3(0, 1, 0)},
      uAstreC: {value: new THREE.Color()}, uDisque: {value: 0.9994}},
    vertexShader: 'varying vec3 vDir; void main(){ vDir = position; gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.0); }',
    fragmentShader: `uniform vec3 uHaut, uBas, uAstre, uAstreC; uniform float uDisque; varying vec3 vDir;
      void main(){
        vec3 d = normalize(vDir);
        vec3 col = mix(uBas, uHaut, pow(clamp(d.y, 0.0, 1.0), 0.5));
        float s = max(dot(d, uAstre), 0.0);
        col += uAstreC * (smoothstep(uDisque, uDisque + 0.0003, s) + pow(s, 90.0) * 0.3 + pow(s, 8.0) * 0.1);
        gl_FragColor = vec4(col, 1.0);
        #include <colorspace_fragment>
      }`
  }));
  ciel.renderOrder = -2;
  ciel.frustumCulled = false;
  scene.add(ciel);

  const etoilesGeo = new THREE.BufferGeometry();
  {
    const p = [];
    for (let i = 0; i < 520; i++) {
      const a = Math.random() * TAU, h = 0.06 + Math.random() * 0.94, r = Math.sqrt(1 - h * h);
      p.push(1300 * r * Math.cos(a), 1300 * h, 1300 * r * Math.sin(a));
    }
    etoilesGeo.setAttribute('position', new THREE.Float32BufferAttribute(p, 3));
  }
  const etoiles = new THREE.Points(etoilesGeo, new THREE.PointsMaterial({color: 0xffffff, size: 2.2, sizeAttenuation: false,
    transparent: true, opacity: 0, depthWrite: false}));
  etoiles.renderOrder = -1;
  etoiles.frustumCulled = false;
  scene.add(etoiles);

  /* La mer : un seul disque, qui suit la caméra. La distance au rivage le plus proche (la grande île et chaque îlot)
   * est calculée une fois pour toutes dans une petite carte, « uBord » (voir « le plan de l'eau » plus bas) : elle donne
   * les hauts-fonds turquoise et l'écume, au même prix pour un îlot ou pour trente. */
  const DEMI_CARTE = 112;                         /* la carte couvre de -112 à 112 */
  const mer = new THREE.Mesh(new THREE.CircleGeometry(1500, 48), new THREE.ShaderMaterial({
    uniforms: {uTemps: U.uTemps, uProfond: {value: new THREE.Color()}, uClair: {value: new THREE.Color()},
      uHorizon: {value: new THREE.Color()}, uAstre: {value: V3(0, 1, 0)}, uAstreC: {value: new THREE.Color()},
      uJour: {value: 1}, uBord: {value: null}, uBrume: {value: new THREE.Vector2(150, 900)}},
    vertexShader: 'varying vec3 vMonde; void main(){ vec4 m = modelMatrix * vec4(position, 1.0); vMonde = m.xyz; gl_Position = projectionMatrix * viewMatrix * m; }',
    fragmentShader: `uniform float uTemps, uJour; uniform vec3 uProfond, uClair, uHorizon, uAstre, uAstreC; uniform vec2 uBrume; uniform sampler2D uBord; varying vec3 vMonde;
      float hasard(vec2 p){ return fract(sin(dot(p, vec2(127.1, 311.7))) * 43758.5453); }
      void main(){
        vec2 p = vec2(vMonde.x, -vMonde.z);
        float large = texture2D(uBord, p / ${(DEMI_CARTE * 2).toFixed(1)} + 0.5).r;
        float houle = sin(p.x * 0.21 + uTemps * 0.7) * sin(p.y * 0.17 - uTemps * 0.5);
        vec3 col = mix(uClair, uProfond, smoothstep(0.5, 17.0, large + houle * 1.6));
        vec2 g = p * 0.16 + vec2(uTemps * 0.05, uTemps * 0.03);                 /* facettes */
        vec2 c = floor(g), f = fract(g);
        float tri = step(f.x + f.y, 1.0);
        float h1 = hasard(c + tri * 3.7), h2 = hasard(c * 1.7 + tri * 9.1 + 4.0);
        float scint = 0.5 + 0.5 * sin(h1 * 6.283 + uTemps * 0.9);
        col *= 0.94 + 0.12 * scint;
        vec3 n = normalize(vec3((h1 - 0.5) * 0.5, 1.0, (h2 - 0.5) * 0.5));
        vec3 v = normalize(cameraPosition - vMonde);
        float reflet = pow(max(dot(reflect(-v, n), uAstre), 0.0), 70.0);
        col += min(uAstreC, vec3(1.0)) * reflet * 0.3 * smoothstep(0.45, 0.85, uAstre.y);   /* soleil bas : pas de grands triangles roses */
        float vague = sin(large * 1.5 - uTemps * 1.3 + houle * 2.0);         /* écume */
        float ecume = smoothstep(0.82, 0.97, vague) * (1.0 - smoothstep(0.5, 6.5, large)) * 0.75;
        ecume = max(ecume, 1.0 - smoothstep(0.0, 0.55, large + 0.25 * sin(uTemps * 1.1 + p.x * 0.5 + p.y * 0.4)));
        col = mix(col, vec3(1.0) * (0.35 + 0.65 * uJour), ecume * 0.85);
        /* sous la terre, du sable : au bord des îlots les plus lointains, le modèle du terrain s'arrête un peu avant l'eau */
        col = mix(col, vec3(0.76, 0.6, 0.27) * (0.3 + 0.7 * uJour), smoothstep(-0.3, -0.9, large));
        float loin = smoothstep(uBrume.x, uBrume.y, length(vMonde.xz - cameraPosition.xz));
        col = mix(col, uHorizon, loin);
        gl_FragColor = vec4(col, 1.0);
        #include <colorspace_fragment>
      }`
  }));
  mer.rotation.x = -Math.PI / 2;
  scene.add(mer);

  /* ----- le jour qui passe ---------------------------------------------- */

  const CLES = [
    {t: 0.000, haut: '#5d8fe0', bas: '#ffc4a0', sol: '#ffc890', is: 1.4, ciel: '#d8dcff', terre: '#9a8f80', ih: 1.0, eauP: '#2b6fae', eauC: '#6fc7c9', nuit: 0.3, et: 0},
    {t: 0.070, haut: '#3f9cf2', bas: '#c8ecff', sol: '#fff1d6', is: 2.05, ciel: '#dcefff', terre: '#a7b08a', ih: 1.25, eauP: '#1f7fc4', eauC: '#5fd6d0', nuit: 0, et: 0},
    {t: 0.300, haut: '#2f8fee', bas: '#d2efff', sol: '#ffffff', is: 2.2, ciel: '#dcefff', terre: '#a7b08a', ih: 1.3, eauP: '#1b84cc', eauC: '#62dcd2', nuit: 0, et: 0},
    {t: 0.480, haut: '#3f9cf2', bas: '#c8ecff', sol: '#ffe9c4', is: 2.05, ciel: '#dcefff', terre: '#a7b08a', ih: 1.25, eauP: '#1f7fc4', eauC: '#5fd6d0', nuit: 0, et: 0},
    {t: 0.570, haut: '#4a62c0', bas: '#ffa56e', sol: '#ff9e5e', is: 1.8, ciel: '#ffd9c9', terre: '#8a7068', ih: 1.0, eauP: '#2c5ea6', eauC: '#7fb8c0', nuit: 0.5, et: 0},
    {t: 0.630, haut: '#232a6b', bas: '#b0688a', sol: '#ff9e5e', is: 0.0, ciel: '#9aa0e0', terre: '#4a4a70', ih: 0.95, eauP: '#1c3a7c', eauC: '#4a7aa8', nuit: 1, et: 0.4},
    {t: 0.680, haut: '#070d2e', bas: '#1f2c66', sol: '#a8c2ff', is: 0.7, ciel: '#7f95e0', terre: '#2a3058', ih: 1.0, eauP: '#0f2458', eauC: '#2a5a96', nuit: 1, et: 1},
    {t: 0.930, haut: '#070d2e', bas: '#1f2c66', sol: '#a8c2ff', is: 0.7, ciel: '#7f95e0', terre: '#2a3058', ih: 1.0, eauP: '#0f2458', eauC: '#2a5a96', nuit: 1, et: 1},
    {t: 0.975, haut: '#27357c', bas: '#d98a86', sol: '#a8c2ff', is: 0.0, ciel: '#a8a8e0', terre: '#505078', ih: 0.9, eauP: '#1c3a7c', eauC: '#4a7aa8', nuit: 0.8, et: 0.3}
  ];
  CLES.push(Object.assign({}, CLES[0], {t: 1}));
  const COULEURS = ['haut', 'bas', 'sol', 'ciel', 'terre', 'eauP', 'eauC'];
  CLES.forEach((c) => COULEURS.forEach((k) => { c[k] = new THREE.Color(c[k]); }));
  const DUREE_JOUR = 240;                       /* secondes pour un tour complet */
  let heure = 0.16, heureVisee = null;
  const astre = V3(0, 1, 0), tmpC = new THREE.Color();
  /* La course du soleil est tournée d'un quart de tour : à l'arrivée il éclaire l'île de côté, et non dans le dos
   * de la caméra. Les ombres se voient, les volumes se lisent. */
  const AXE_SOLEIL = V3(0, 1, 0), TOUR_SOLEIL = -1.3;

  function reglerHeure(h) {
    let i = 0;
    while (i < CLES.length - 2 && h >= CLES[i + 1].t) i++;
    const a = CLES[i], b = CLES[i + 1], k = (h - a.t) / (b.t - a.t);
    const mix = (n) => a[n] + (b[n] - a[n]) * k;
    const coul = (n, cible) => cible.copy(a[n]).lerp(b[n], k);
    const lune = h > 0.63 && h < 0.975;
    if (lune) {
      const v = (h - 0.63) / 0.345, e = 0.5 + 0.45 * Math.sin(Math.PI * v);
      astre.set(-Math.cos(Math.PI * v) * Math.cos(e) * 0.8, Math.sin(e), Math.cos(e) * 0.6).normalize();
    } else {
      const u = ((h + 0.025) % 1) / 0.655, e = 0.2 + 0.85 * Math.sin(Math.PI * u);
      astre.set(Math.cos(Math.PI * u) * Math.cos(e), Math.sin(e), Math.cos(e) * (0.25 + 0.75 * Math.sin(Math.PI * u))).normalize();
    }
    astre.applyAxisAngle(AXE_SOLEIL, TOUR_SOLEIL);
    soleil.position.copy(astre).multiplyScalar(240);
    coul('sol', soleil.color);
    soleil.intensity = mix('is');
    coul('ciel', hemi.color);
    coul('terre', hemi.groundColor);
    hemi.intensity = mix('ih');
    const mc = ciel.material.uniforms, mm = mer.material.uniforms;
    coul('haut', mc.uHaut.value);
    coul('bas', mc.uBas.value);
    mc.uAstre.value.copy(astre);
    mc.uAstreC.value.copy(soleil.color).multiplyScalar(lune ? 0.9 : 1.2);
    mc.uDisque.value = lune ? 0.9990 : 0.9994;
    coul('eauP', mm.uProfond.value);
    coul('eauC', mm.uClair.value);
    mm.uHorizon.value.copy(mc.uBas.value).lerp(mm.uProfond.value, 0.25);
    mm.uAstre.value.copy(astre);
    mm.uAstreC.value.copy(soleil.color).multiplyScalar(Math.min(1, soleil.intensity));
    U.uNuit.value = mix('nuit');
    mm.uJour.value = 1 - 0.6 * U.uNuit.value;
    etoiles.material.opacity = mix('et');
    etoiles.visible = etoiles.material.opacity > 0.01;
    renderer.setClearColor(tmpC.copy(mc.uBas.value));
  }

  /* ----- le modèle ------------------------------------------------------ */

  const racine = gltf.scene;
  const modeles = {};
  racine.updateMatrixWorld(true);
  racine.traverse((o) => {
    if (!o.isMesh) return;
    /* le fichier ne porte pas de normales (les facettes se calculent à l'écran), mais les ombres en veulent */
    if (!o.geometry.attributes.normal) o.geometry.computeVertexNormals();
    o.material = MAT; o.castShadow = true; o.receiveShadow = true;
  });
  racine.children.slice().forEach((o) => {
    if (o.name.indexOf('modele_') === 0) { modeles[o.name.slice(7)] = o; racine.remove(o); }
  });
  scene.add(racine);
  const plan = (racine.getObjectByName('plan') || {userData: {}}).userData;
  const terrain = racine.getObjectByName('terrain');

  /* Le plan de l'eau : où finit la terre. Le rivage de la grande île suit la formule de outils/lieux.py ; les îlots se
   * reconnaissent seuls (un lieu posé au-delà de ce rivage) : un îlot de plus dans le modèle n'a rien à changer ici. */
  const RIVAGE = plan.rivage || [54, 2.6, 1.8], RAYON_ILOT = 6.6;
  const ILOTS = racine.children.filter((o) => o.name.indexOf('lieu_') === 0 && o.name !== 'lieu_pont')
    .map((o) => ({x: o.position.x, z: o.position.z}))
    .filter((o) => { const a = Math.atan2(-o.z, o.x); return Math.hypot(o.x, o.z) > RIVAGE[0] + RIVAGE[1] * Math.sin(3 * a + 1) + RIVAGE[2] * Math.sin(5 * a + 2.3) + 4; });
  const LARGE = ILOTS.reduce((m, o) => Math.max(m, Math.hypot(o.x, o.z) + RAYON_ILOT), RIVAGE[0] + RIVAGE[1] + RIVAGE[2]);   /* au-delà, plus aucune terre */
  function auLarge(x, z) {                        /* la distance à la terre la plus proche (négative à terre) */
    const a = Math.atan2(-z, x);
    let d = Math.hypot(x, z) - (RIVAGE[0] + RIVAGE[1] * Math.sin(3 * a + 1) + RIVAGE[2] * Math.sin(5 * a + 2.3));
    for (const o of ILOTS) d = Math.min(d, Math.hypot(x - o.x, z - o.z) - RAYON_ILOT);
    return d;
  }
  {
    const n = 256, carte = new Uint16Array(n * n), pas = 2 * DEMI_CARTE / n;
    for (let j = 0; j < n; j++) for (let i = 0; i < n; i++) {
      carte[j * n + i] = THREE.DataUtils.toHalfFloat(auLarge((i + 0.5) * pas - DEMI_CARTE, DEMI_CARTE - (j + 0.5) * pas));
    }
    const tx = new THREE.DataTexture(carte, n, n, THREE.RedFormat, THREE.HalfFloatType);
    tx.minFilter = tx.magFilter = THREE.LinearFilter;
    tx.needsUpdate = true;
    mer.material.uniforms.uBord.value = tx;
  }

  /* Tout ce qui ne bouge pas (le terrain, le décor, les lieux) est fondu en un seul lot de sommets, découpé en
   * carrés que la carte graphique dessine chacun d'un coup : une vingtaine d'appels de dessin au lieu d'un par lieu, et de
   * près les carrés hors du champ sont sautés. Les objets d'origine restent dans la scène sans être dessinés (calque 1) :
   * ils servent à viser, et portent les pièces qui tournent. Un lieu qui saute se déforme dans le shader (« uSauts »). */
  const CALQUE_VISEE = 1;
  const sauts = [new THREE.Vector4(0, 0, 0, 0)];            /* la case 0 : ce qui ne saute jamais */
  {
    const objets = racine.children.filter((o) => o.isMesh);
    let nS = 0, nI = 0;
    objets.forEach((o) => { nS += o.geometry.attributes.position.count; nI += (o.geometry.index || o.geometry.attributes.position).count; });
    const P = new Float32Array(nS * 3), N = new Int8Array(nS * 4), C = new Uint8Array(nS * 4), Q = new Uint8Array(nS * 4);
    const COTE = 38, secteurs = new Map();        /* plus petit : plus d'appels ; plus grand : plus de triangles dessinés hors du champ */
    const p = V3(), nor = V3();
    let base = 0;
    objets.forEach((o) => {
      const g = o.geometry, ap = g.attributes.position, an = g.attributes.normal, ac = g.attributes.color, m3 = new THREE.Matrix3().getNormalMatrix(o.matrixWorld);
      let k = 0;
      if (o.name.indexOf('lieu_') === 0) { k = sauts.length; sauts.push(new THREE.Vector4(o.position.x, o.position.z, o.position.y, 0)); o.userData.saut = sauts[k]; }
      for (let i = 0; i < ap.count; i++) {
        const v = base + i;
        p.fromBufferAttribute(ap, i).applyMatrix4(o.matrixWorld).toArray(P, v * 3);
        nor.fromBufferAttribute(an, i).applyMatrix3(m3).normalize();
        N[v * 4] = nor.x * 127; N[v * 4 + 1] = nor.y * 127; N[v * 4 + 2] = nor.z * 127;
        C[v * 4] = Math.round(ac.getX(i) * 255); C[v * 4 + 1] = Math.round(ac.getY(i) * 255); C[v * 4 + 2] = Math.round(ac.getZ(i) * 255);
        C[v * 4 + 3] = ac.itemSize > 3 ? Math.round(ac.getW(i) * 255) : 255;
        Q[v * 4] = k;
      }
      const n = (g.index || ap).count, ix = g.index;
      for (let i = 0; i < n; i += 3) {
        const a = base + (ix ? ix.getX(i) : i), b = base + (ix ? ix.getX(i + 1) : i + 1), c = base + (ix ? ix.getX(i + 2) : i + 2);
        const x = (P[a * 3] + P[b * 3] + P[c * 3]) / 3, z = (P[a * 3 + 2] + P[b * 3 + 2] + P[c * 3 + 2]) / 3;
        const cle = Math.round(x / COTE) * 100 + Math.round(z / COTE);
        if (!secteurs.has(cle)) secteurs.set(cle, []);
        secteurs.get(cle).push(a, b, c);
      }
      base += ap.count;
      o.layers.set(CALQUE_VISEE);
    });
    const attributs = {position: new THREE.BufferAttribute(P, 3), normal: new THREE.BufferAttribute(N, 4, true),
      color: new THREE.BufferAttribute(C, 4, true), aLieu: new THREE.BufferAttribute(Q, 4)};
    const mat = peint(null, sauts);
    secteurs.forEach((t) => {
      const g = new THREE.BufferGeometry(), boite = new THREE.Box3();
      Object.keys(attributs).forEach((n) => g.setAttribute(n, attributs[n]));
      g.setIndex(new THREE.BufferAttribute(new Uint32Array(t), 1));
      t.forEach((v) => boite.expandByPoint(p.fromArray(P, v * 3)));     /* les sommets du secteur seulement, pas tout le lot */
      g.boundingBox = boite;
      g.boundingSphere = boite.getBoundingSphere(new THREE.Sphere());
      const m = new THREE.Mesh(g, mat);
      m.castShadow = m.receiveShadow = true;
      m.matrixAutoUpdate = false;
      scene.add(m);
    });
  }

  function semer(modele, liste, ombre) {
    const n = Math.floor(liste.length / 5);
    const im = new THREE.InstancedMesh(modele.geometry, MAT, n);
    const m = new THREE.Matrix4(), q = new THREE.Quaternion(), haut = V3(0, 1, 0);
    let saute = 7;                                /* rangés en ordre dispersé : en mode allégé on n'en dessine que les premiers, sans vider un coin de l'île */
    while (n % saute === 0) saute += 2;
    for (let k = 0; k < n; k++) {
      const i = k * saute % n, s = liste[i * 5 + 3];
      q.setFromAxisAngle(haut, liste[i * 5 + 4]);
      m.compose(V3(liste[i * 5], liste[i * 5 + 1] - 0.05, liste[i * 5 + 2]), q, V3(s, s, s));
      im.setMatrixAt(k, m);
    }
    im.userData.tous = n;
    im.castShadow = ombre !== false;
    im.receiveShadow = true;
    scene.add(im);
    return im;
  }
  const arbres = [['pin', plan.pins], ['feuillu', plan.feuillus], ['palmier', plan.palmiers]].filter((x) => x[1] && x[1].length).map((x) => semer(modeles[x[0]], x[1]));

  /* ----- les lieux ------------------------------------------------------ */

  const lieux = [];                               /* les lieux qui portent un jeu */
  const quartiers = {};
  D.quartiers.forEach((q) => { quartiers[q.id] = Object.assign({lieux: []}, q); });
  D.jeux.forEach((jeu) => {
    if (!jeu.lieu) return;
    const obj = racine.getObjectByName('lieu_' + jeu.lieu);
    if (!obj) { console.warn('jeux.js : le lieu « ' + jeu.lieu + ' » n\'existe pas sur l\'île (' + jeu.dossier + ')'); return; }
    if (lieux.some((l) => l.nom === jeu.lieu)) { console.warn('jeux.js : le lieu « ' + jeu.lieu + ' » porte déjà un jeu'); return; }
    const boite = new THREE.Box3().setFromObject(obj);
    const taille = boite.getSize(V3());
    const centre = boite.getCenter(V3());
    const l = {nom: jeu.lieu, jeu, obj, boite, ouvert: !!jeu.enLigne, url: '../' + jeu.dossier + '/', centre,
      haut: boite.max.y, bas: boite.min.y, rayon: Math.max(taille.x, taille.z, taille.y * 0.8) / 2,
      titre: D.lieux[jeu.lieu] || jeu.titre, quartier: quartiers[jeu.quartier] || D.quartiers[0], saut: 0};
    if (jeu.lieu === 'pont') { l.centre.y = 3; l.bas = 1.5; }
    const sol = obj.position;
    l.az = jeu.lieu === 'observatoire' ? 0.25 : Math.atan2(sol.x, sol.z) + (jeu.lieu === 'pont' ? 1.25 : 0.3);   /* le pont se regarde de profil */
    lieux.push(l);
    if (quartiers[jeu.quartier]) quartiers[jeu.quartier].lieux.push(l);
  });

  /* une étoile dorée tourne au-dessus de chaque jeu ouvert ; une barrière garde les lieux en chantier */
  const ouverts = lieux.filter((l) => l.ouvert);
  const etoilesLieux = new THREE.InstancedMesh(modeles.etoile.geometry,
    new THREE.MeshLambertMaterial({color: 0xffd23f, emissive: 0xffa600, emissiveIntensity: 0.75, flatShading: true}), Math.max(1, ouverts.length));
  etoilesLieux.count = ouverts.length;
  etoilesLieux.frustumCulled = false;
  scene.add(etoilesLieux);
  lieux.filter((l) => !l.ouvert).forEach((l) => {
    const b = modeles.chantier.clone();
    const local = l.obj.geometry.boundingBox || (l.obj.geometry.computeBoundingBox(), l.obj.geometry.boundingBox);
    if (l.nom === 'pont') b.position.set(0, 2.9, 0); else b.position.set(0, 0, Math.min(local.max.z, 4.2) + 0.9);
    l.obj.add(b);
  });

  /* ----- la vie de l'île ------------------------------------------------ */

  const bouge = (nom) => racine.getObjectByName(nom);
  const aiguilleH = bouge('aiguille_h'), aiguilleM = bouge('aiguille_m');
  /* tout objet « tourne_<nom> » tourne seul : son axe et sa vitesse sont écrits dans le modèle (outils/lieux.py) */
  const tournants = [];
  racine.traverse((o) => { if (o.name.indexOf('tourne_') === 0) tournants.push([o, o.userData.axe === 'y' ? 'y' : 'z', +o.userData.vitesse || 1]); });
  const ballon = bouge('flotte_ballon');
  const ballonY = ballon ? ballon.position.y : 0;

  /* fumée : de petites boules à facettes qui montent et grossissent */
  const N_FUMEE = 70;
  const fumee = new THREE.InstancedMesh(new THREE.IcosahedronGeometry(1, 0),
    new THREE.MeshLambertMaterial({color: 0xffffff, flatShading: true}), N_FUMEE);
  fumee.frustumCulled = false;
  scene.add(fumee);
  const bouffees = [];
  for (let i = 0; i < N_FUMEE; i++) bouffees.push({p: V3(), v: V3(), age: 1, vie: 1, taille: 0});
  let prochaineBouffee = 0;
  function souffler(p, taille, vx, vy, vz, vie) {
    const b = bouffees[prochaineBouffee];
    prochaineBouffee = (prochaineBouffee + 1) % N_FUMEE;
    b.p.copy(p); b.v.set(vx, vy, vz); b.age = 0; b.vie = vie || 3; b.taille = taille;
  }
  const cheminees = [];
  racine.traverse((o) => { if (o.name.indexOf('fumee_') === 0) cheminees.push({p: o.getWorldPosition(V3()), taille: +o.userData.taille || 0.3}); });

  /* le petit train : une locomotive et trois wagons sur la voie ronde, avec un arrêt en gare */
  const RAIL = plan.rail ? plan.rail[0] : 17, RAIL_Y = (plan.rail ? plan.rail[1] : 2.12) + 0.14;
  const train = [];
  {
    const teintes = [null, 0xf6c85f, 0x5daa5a, 0x4a90d9];
    teintes.forEach((c, i) => {
      const o = (i ? modeles.wagon : modeles.loco).clone();
      if (c) o.material = peint(c);
      scene.add(o);
      train.push(o);
    });
  }
  const GARE = 235 * Math.PI / 180 + 0.12;
  let trainA = GARE - 2.4, trainArret = 0, trainV = 0;

  /* voiliers */
  const voiliers = [0xe2574c, 0x4a90d9, 0xf6c85f].map((c, i) => {
    const o = modeles.voilier.clone();
    o.material = peint(new THREE.Color(c).lerp(new THREE.Color(0xffffff), 0.25));
    o.scale.setScalar(1.5);
    scene.add(o);
    return {o, r: LARGE + 8 + i * 9, a: i * 2.3 + 0.6, v: (i % 2 ? -1 : 1) * (0.032 - i * 0.006)};
  });

  /* nuages */
  const N_NUAGES = 11;
  const nuages = new THREE.InstancedMesh(modeles.nuage.geometry, new THREE.MeshLambertMaterial({color: 0xffffff, flatShading: true}), N_NUAGES);
  nuages.frustumCulled = false;
  scene.add(nuages);
  const nuagesEtat = [];
  for (let i = 0; i < N_NUAGES; i++) {
    nuagesEtat.push({x: -260 + (i * 520) / N_NUAGES + Math.sin(i * 7) * 20, y: 36 + (i * 37 % 22), z: -150 + (i * 97 % 300), s: 3 + (i * 13 % 5) * 0.9, v: 1.6 + (i % 3) * 0.6, k: 0});
  }

  /* moutons, canards, mouettes, baleine. Chaque espèce est dessinée d'un seul coup (InstancedMesh) : un appel de
   * dessin pour tous les moutons, un pour les canards, trois pour les mouettes (le corps et chaque aile). */
  const troupeau = (modele, n, ombre) => {
    const im = new THREE.InstancedMesh(modele.geometry, MAT, Math.max(1, n));
    im.count = n; im.castShadow = !!ombre; im.receiveShadow = true; im.frustumCulled = false;
    scene.add(im);
    return im;
  };
  const moutons = [];
  for (let i = 0; plan.moutons && i + 3 < plan.moutons.length; i += 4) {
    moutons.push({p: V3(plan.moutons[i], plan.moutons[i + 1], plan.moutons[i + 2]), y: plan.moutons[i + 1], tour: plan.moutons[i + 3], phase: i * 1.7});
  }
  const moutonsIM = troupeau(modeles.mouton, moutons.length, true);
  const canards = [];
  if (plan.mare) for (let i = 0; i < 3; i++) canards.push({a: i * 2.1, r: 0.8 + i * 0.45});
  const canardsIM = troupeau(modeles.canard, canards.length, false);
  const mouettes = [];
  const aileG = modeles.mouette.getObjectByName('aile_g'), aileD = modeles.mouette.getObjectByName('aile_d');
  const nidPhare = plan.ilot ? V3(plan.ilot[0], 0, plan.ilot[1]) : V3(57, 0, 10);
  const nidPort = racine.getObjectByName('lieu_port') ? racine.getObjectByName('lieu_port').position.clone().setY(0) : V3(-28, 0, -38);
  for (let i = 0; i < 6; i++) {
    mouettes.push({c: i < 3 ? nidPhare : nidPort, r: 7 + i * 2.2, a: i * 1.3, h: 13 + (i % 3) * 2.5, v: 0.5 + (i % 2) * 0.18});   /* autour du phare, autour du port */
  }
  const mouettesIM = [modeles.mouette, aileG, aileD].map((m) => troupeau(m, mouettes.length, false));
  const aile = new THREE.Matrix4(), bat4 = new THREE.Matrix4(), euler = new THREE.Euler();
  const baleine = modeles.baleine.clone();
  baleine.visible = false;
  baleine.traverse((x) => { x.castShadow = false; });
  scene.add(baleine);
  const baleineEtat = {t: -6, a: 0, r: 0, la: false};
  /* la baleine ne saute qu'en eau libre, là où on la voit : loin des rivages, des îlots, du ponton et des voiliers */
  function placerBaleine() {
    for (let essai = 0; essai < 40; essai++) {
      const a = Math.random() * TAU, r = 60 + Math.random() * (LARGE + 8 - 60);
      if (![0, 0.06, 0.12].every((d) => auLarge(r * Math.cos(a + d), r * Math.sin(a + d)) > 6.5)) continue;
      if (Math.hypot(r * Math.cos(a) - nidPort.x, r * Math.sin(a) - nidPort.z) < 20) continue;
      if (voiliers.some((b) => [0, 3.2].some((s) => Math.hypot(b.r * Math.cos(b.a + b.v * s) - r * Math.cos(a), b.r * Math.sin(b.a + b.v * s) - r * Math.sin(a)) < 14))) continue;
      tmpB.set(r * Math.cos(a), 1, r * Math.sin(a)).project(camera);
      if (tmpB.z > 1 || Math.abs(tmpB.x) > 0.85 || Math.abs(tmpB.y) > 0.7) continue;
      baleineEtat.a = a; baleineEtat.r = r;
      return true;
    }
    return false;
  }

  /* halos des lampes, la nuit, et faisceau du phare */
  const halo = (() => {
    const c = document.createElement('canvas');
    c.width = c.height = 64;
    const g = c.getContext('2d'), d = g.createRadialGradient(32, 32, 0, 32, 32, 32);
    d.addColorStop(0, 'rgba(255,236,170,1)'); d.addColorStop(0.3, 'rgba(255,200,90,.55)'); d.addColorStop(1, 'rgba(255,170,60,0)');
    g.fillStyle = d; g.fillRect(0, 0, 64, 64);
    return new THREE.CanvasTexture(c);
  })();
  const lampesGeo = new THREE.BufferGeometry();
  const phareLampe = bouge('phare_lampe') ? bouge('phare_lampe').getWorldPosition(V3()) : null;
  lampesGeo.setAttribute('position', new THREE.Float32BufferAttribute((plan.lampes || []).concat(phareLampe ? phareLampe.toArray() : []), 3));
  const lampes = new THREE.Points(lampesGeo, new THREE.PointsMaterial({map: halo, size: 7, transparent: true, opacity: 0,
    depthWrite: false, blending: THREE.AdditiveBlending}));
  lampes.frustumCulled = false;
  scene.add(lampes);
  let faisceau = null;
  if (phareLampe) {
    faisceau = new THREE.Group();
    const geo = new THREE.ConeGeometry(3.6, 62, 12, 1, true);
    geo.translate(0, -31, 0);
    geo.rotateZ(Math.PI / 2 + 0.11);            /* un peu vers le haut : il passe au-dessus des toits */
    const mat = new THREE.MeshBasicMaterial({color: 0xfff0b0, transparent: true, opacity: 0, depthWrite: false,
      blending: THREE.AdditiveBlending, side: THREE.DoubleSide});
    const c1 = new THREE.Mesh(geo, mat), c2 = new THREE.Mesh(geo, mat);
    c2.rotation.y = Math.PI;
    faisceau.add(c1, c2);
    faisceau.position.copy(phareLampe);
    scene.add(faisceau);
  }

  /* l'anneau sous le lieu choisi */
  const anneau = new THREE.Mesh(new THREE.RingGeometry(0.86, 1, 40), new THREE.MeshBasicMaterial({color: 0xffe066, transparent: true,
    opacity: 0.9, depthWrite: false, side: THREE.DoubleSide}));
  anneau.rotation.x = -Math.PI / 2;
  anneau.visible = false;
  scene.add(anneau);

  const mat4 = new THREE.Matrix4(), quat = new THREE.Quaternion(), ech = V3(), pos = V3(), tmpA = V3(), tmpB = V3(), AXE_Y = V3(0, 1, 0);

  let tVie = 0;
  function vivre(dt) {
    if (calme) dt *= 0.3;                         /* mouvement réduit : tout va au ralenti, et rien ne saute */
    const t = tVie += dt;
    const maintenant = new Date();
    if (aiguilleM) {
      aiguilleM.rotation.z = -(maintenant.getMinutes() + maintenant.getSeconds() / 60) / 60 * TAU;
      aiguilleH.rotation.z = -((maintenant.getHours() % 12) + maintenant.getMinutes() / 60) / 12 * TAU;
    }
    tournants.forEach((x) => { if (x[1] === 'y') x[0].rotateY(dt * x[2]); else x[0].rotateZ(dt * x[2]); });   // sur son propre axe : le globe est penché
    if (ballon) { ballon.position.y = ballonY + Math.sin(t * 0.7) * 0.6; ballon.rotation.y = Math.sin(t * 0.3) * 0.4; }

    /* étoiles des jeux ouverts */
    const loupe = Math.min(2, Math.max(1, etat.dist * 7 / foyer()));
    ouverts.forEach((l, i) => {
      /* de très loin (téléphone debout) l'étoile grossit pour rester visible ; dans un quartier, seules les siennes brillent */
      const s = etat.quartier && etat.quartier !== l.quartier ? 0 : (etat.lieu === l ? 2.1 : 1.6) * loupe * (calme ? 1 : 1 + 0.08 * Math.sin(t * 3 + i));
      quat.setFromAxisAngle(AXE_Y, (calme ? 0 : t * 1.6) + i);
      mat4.compose(pos.set(l.centre.x, l.haut + 1.2 + 0.8 * loupe + (calme ? 0 : Math.sin(t * 2 + i * 1.3) * 0.3), l.centre.z), quat, ech.set(s, s, s));
      etoilesLieux.setMatrixAt(i, mat4);
    });
    etoilesLieux.instanceMatrix.needsUpdate = true;

    /* le lieu touché fait un petit saut */
    lieux.forEach((l) => {
      if (l.saut > 0) {
        l.saut = Math.max(0, l.saut - dt * 1.9);
        const k = 1 - l.saut, onde = Math.sin(k * Math.PI * 3) * (1 - k);
        l.obj.scale.set(1 - onde * 0.07, 1 + onde * 0.14, 1 - onde * 0.07);     /* les pièces qui tournent suivent */
        l.obj.userData.saut.w = onde;
      }
    });
    if (anneau.visible) {
      const s = anneau.userData.r * (calme ? 1 : 1 + 0.04 * Math.sin(t * 4));
      anneau.scale.set(s, s, s);
    }

    /* train */
    const versGare = ((GARE - trainA) % TAU + TAU) % TAU;
    if (trainArret > 0) { trainArret -= dt; trainV = 0; }
    else {
      const cible = versGare < 0.5 ? 0.06 + versGare * 0.5 : 0.3;
      trainV += (cible - trainV) * Math.min(1, dt * 1.5);
      const avant = versGare;
      trainA += trainV * dt;
      if (avant < 0.02 || avant - trainV * dt < 0) trainArret = calme ? 6 : 3.5;
    }
    train.forEach((o, i) => {
      const a = trainA - i * 2.85 / RAIL;
      o.position.set(RAIL * Math.cos(a), RAIL_Y, -RAIL * Math.sin(a));
      o.rotation.y = a + Math.PI / 2;
    });
    fumeeHorloge += dt;
    if (fumeeHorloge > 0.28) {
      fumeeHorloge = 0;
      if (trainV > 0.03) {
        const a = trainA + 0.95 / RAIL;
        souffler(pos.set(RAIL * Math.cos(a), RAIL_Y + 2.3, -RAIL * Math.sin(a)), 0.34, 0, 1.5, 0, 2.2);
      }
      fumeeTour = (fumeeTour + 1) % 3;
      if (fumeeTour === 0) cheminees.forEach((c) => souffler(c.p, c.taille, 0.25, 1.0, 0.1, 3.6));
    }
    bouffees.forEach((b, i) => {
      b.age += dt;
      const k = b.age / b.vie;
      let s = 0;
      if (k < 1) {
        b.p.addScaledVector(b.v, dt);
        b.v.x += dt * 0.25;
        s = b.taille * (0.5 + 2.2 * k) * Math.min(1, (1 - k) * 2.5) * Math.min(1, k * 8);
      }
      mat4.compose(b.p, quat.identity(), ech.set(s, s, s));
      fumee.setMatrixAt(i, mat4);
    });
    fumee.instanceMatrix.needsUpdate = true;

    voiliers.forEach((b, i) => {
      b.a += b.v * dt;
      b.o.position.set(b.r * Math.cos(b.a), 0.1 + Math.sin(t * 1.2 + i * 2) * 0.18, b.r * Math.sin(b.a));
      b.o.rotation.set(Math.sin(t * 0.9 + i) * 0.07, -b.a - (b.v > 0 ? Math.PI / 2 : -Math.PI / 2), Math.sin(t * 1.1 + i * 3) * 0.05);
    });

    /* un nuage qui cacherait l'archipel (vu d'ici, il est devant une terre) rétrécit jusqu'à disparaître */
    nuagesEtat.forEach((n, i) => {
      n.x += n.v * dt;
      if (n.x > 280) n.x = -280;
      pos.set(n.x, n.y, n.z);
      let veut = 1;
      if (camera.position.y > n.y) {              /* où tombe, sur la mer, le regard qui passe par ce nuage ? */
        tmpB.copy(pos).sub(camera.position).multiplyScalar(camera.position.y / (camera.position.y - n.y)).add(camera.position);
        const grossi = camera.position.y / (camera.position.y - n.y);
        veut = lisse((Math.hypot(tmpB.x, tmpB.z) - LARGE - n.s * 3.5 * grossi) / (n.s * 3 * grossi));
      } else veut = lisse((Math.hypot(n.x, n.z) - LARGE) / 40);
      n.k += (veut - n.k) * Math.min(1, (calme ? 10 : 3) * dt);
      const s = n.s * n.k;
      mat4.compose(pos, quat.identity(), ech.set(s, s * 0.8, s));
      nuages.setMatrixAt(i, mat4);
    });
    nuages.instanceMatrix.needsUpdate = true;

    moutons.forEach((m, i) => {
      const cycle = (t * 0.5 + m.phase) % 7;
      const saute = !calme && cycle < 1.2 ? Math.abs(Math.sin(cycle / 1.2 * Math.PI * 2)) : 0;
      m.p.y = m.y + saute * 0.45;
      if (saute > 0) m.tour += dt * 0.6;
      mat4.compose(m.p, quat.setFromAxisAngle(AXE_Y, m.tour), ech.set(1, 1, 1));
      moutonsIM.setMatrixAt(i, mat4);
    });
    moutonsIM.instanceMatrix.needsUpdate = true;
    canards.forEach((c, i) => {
      c.a += dt * 0.35;
      pos.set(plan.mare[0] + c.r * Math.cos(c.a), plan.mare[1] + Math.sin(t * 2 + c.r * 5) * 0.02, plan.mare[2] + c.r * Math.sin(c.a));
      mat4.compose(pos, quat.setFromAxisAngle(AXE_Y, -c.a - Math.PI / 2), ech.set(1, 1, 1));
      canardsIM.setMatrixAt(i, mat4);
    });
    canardsIM.instanceMatrix.needsUpdate = true;
    mouettes.forEach((m, i) => {
      m.a += m.v * dt;
      pos.set(m.c.x + m.r * Math.cos(m.a), m.h + Math.sin(t * 0.6 + i) * 1.2, m.c.z + m.r * Math.sin(m.a));
      mat4.compose(pos, quat.setFromEuler(euler.set(0.25, -m.a - Math.PI / 2, 0)), ech.set(1.6, 1.6, 1.6));
      mouettesIM[0].setMatrixAt(i, mat4);
      const bat = Math.sin(t * 7 + i * 2) * 0.55;
      [aileG, aileD].forEach((a, k) => {              /* chaque aile : sa place sur le corps, puis son battement */
        if (!a) return;
        aile.compose(a.position, a.quaternion, a.scale).multiply(bat4.makeRotationX(k ? -bat : bat)).premultiply(mat4);
        mouettesIM[k + 1].setMatrixAt(i, aile);
      });
    });
    mouettesIM.forEach((im) => { im.instanceMatrix.needsUpdate = true; });

    /* la baleine saute de temps en temps */
    baleineEtat.t += dt;
    if (baleineEtat.t > 16) {
      baleineEtat.t = 0;
      baleineEtat.la = !calme && placerBaleine();
    }
    const kb = baleineEtat.t / 3.2;
    baleine.visible = baleineEtat.la && kb >= 0 && kb < 1;
    if (baleine.visible) {
      const a = baleineEtat.a + kb * 0.12;
      baleine.position.set(baleineEtat.r * Math.cos(a), -2.2 + 5.6 * Math.sin(kb * Math.PI), baleineEtat.r * Math.sin(a));
      baleine.rotation.set(0, -a - Math.PI / 2, 0);
      baleine.rotateZ(1.1 - kb * 2.2);
      if (kb > 0.86 && !baleineEtat.plouf) {
        baleineEtat.plouf = true;
        for (let i = 0; i < 6; i++) souffler(baleine.position, 0.5, Math.cos(i) * 1.4, 2.6, Math.sin(i) * 1.4, 1.3);
      }
    } else baleineEtat.plouf = false;

    const nuit = U.uNuit.value;
    lampes.material.opacity = nuit * 0.95;
    lampes.visible = nuit > 0.02;
    if (faisceau) {
      faisceau.visible = nuit > 0.05;
      faisceau.children[0].material.opacity = nuit * 0.11;
      faisceau.rotation.y += dt * 0.7;
    }
  }
  let fumeeHorloge = 0, fumeeTour = 0;

  /* ----- la caméra ------------------------------------------------------ */

  const etat = {az: 0.35, pol: 0.98, dist: 130, cible: V3(6, 2.5, 0), ox: 0, oy: 0,   /* où est la caméra */
    lieu: null, quartier: null, pres: false};       /* pres : la vue s'est approchée d'un coin de l'île, sans lieu choisi */
  let vol = null;                                 /* le vol en cours : {t, duree, de, a} */
  let inertie = 0, repos = 0;
  let large = 1, haut = 1;

  /* le foyer : combien de pixels fait, à une unité de distance, une unité de l'île */
  function foyer() { return haut / (2 * Math.tan(camera.fov * Math.PI / 360)); }

  /* Le cadre libre de l'écran, entre les boutons : les tangentes des quatre bords du regard. */
  function cadre(avecRetour) {
    const z = zone.getBoundingClientRect(), f = foyer();
    const h = zone.querySelector('.barre').getBoundingClientRect(), b = $('quartiers').getBoundingClientRect();
    const m = {g: 14, d: 14, h: (h.height ? h.bottom - z.top : 66) + 8, b: (b.height ? z.bottom - b.top : 76) + 4};
    if (avecRetour) {                             /* « Toute l'île » prend un coin de plus : en haut d'un écran debout, à gauche d'un écran couché */
      const r = $('retour').getBoundingClientRect();
      if (r.width && large < haut) m.h = Math.max(m.h, r.bottom - z.top + 8);
      else if (r.width) m.g = r.right - z.left + 8;
    }
    return {g: (large / 2 - m.g) / f, d: (large / 2 - m.d) / f, h: Math.max(20, haut / 2 - m.h) / f, b: Math.max(20, haut / 2 - m.b) / f};
  }
  /* La place la plus proche d'où l'on voit tous ces points dans le cadre, en regardant depuis (az, pol). `points` : une
   * suite plate de x, y, z. Chaque bord du cadre donne une droite à ne pas franchir : le recul se calcule d'un coup.
   * Rend la caméra dans son propre repère (à droite, en haut, en arrière), avec le recul que demandent largeur et hauteur. */
  function reculer(points, az, pol, c) {
    const sa = Math.sin(az), ca = Math.cos(az), sp = Math.sin(pol), cp = Math.cos(pol);
    let d = -1e9, g = -1e9, h = -1e9, b = -1e9;
    for (let i = 0; i < points.length; i += 3) {
      const x = points[i], y = points[i + 1], z = points[i + 2], u = x * sa + z * ca;
      const cx = x * ca - z * sa, cy = y * sp - u * cp, cz = y * cp + u * sp;
      d = Math.max(d, cx + c.d * cz); g = Math.max(g, -cx + c.g * cz);
      h = Math.max(h, cy + c.h * cz); b = Math.max(b, -cy + c.b * cz);
    }
    const enLargeur = (d + g) / (c.d + c.g), enHauteur = (h + b) / (c.h + c.b), z = Math.max(enLargeur, enHauteur);
    return {enLargeur, enHauteur, z, x: (d - c.d * z + c.g * z - g) / 2, y: (h - c.h * z + c.b * z - b) / 2};
  }

  /* Tout l'archipel. L'île tourne : on cadre ce que chaque lieu balaie en faisant le tour, pour que rien ne sorte jamais du
   * cadre. Sur un écran haut on regarde de plus haut, tant que la largeur commande : les lieux s'écartent d'autant. */
  const ronde = [];
  {
    const bords = ILOTS.map((o) => [Math.hypot(o.x, o.z) + RAYON_ILOT, 0]).concat(lieux.map((l) => [Math.hypot(l.centre.x, l.centre.z), l.haut + 3]));
    const utiles = bords.filter((p) => !bords.some((q) => q !== p && q[0] >= p[0] && q[1] >= p[1] && (q[0] > p[0] || q[1] > p[1])));
    utiles.forEach((p) => { for (let i = 0; i < 24; i++) ronde.push(p[0] * Math.cos(i / 24 * TAU), p[1], p[0] * Math.sin(i / 24 * TAU)); });
  }
  let ensemble = null, ensemblePour = '';
  function vueIle() {
    const c = cadre(false), cle = [large, haut, c.h, c.b].join();
    if (cle !== ensemblePour) {
      ensemblePour = cle;
      let pol = 0.98, r = reculer(ronde, 0, pol, c);
      while (pol > 0.66) {
        const plusHaut = reculer(ronde, 0, pol - 0.04, c);
        if (plusHaut.enHauteur > plusHaut.enLargeur) break;
        pol -= 0.04; r = plusHaut;
      }
      const y = r.y / Math.sin(pol);              /* on regarde un point de l'axe de l'île, un peu plus haut ou plus bas */
      ensemble = {pol, dist: r.z - y * Math.cos(pol), y};
    }
    return {az: etat.az, pol: ensemble.pol, dist: ensemble.dist, cible: V3(0, ensemble.y, 0), ox: 0, oy: 0};
  }
  function decalage() {                           /* l'étiquette cache un bord de l'écran : on décale la vue */
    const e = $('etiquette');
    if (e.hidden) return {ox: 0, oy: 0};
    const r = e.getBoundingClientRect(), z = zone.getBoundingClientRect();
    if (r.width > z.width * 0.7) return {ox: 0, oy: Math.round((z.bottom - r.top) / 2)};
    return {ox: Math.round((z.right - r.left) / 2), oy: 0};
  }
  function vueLieu(l) {
    const tv = Math.tan(camera.fov * Math.PI / 360), aspect = large / haut;
    const d = decalage();
    const place = Math.min(1, aspect * (1 - 2 * d.ox / large), 1 - 2 * d.oy / haut);    /* la part libre de l'écran, en largeur et en hauteur */
    const dist = Math.min(vueIle().dist * 0.8, Math.max(24, (l.rayon * 1.9 + 3.5) / (tv * Math.max(0.35, place))));
    const cible = V3(l.centre.x, l.bas + (l.haut - l.bas) * 0.42, l.centre.z);
    return {az: degager(l, cible, dist), pol: POL_LIEU, dist, cible, ox: d.ox, oy: d.oy};
  }
  /* De quel côté regarder un lieu : de face si rien ne le cache, sinon un peu de côté (un îlot, un toit ou un arbre devant). */
  const POL_LIEU = 1.04;
  function degager(l, cible, dist) {
    const obstacles = lieux.filter((v) => v !== l).map((v) => v.obj).concat(arbres), s = Math.sin(POL_LIEU);
    const depuis = V3(), vers = V3();
    let mieux = l.az, note = Infinity;
    for (const e of [0, 0.3, -0.3, 0.6, -0.6, 0.9, -0.9]) {
      if (Math.abs(e) * 1.5 >= note) continue;
      const az = l.az + e, dx = Math.cos(az), dz = -Math.sin(az);
      depuis.set(cible.x + dist * s * Math.sin(az), cible.y + dist * Math.cos(POL_LIEU), cible.z + dist * s * Math.cos(az));
      let caches = 0;
      for (const [k, h] of [[0, 0.5], [0, 0.9], [-0.6, 0.35], [0.6, 0.35], [0, 0.15]]) {
        vers.set(cible.x + dx * k * l.rayon, l.bas + (l.haut - l.bas) * h, cible.z + dz * k * l.rayon).sub(depuis);
        rayon.far = vers.length() - l.rayon * 0.9;
        rayon.set(depuis, vers.normalize());
        if (rayon.intersectObjects(obstacles, false).length) caches++;
      }
      if (caches + Math.abs(e) * 1.5 < note) { note = caches + Math.abs(e) * 1.5; mieux = az; }
    }
    return mieux;
  }
  /* Un quartier, îlots compris : le côté d'où tous ses lieux tiennent dans le cadre du plus près, plutôt depuis la mer. */
  function vueQuartier(q) {
    const points = [], c = cadre(true), milieu = V3(), pol = 0.9;
    q.lieux.forEach((l) => {
      milieu.add(l.centre);
      for (let i = 0; i < 6; i++) { const x = l.centre.x + l.rayon * Math.cos(i / 6 * TAU), z = l.centre.z + l.rayon * Math.sin(i / 6 * TAU); points.push(x, l.bas, z, x, l.haut + 2.5, z); }
    });
    if (!points.length) return vueIle();
    const face = Math.atan2(milieu.x, milieu.z);
    let mieux = null;
    for (let i = 0; i < 24; i++) {
      const az = face + i / 24 * TAU, r = reculer(points, az, pol, c), note = r.z * (1.15 - 0.15 * Math.cos(az - face));
      if (!mieux || note < mieux.note) mieux = {note, r, az};
    }
    const {r, az} = mieux, sa = Math.sin(az), ca = Math.cos(az), sp = Math.sin(pol), cp = Math.cos(pol);
    const u = r.z * sp - r.y * cp;                /* la caméra, revenue dans le repère de l'île */
    const dist = Math.max(40, (r.y * sp + r.z * cp - 3) / cp);
    const w = u - (r.y * sp + r.z * cp - 3) / cp * sp;     /* le point regardé, à hauteur du sol */
    return {az, pol, dist: Math.min(dist, vueIle().dist), cible: V3(r.x * ca + w * sa, 3, -r.x * sa + w * ca), ox: 0, oy: 0};
  }
  function voler(vue, duree) {
    const de = {az: etat.az, pol: etat.pol, dist: etat.dist, cible: etat.cible.clone(), ox: etat.ox, oy: etat.oy};
    let da = (vue.az - de.az) % TAU;
    if (da > Math.PI) da -= TAU;
    if (da < -Math.PI) da += TAU;
    vue.az = de.az + da;
    inertie = 0;
    repos = Math.min(repos, VEILLE - 6);          /* un vol (bouton, clavier) réveille l'île */
    if (calme || duree === 0) { Object.assign(etat, vue, {cible: vue.cible.clone()}); vol = null; return; }
    vol = {t: 0, duree: duree || 1.5, de, a: vue};
  }
  /* Tourner : autour du lieu choisi s'il y en a un, sinon autour de l'axe de l'île, même vue de près. D'un doigt, on fait
   * ainsi défiler tout le tour de l'île (et de ses îlots) sans avoir à reculer d'abord. */
  function autourDeLIle(c, da) {
    const x = c.x, z = c.z, s = Math.sin(da), k = Math.cos(da);
    c.x = x * k + z * s; c.z = z * k - x * s;
    return c;
  }
  function tourner(da) {
    etat.az += da;
    if (!etat.lieu) autourDeLIle(etat.cible, da);
  }
  function placerCamera(dt) {
    if (vol) {
      vol.t += dt / vol.duree;
      const k = lisse(lisse(Math.min(1, vol.t))), de = vol.de, a = vol.a, m = (n) => de[n] + (a[n] - de[n]) * k;
      etat.az = m('az'); etat.pol = m('pol'); etat.ox = m('ox'); etat.oy = m('oy');
      etat.dist = m('dist') + Math.sin(k * Math.PI) * Math.min(26, de.cible.distanceTo(a.cible) * 0.35);   /* on prend un peu de hauteur en route */
      etat.cible.lerpVectors(de.cible, a.cible, k);
      if (vol.t >= 1) vol = null;
    } else {
      if (Math.abs(inertie) > 0.0005) { tourner(inertie * dt); inertie *= Math.pow(0.04, dt); }
      repos += dt;
      if (!calme && !etat.lieu && !etat.quartier && !etat.pres && repos > 5 && doigts.size === 0) etat.az += dt * 0.035 * lisse((repos - 5) / 3);
    }
    const s = Math.sin(etat.pol);
    camera.position.set(etat.cible.x + etat.dist * s * Math.sin(etat.az), etat.cible.y + etat.dist * Math.cos(etat.pol),
      etat.cible.z + etat.dist * s * Math.cos(etat.az));
    const r = Math.hypot(camera.position.x, camera.position.z);
    camera.position.y = Math.max(camera.position.y, 4 + 18 * lisse((26 - r) / 16));     /* jamais dans l'eau ni dans la montagne */
    camera.lookAt(etat.cible);
    /* plus on recule, plus la mer s'étend et plus la brume est loin : elle ne mange jamais les îlots du fond */
    const etendue = Math.max(1, camera.position.y / 80), devant = Math.max(1, etat.dist * 0.05);
    mer.position.set(camera.position.x, 0, camera.position.z);
    mer.scale.set(etendue, etendue, 1);
    mer.material.uniforms.uBrume.value.set(Math.max(150, etat.dist + LARGE + 20), Math.max(900, 1350 * etendue));
    if (camera.near !== devant) { camera.near = devant; camera.far = 3000 * etendue; camera.updateProjectionMatrix(); }
    if (etat.ox || etat.oy) camera.setViewOffset(large, haut, etat.ox, etat.oy, large, haut);
    else if (camera.view) camera.clearViewOffset();
    ciel.position.copy(camera.position);
    etoiles.position.copy(camera.position);
  }

  /* ----- choisir un lieu ------------------------------------------------ */

  const etiquette = $('etiquette'), retourB = $('retour'), aide = $('aide'), bulle = $('bulle'), barreQ = $('quartiers');
  const rayon = new THREE.Raycaster(), ecran = V3();

  rayon.layers.enable(CALQUE_VISEE);
  const parObjet = new Map(lieux.map((l) => [l.obj, l]));
  const aViser = lieux.map((l) => l.obj).concat(terrain ? [terrain] : []);
  const PORTEE = 28;                              /* en pixels : jusqu'où un toucher à côté d'un lieu compte encore pour lui */

  /* Le lieu sous le doigt. D'abord celui qu'on voit à cet endroit précis (le plus proche de l'œil) ; s'il n'y en a pas,
   * celui dont le bord ou l'étoile est le plus près. Dans un quartier, ses lieux passent avant ceux des voisins. */
  function vise(x, y) {                           /* le lieu qu'on voit exactement là */
    rayon.far = Infinity;
    rayon.setFromCamera({x: x / large * 2 - 1, y: 1 - y / haut * 2}, camera);
    const touche = rayon.intersectObjects(aViser, true)[0];
    for (let o = touche && touche.object; o; o = o.parent) if (parObjet.has(o)) return parObjet.get(o);
    return null;
  }
  function viser(x, y) {
    const exact = vise(x, y), q = etat.quartier;
    if (exact && (!q || exact.quartier === q)) return exact;
    if (q) { const l = aCote(x, y, q.lieux); if (l) return l; }
    return exact || aCote(x, y, lieux);
  }
  function aCote(x, y, parmi) {
    const f = foyer(), candidats = [];
    const ecartA = (px, py, pz) => { ecran.set(px, py, pz).project(camera); return ecran.z > 1 ? Infinity : Math.hypot((ecran.x * 0.5 + 0.5) * large - x, (0.5 - ecran.y * 0.5) * haut - y); };
    parmi.forEach((l) => {
      const r = l.rayon * 0.8 * f / camera.position.distanceTo(l.centre);
      const d = Math.min(ecartA(l.centre.x, l.centre.y, l.centre.z) - r, ecartA(l.centre.x, l.haut + 2, l.centre.z) - r * 0.3) - (l === etat.lieu ? 8 : 0);
      if (d < PORTEE) candidats.push({l, d});
    });
    candidats.sort((a, b) => a.d - b.d);
    const dir = V3();
    for (const c of candidats) {                  /* caché derrière la montagne ? */
      dir.set(c.l.centre.x, c.l.haut, c.l.centre.z).sub(camera.position);
      rayon.far = dir.length() - 3;
      rayon.set(camera.position, dir.normalize());
      if (!terrain || rayon.intersectObject(terrain, false).length === 0) return c.l;
    }
    return null;
  }
  function auSol(x, y, cible) {                   /* le point de l'île (à hauteur du sol) sous ce point de l'écran, ou null vers le ciel */
    rayon.setFromCamera({x: x / large * 2 - 1, y: 1 - y / haut * 2}, camera);
    const o = rayon.ray.origin, d = rayon.ray.direction;
    return d.y > -0.05 ? null : cible.copy(o).addScaledVector(d, (2 - o.y) / d.y);
  }

  function memoire(nom) {
    try { if (nom) sessionStorage.setItem(SOUVENIR, nom); else sessionStorage.removeItem(SOUVENIR); } catch (e) { /* tant pis */ }
  }

  /* ----- la voix : l'île dit le nom du jeu à qui ne sait pas encore lire --- */

  const MUET = 'ile-des-jeux:muet';
  const boutonSon = $('bouton-son');
  let synthese = null, voix = null, muet = false, aideDite = false;
  try { if (window.speechSynthesis && typeof window.SpeechSynthesisUtterance === 'function') synthese = window.speechSynthesis; } catch (e) { /* pas de voix */ }
  try { muet = localStorage.getItem(MUET) === '1'; } catch (e) { /* tant pis : la voix reste allumée */ }
  function chercherVoix() {
    try {
      const v = synthese.getVoices();
      voix = v.find((x) => /^fr[-_]FR/i.test(x.lang)) || v.find((x) => /^fr/i.test(x.lang)) || null;
    } catch (e) { voix = null; }
  }
  function taire() { try { if (synthese) synthese.cancel(); } catch (e) { /* rien */ } }
  function dire(texte) {
    if (muet || !synthese || !texte) return;
    try {
      synthese.cancel();
      const u = new SpeechSynthesisUtterance(texte);
      u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.1;
      if (voix) u.voice = voix;
      synthese.speak(u);
    } catch (e) { /* rien */ }
  }
  function majSon() {
    boutonSon.classList.toggle('coupe', muet);
    boutonSon.setAttribute('aria-pressed', muet ? 'false' : 'true');
    boutonSon.title = muet ? 'La voix est coupée' : 'La voix dit le nom des jeux';
  }
  if (synthese) {
    chercherVoix();
    try { if (synthese.addEventListener) synthese.addEventListener('voiceschanged', chercherVoix); } catch (e) { /* rien */ }
    boutonSon.hidden = false;
    majSon();
    boutonSon.addEventListener('click', () => {
      muet = !muet;
      try { localStorage.setItem(MUET, muet ? '1' : '0'); } catch (e) { /* tant pis */ }
      majSon();
      if (muet) taire(); else dire(etat.lieu ? phrase(etat.lieu) : 'Coucou ! Je te dis le nom des jeux.');
    });
    window.addEventListener('pagehide', taire);
  }
  function phrase(l) {
    return l.ouvert ? l.jeu.titre + '. ' + l.jeu.texte : l.titre + '. ' + CHANTIER;
  }
  const CHANTIER = 'En chantier : un nouveau jeu arrive bientôt ici !';

  function montrerEtiquette(l) {
    etiquette.hidden = false;
    etiquette.classList.toggle('chantier', !l.ouvert);
    etiquette.style.setProperty('--quartier', l.quartier.couleur);
    etiquette.style.animation = 'none';
    void etiquette.offsetWidth;
    etiquette.style.animation = '';
    const vignette = etiquette.querySelector('.vignette');
    vignette.textContent = '';
    if (l.ouvert) vignette.appendChild(D.image(l.jeu));
    etiquette.querySelector('.ou').textContent = l.ouvert ? l.titre : l.quartier.nom;
    etiquette.querySelector('h2').textContent = l.ouvert ? l.jeu.titre : l.titre;
    etiquette.querySelector('.quoi').textContent = l.ouvert ? l.jeu.texte : CHANTIER;
    const jouer = etiquette.querySelector('.jouer');
    jouer.hidden = !l.ouvert;
    if (l.ouvert) { jouer.href = l.url; jouer.setAttribute('aria-label', 'Jouer à ' + l.jeu.titre); }
  }

  function majBoutons() {
    retourB.hidden = !(etat.lieu || etat.quartier || etat.pres);
    zone.classList.toggle('choisi', !!etat.lieu);
    montrerSuite();
    barreQ.querySelectorAll('button').forEach((b) => {
      const q = etat.quartier || (etat.lieu && etat.lieu.quartier);
      b.setAttribute('aria-pressed', q && q.id === b.dataset.q ? 'true' : 'false');
    });
  }

  /* ----- où reprendre : le dernier jeu du joueur et un jeu à découvrir, chacun avec son repère au-dessus du lieu ----- */
  const reperes = [];
  function preparerSuite() {
    const r = window.Joueurs && Joueurs.reprise && Joueurs.reprise(D, (d) => lieux.some((l) => l.ouvert && l.jeu.dossier === d));
    if (!r) return;
    [['reprendre', 'Reprendre', r.joues[0], 'M8 5l12 7-12 7z'], ['decouvrir', 'À découvrir', r.conseils[0], 'M12 2.500l2.900 6.200 6.800.9-5 4.700 1.300 6.700L12 17.700 6 21l1.300-6.700-5-4.700 6.800-.9z']].forEach(([genre, mot, dossier, trace]) => {
      const l = dossier && lieux.find((x) => x.ouvert && x.jeu.dossier === dossier);
      if (!l) return;
      const signe = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="' + trace + '" fill="currentColor"/></svg>';
      const b = document.createElement('button'), i = D.image(l.jeu);
      b.type = 'button'; b.className = genre;
      b.innerHTML = '<span class="rond-image"></span><i>' + signe + '</i><span class="mots"><small></small><b></b></span>';
      b.querySelector('.rond-image').appendChild(i); b.querySelector('small').textContent = mot; b.querySelector('b').textContent = l.jeu.titre;
      b.addEventListener('click', () => choisir(l));
      $('suite').appendChild(b);
      const e = document.createElement('div');
      e.className = 'repere ' + genre; e.innerHTML = '<i>' + signe + '</i>'; e.setAttribute('aria-hidden', 'true');
      zone.insertBefore(e, $('bulle'));
      reperes.push({l, e, haut: V3(l.centre.x, l.haut + 0.6, l.centre.z)});
    });
    montrerSuite();
  }
  function montrerSuite() {
    const oui = reperes.length > 0 && !etat.lieu && !etat.quartier && !etat.pres;
    $('suite').hidden = !oui;
    reperes.forEach((r) => { r.e.hidden = !oui; });
  }
  function placerReperes() {
    if ($('suite').hidden) return;
    reperes.forEach((r) => {
      ecran.copy(r.haut).project(camera);
      r.e.style.transform = 'translate(' + ((ecran.x * 0.5 + 0.5) * large).toFixed(1) + 'px,' + ((-ecran.y * 0.5 + 0.5) * haut).toFixed(1) + 'px)';
    });
  }

  function sauter(l, k) { if (!calme) l.saut = k; }
  let choisiA = -1e9;                             /* quand le lieu a été choisi */
  function choisir(l, sansVol, sansVoix) {
    if (etat.lieu !== l) choisiA = performance.now();
    if (!sansVoix) dire(phrase(l));
    etat.lieu = l;
    etat.quartier = null;
    etat.pres = false;
    sauter(l, 1);
    montrerEtiquette(l);
    majBoutons();
    anneau.visible = true;
    anneau.userData.r = l.rayon * 1.15 + 0.8;
    anneau.position.set(l.centre.x, l.nom === 'pont' ? 0.2 : l.bas + 0.14, l.centre.z);
    aide.classList.add('parti');
    bulle.hidden = true;
    memoire(l.nom);
    voler(vueLieu(l), sansVol ? 0 : 1.6);
  }
  function choisirQuartier(q) {
    if (etat.quartier === q) { retour(); return; }
    etat.quartier = q;
    etat.lieu = null;
    etat.pres = false;
    etiquette.hidden = true;
    anneau.visible = false;
    majBoutons();
    aide.classList.add('parti');
    memoire(null);
    q.lieux.forEach((l, i) => sauter(l, 1 + Math.min(i, 8) * 0.12));
    dire(q.nom);
    voler(vueQuartier(q), 1.5);
  }
  function retour() {
    etat.lieu = null;
    etat.quartier = null;
    etat.pres = false;
    etiquette.hidden = true;
    anneau.visible = false;
    majBoutons();
    memoire(null);
    repos = 0;
    taire();
    voler(vueIle(), 1.4);
  }
  /* tous les jeux reviennent au sommaire : cette note lui dit de ramener l'enfant sur l'île (voir ../jeux/retour.js) */
  function noterDepart(l) { if (window.RETOUR) window.RETOUR.noter('ile', l.jeu.dossier); }
  let parti = false;
  function ouvrir(l) {
    if (parti) return;                            /* une seule fois, même si l'enfant tapote */
    parti = true;
    setTimeout(() => { parti = false; }, 4000);   /* (la page revient telle quelle par le bouton « retour ») */
    memoire(l.nom);
    noterDepart(l);
    taire();
    location.href = window.Joueurs ? Joueurs.adresse(l.url) : l.url;
  }
  /* Au doigt, de loin, les lieux sont parfois trop serrés pour qu'on vise juste (un téléphone montre toute l'île
   * dans la largeur d'une main). Si un autre lieu est à moins d'un doigt de celui qu'on touche, la vue s'approche
   * d'abord de ce coin de l'île : les lieux s'écartent, et le toucher suivant choisit sans se tromper. */
  const DOIGT = 44, AISE = 84;                    /* en pixels : l'écart minimal pour un doigt, l'écart visé après l'approche */
  function seulSousLeDoigt(l, x, y) {             /* assez grand à l'écran, et rien d'autre sous la pulpe du doigt */
    if (2 * l.rayon * foyer() / camera.position.distanceTo(l.centre) < 28 || vise(x, y) !== l) return false;
    for (let i = 0; i < 8; i++) { const v = vise(x + 16 * Math.cos(i / 8 * TAU), y + 16 * Math.sin(i / 8 * TAU)); if (v && v !== l) return false; }
    return true;
  }
  function approcher(l, x, y) {
    if (seulSousLeDoigt(l, x, y)) return false;
    ecran.copy(l.centre).project(camera);
    const sx = ecran.x * 0.5 * large, sy = ecran.y * 0.5 * haut;
    let aLEcran = Infinity, surLIle = Infinity;   /* l'écart entre ce lieu et son plus proche voisin, à l'écran et sur l'île */
    (etat.quartier && l.quartier === etat.quartier ? etat.quartier.lieux : lieux).forEach((v) => {
      if (v === l) return;
      ecran.copy(v.centre).project(camera);
      if (ecran.z < 1) aLEcran = Math.min(aLEcran, Math.hypot(ecran.x * 0.5 * large - sx, ecran.y * 0.5 * haut - sy));
    });
    lieux.forEach((v) => { if (v !== l) surLIle = Math.min(surLIle, Math.hypot(v.centre.x - l.centre.x, v.centre.z - l.centre.z)); });
    const pol = Math.min(etat.pol, 0.85);         /* d'un peu plus haut : les lieux se cachent moins l'un l'autre */
    const dist = Math.max(46, foyer() * surLIle * 0.75 / AISE);
    if (aLEcran >= DOIGT || dist > etat.dist * 0.8) return false;     /* assez de place, ou déjà tout près */
    const cible = V3(l.centre.x, 2.5, l.centre.z), sous = auSol(x, y, tmpB);
    if (sous && sous.distanceTo(cible) < 20) cible.lerp(sous, 0.5).setY(2.5);     /* entre ce lieu et le doigt : le voisin qu'on voulait reste en vue */
    etat.lieu = null; etat.quartier = null; etat.pres = true;
    etiquette.hidden = true;
    anneau.visible = false;
    majBoutons();
    aide.classList.add('parti');
    memoire(null);
    sauter(l, 1);
    approche = {l, quand: performance.now()};
    dire('On s\'approche ! Touche le lieu que tu veux.');
    voler({az: etat.az, pol, dist, cible, ox: 0, oy: 0}, 1.1);
    return true;
  }
  let approche = {l: null, quand: -1e9};
  function toucher(x, y, auDoigt) {
    /* deux touchers coup sur coup : le second vise encore ce que montrait la vue d'avant, et non ce qui vient d'arriver sous le doigt */
    if (approche.l && performance.now() - approche.quand < 500) { choisir(approche.l); approche.l = null; return; }
    approche.l = null;
    const l = viser(x, y);
    if (l) {
      /* le second toucher ouvre le jeu ; deux touchers coup sur coup (doigt qui rebondit) n'en font qu'un */
      if (etat.lieu !== l && auDoigt && approcher(l, x, y)) return;
      if (etat.lieu !== l) choisir(l);
      else if (l.ouvert && performance.now() - choisiA > 600) ouvrir(l);
      else if (!l.ouvert) { sauter(l, 1); dire(phrase(l)); }
    } else if (etat.lieu) retour();
  }

  D.quartiers.forEach((q) => {
    const b = document.createElement('button');
    b.type = 'button';
    b.dataset.q = q.id;
    b.textContent = q.nom;
    b.style.setProperty('--quartier', q.couleur);
    b.setAttribute('aria-pressed', 'false');
    b.title = quartiers[q.id].lieux.length + ' jeux';
    b.addEventListener('click', () => choisirQuartier(quartiers[q.id]));
    barreQ.appendChild(b);
  });
  retourB.addEventListener('click', retour);
  etiquette.querySelector('.fermer').addEventListener('click', retour);
  /* Au doigt, le navigateur envoie encore un « clic » après le toucher, là où le doigt s'est posé. Si la fiche vient
   * d'apparaître sous le doigt, ce clic tomberait sur « Jouer » ou sur la croix : le jeu s'ouvrirait (ou la fiche se
   * fermerait) avant qu'on ait rien vu. La fiche n'écoute donc pas les clics pendant son premier instant. */
  etiquette.addEventListener('click', (e) => {
    if (performance.now() - choisiA < 600) { e.preventDefault(); e.stopPropagation(); }
  }, true);
  etiquette.querySelector('.jouer').addEventListener('click', () => { if (etat.lieu) { memoire(etat.lieu.nom); noterDepart(etat.lieu); } });

  /* ----- doigts, souris, clavier ---------------------------------------- */

  const doigts = new Map();
  let ecart = 0, angle2 = 0, milieu2 = null, glisse = false, dernierSurvol = 0;
  const deuxDoigts = () => {
    const d = [...doigts.values()];
    return {ecart: Math.hypot(d[0].x - d[1].x, d[0].y - d[1].y), angle: Math.atan2(d[1].y - d[0].y, d[1].x - d[0].x), x: (d[0].x + d[1].x) / 2, y: (d[0].y + d[1].y) / 2};
  };
  const local = (e) => { const r = canvas.getBoundingClientRect(); return {x: e.clientX - r.left, y: e.clientY - r.top}; };

  canvas.addEventListener('pointerdown', (e) => {
    if (e.pointerType === 'mouse' && e.button !== 0) return;
    try { canvas.setPointerCapture(e.pointerId); } catch (err) { /* pointeur déjà parti */ }
    const p = local(e);
    doigts.set(e.pointerId, {x: p.x, y: p.y, x0: p.x, y0: p.y});
    if (doigts.size === 1) glisse = false;
    if (doigts.size >= 2) glisse = true;          /* plusieurs doigts : ce n'est plus un toucher */
    if (doigts.size === 2) { const d = deuxDoigts(); ecart = d.ecart; angle2 = d.angle; milieu2 = d; }
    inertie = 0;
    repos = 0;
    canvas.classList.add('prise');
  });
  canvas.addEventListener('pointermove', (e) => {
    const p = local(e), d = doigts.get(e.pointerId);
    if (!d) {
      if (e.pointerType === 'mouse' && performance.now() - dernierSurvol > 70) { dernierSurvol = performance.now(); survoler(p.x, p.y); }
      return;
    }
    const dx = p.x - d.x, dy = p.y - d.y;
    d.x = p.x; d.y = p.y;
    if (doigts.size === 1) {
      if (!glisse && Math.hypot(p.x - d.x0, p.y - d.y0) > (e.pointerType === 'mouse' ? 5 : 11)) glisse = true;
      if (glisse) {
        vol = null;
        tourner(-dx * 0.0052);
        etat.pol = Math.min(1.36, Math.max(0.42, etat.pol - dy * 0.0036));
        inertie = -dx * 0.0052 * 30;
        aide.classList.add('parti');
      }
    } else if (doigts.size === 2) {
      const dd = deuxDoigts();
      if (ecart > 0 && dd.ecart > 0) zoomer(ecart / dd.ecart, milieu2, dd);
      let da = dd.angle - angle2;
      if (da > Math.PI) da -= TAU; else if (da < -Math.PI) da += TAU;
      if (dd.ecart > 40) etat.az += da;           /* doigts trop serrés : l'angle ne veut plus rien dire */
      ecart = dd.ecart; angle2 = dd.angle; milieu2 = dd;
      aide.classList.add('parti');
    }
    repos = 0;
  });
  function lacher(e) {
    const d = doigts.get(e.pointerId);
    if (!d) return;
    doigts.delete(e.pointerId);
    if (doigts.size === 0) canvas.classList.remove('prise');
    if (e.type === 'pointerup' && !glisse && doigts.size === 0) toucher(d.x, d.y, e.pointerType !== 'mouse');
    if (doigts.size === 0 && !glisse) inertie = 0;
    if (doigts.size === 1) inertie = 0;           /* un doigt reste après un pincement : pas d'élan */
    if (doigts.size === 0 && glisse && !aideDite && !etat.lieu) { aideDite = true; dire('Touche un lieu pour voir son jeu !'); }
    repos = 0;
  }
  canvas.addEventListener('pointerup', lacher);
  canvas.addEventListener('pointercancel', lacher);
  canvas.addEventListener('pointerleave', () => { bulle.hidden = true; canvas.classList.remove('cible'); });
  canvas.addEventListener('wheel', (e) => { e.preventDefault(); const p = local(e); zoomer(Math.exp(e.deltaY * 0.0012), p, p); repos = 0; }, {passive: false});
  canvas.addEventListener('contextmenu', (e) => e.preventDefault());

  /* `de`, `vers` : le point pincé, avant et après (à la molette, la souris). Ce qu'il y a dessous y reste : on s'approche de
   * ce qu'on montre, îlots compris, et non toujours du milieu de l'île. En reculant, la vue revient d'elle-même au centre. */
  function zoomer(facteur, de, vers) {
    vol = null;
    const tout = vueIle();
    /* de près, on regarde un lieu ; sans lieu choisi, on s'arrête au-dessus des arbres (sinon l'écran n'est plus que sapins) */
    const pres = etat.lieu ? 20 : etat.quartier ? 32 : 46;
    placerCamera(0);
    camera.updateMatrixWorld();
    const avant = !etat.lieu && de ? auSol(de.x, de.y, V3()) : null;
    etat.dist = Math.min(tout.dist * 1.1, Math.max(Math.min(pres, etat.dist), etat.dist * facteur));
    if (etat.lieu) return;
    const loin = lisse((etat.dist / tout.dist - 0.6) / 0.38);     /* 0 de près, 1 quand on revoit tout */
    etat.cible.y = 2.5 + (tout.cible.y - 2.5) * loin;
    if (avant) {
      placerCamera(0);
      camera.updateMatrixWorld();
      const apres = auSol(vers.x, vers.y, V3());
      if (apres) {
        etat.cible.x += avant.x - apres.x; etat.cible.z += avant.z - apres.z;
        const r = Math.hypot(etat.cible.x, etat.cible.z), trop = (LARGE - 6) / Math.max(r, 1);
        if (trop < 1) { etat.cible.x *= trop; etat.cible.z *= trop; }
      }
    }
    if (facteur > 1 || loin > 0.9) { etat.cible.x *= 1 - loin; etat.cible.z *= 1 - loin; }
    const presAvant = etat.pres;
    if (!etat.quartier) etat.pres = etat.dist < tout.dist * 0.85;
    if (presAvant !== etat.pres) majBoutons();
  }
  function survoler(x, y) {
    const l = doigts.size ? null : viser(x, y);
    canvas.classList.toggle('cible', !!l);
    bulle.hidden = !l || l === etat.lieu;
    if (l && l !== etat.lieu) {
      bulle.textContent = l.ouvert ? l.jeu.titre : l.titre + ' (en chantier)';
      ecran.set(l.centre.x, l.haut + 2.4, l.centre.z).project(camera);
      bulle.style.left = ((ecran.x * 0.5 + 0.5) * large) + 'px';
      bulle.style.top = ((-ecran.y * 0.5 + 0.5) * haut) + 'px';
    }
  }
  window.addEventListener('keydown', (e) => {
    if (e.defaultPrevented || e.altKey || e.ctrlKey || e.metaKey) return;
    const cible = e.target;
    if (cible && cible.closest && cible.closest('#liste, a, input, select, textarea')) return;
    if (zone.getBoundingClientRect().bottom < 80) return;
    const pas = {ArrowLeft: -0.2, ArrowRight: 0.2}[e.key];
    if (pas) { voler(Object.assign({}, etat, {az: etat.az + pas, cible: etat.lieu ? etat.cible.clone() : autourDeLIle(etat.cible.clone(), pas)}), 0.3); repos = 0; e.preventDefault(); }
    else if (e.key === 'ArrowUp' || e.key === '+') { zoomer(0.85); e.preventDefault(); }
    else if (e.key === 'ArrowDown' || e.key === '-') { zoomer(1.18); e.preventDefault(); }
    else if (e.key === 'Escape' && (etat.lieu || etat.quartier || etat.pres)) retour();
  });

  /* le bouton du soleil : jour, soir, nuit */
  $('bouton-heure').addEventListener('click', () => {
    const etapes = [0.2, 0.585, 0.8];
    heureVisee = etapes.find((h) => h > heure + 0.03) || etapes[0];
    if (calme) { heure = heureVisee; heureVisee = null; }
  });

  /* ----- qualité, taille, boucle ---------------------------------------- */

  /* Quatre niveaux, du plus léger au plus beau. « pas » : les ombres sont redessinées une image sur « pas »
   * (le soleil est lent, et l'ombre du train peut avoir une image de retard sans que l'œil le voie). */
  const NIVEAUX = [{pr: 0.75, ombres: 0, arbres: 0.6}, {pr: 1, ombres: 0, arbres: 0.8}, {pr: 1.5, ombres: 1024, pas: 3}, {pr: 2, ombres: 2048, pas: 2}];
  const tactile = matchMedia('(pointer: coarse)').matches;
  let adapte = true;
  let niveau = tactile || (navigator.hardwareConcurrency || 8) <= 4 ? 2 : 3;
  function reglerQualite() {
    const n = NIVEAUX[niveau];
    renderer.setPixelRatio(Math.min(window.devicePixelRatio || 1, n.pr));
    renderer.setSize(large, haut, false);
    const avant = renderer.shadowMap.enabled;
    renderer.shadowMap.enabled = n.ombres > 0;
    soleil.castShadow = n.ombres > 0;
    if (n.ombres && soleil.shadow.mapSize.x !== n.ombres) {
      soleil.shadow.mapSize.set(n.ombres, n.ombres);
      if (soleil.shadow.map) { soleil.shadow.map.dispose(); soleil.shadow.map = null; }
    }
    arbres.forEach((im) => { im.count = Math.ceil(im.userData.tous * (n.arbres || 1)); });
    if (avant !== renderer.shadowMap.enabled) materiaux.forEach((m) => { m.needsUpdate = true; });
  }
  function tailler() {
    large = Math.max(1, toile.clientWidth);
    haut = Math.max(1, toile.clientHeight);
    camera.aspect = large / haut;
    camera.updateProjectionMatrix();
    reglerQualite();
    if (etat.lieu) voler(vueLieu(etat.lieu), 0);
    else if (etat.quartier) voler(vueQuartier(etat.quartier), 0);
    else if (!vol && !etat.pres) Object.assign(etat, vueIle());
    if (boucleId && contexte) { placerCamera(0); renderer.render(scene, camera); }   /* pas d'image vide après un changement de taille */
  }
  if (window.ResizeObserver) new ResizeObserver(tailler).observe(toile); else window.addEventListener('resize', tailler);

  const mesure = {images: 0, depuis: 0, ips: 0, lent: 0, total: 0, cales: 0, cpu: 0, cpuMs: 0};
  let boucleId = 0, dernier = 0, temps = 0, image = 0, visible = true;
  let plafond30 = false, essai = null, veille = false;
  const VEILLE = 20;                              /* secondes sans geste avant de dessiner moins souvent */

  /* Une fois par seconde : l'appareil suit-il ? Trop lent deux secondes de suite, on descend d'un niveau.
   * Un écran calé à 30 images/s (mode économie d'énergie d'un téléphone) n'est pas un appareil lent :
   * on essaie un niveau plus bas, et si rien n'y gagne on remonte et on n'y touche plus. */
  function jugerVitesse(ips, cale) {
    if (!adapte || mesure.total <= 40) return;
    if (essai) {
      if (--essai.attente > 0) return;
      if (cale && ips < essai.ips * 1.2) { niveau = essai.niveau; plafond30 = true; reglerQualite(); }
      essai = null;
      mesure.lent = 0;
      return;
    }
    mesure.lent = (plafond30 ? ips < 26 : ips < 34) ? mesure.lent + 1 : 0;
    if (mesure.lent >= 2 && niveau > 0) {
      if (cale && !plafond30) essai = {niveau, ips, attente: 2};
      niveau--;
      mesure.lent = 0;
      reglerQualite();
    }
  }

  function dessiner(t) {
    boucleId = requestAnimationFrame(dessiner);
    /* personne ne touche l'île depuis un moment : une image sur deux suffit (la batterie dit merci) */
    const enVeille = repos > VEILLE && !vol && heureVisee == null;
    if (enVeille !== veille) { veille = enVeille; mesure.depuis = t; mesure.images = 0; mesure.cales = 0; mesure.lent = 0; }
    if (veille && t - dernier < 30) return;
    const debut = performance.now();
    const ecartMs = t - dernier;
    if (ecartMs >= 30 && ecartMs <= 37.5) mesure.cales++;
    const dt = Math.min(0.06, Math.max(0, ecartMs / 1000));
    dernier = t;
    temps += dt;
    image++;
    U.uTemps.value = temps;
    if (heureVisee != null) {
      const reste = ((heureVisee - heure) % 1 + 1) % 1;
      const pas = Math.max(0.0025, reste * 3.5) * dt;
      if (reste <= pas) { heure = heureVisee; heureVisee = null; } else heure = (heure + pas) % 1;
    } else heure = (heure + dt / DUREE_JOUR) % 1;
    reglerHeure(heure);
    vivre(dt);
    placerCamera(dt);
    placerReperes();
    mesure.images++;
    mesure.total++;
    if (t - mesure.depuis >= 1000) {
      mesure.ips = mesure.images * 1000 / (t - mesure.depuis);
      const cale = mesure.cales >= mesure.images * 0.75 && mesure.ips > 27 && mesure.ips < 33;
      mesure.cpuMs = mesure.cpu / Math.max(1, mesure.images);
      mesure.images = 0; mesure.cales = 0; mesure.cpu = 0;
      mesure.depuis = t;
      if (!veille) jugerVitesse(mesure.ips, cale);
    }
    const n = NIVEAUX[niveau];
    if (n.ombres && image % (veille ? n.pas * 3 : n.pas) === 0) renderer.shadowMap.needsUpdate = true;
    renderer.render(scene, camera);
    mesure.cpu += performance.now() - debut;

    if (image === 2) {
      $('chargement').classList.add('parti');
      setTimeout(() => { $('chargement').hidden = true; }, 700);
    }
  }
  function arreter() { if (boucleId) cancelAnimationFrame(boucleId); boucleId = 0; }
  function reprendre() {
    const doit = !document.hidden && visible && contexte;
    if (doit && !boucleId) {
      dernier = performance.now(); mesure.depuis = dernier; mesure.images = 0; mesure.cales = 0; mesure.lent = 0; essai = null;
      boucleId = requestAnimationFrame(dessiner);
    }
    else if (!doit) arreter();
  }
  document.addEventListener('visibilitychange', reprendre);
  window.addEventListener('pageshow', reprendre);
  window.addEventListener('pagehide', arreter);
  if (window.IntersectionObserver) {
    /* l'île sortie de l'écran (on lit la liste) : on ne dessine plus */
    new IntersectionObserver((e) => { visible = e[e.length - 1].intersectionRatio > 0.02; reprendre(); }, {threshold: [0, 0.02, 0.1]}).observe(zone);
  }

  /* ----- c'est parti ----------------------------------------------------- */

  tailler();
  if (large < haut) etat.az = 1.3;                /* écran debout : l'île se présente dans sa longueur, le phare devant */
  Object.assign(etat, vueIle());
  barreQ.hidden = false;
  preparerSuite();
  aide.hidden = false;
  setTimeout(() => aide.classList.add('parti'), 9000);
  let souvenir = null;
  try { souvenir = sessionStorage.getItem(SOUVENIR); } catch (e) { /* tant pis */ }
  const revenu = souvenir && lieux.find((l) => l.nom === souvenir);
  if (revenu) { choisir(revenu, true, true); revenu.saut = 0; }
  reglerHeure(heure);
  reprendre();

  /* pour les essais : l'état de l'île, sans rien d'autre */
  window.ileDesJeux = {
    etat: () => ({ips: Math.round(mesure.ips), niveau, images: mesure.total, heure, lieu: etat.lieu && etat.lieu.nom,
      quartier: etat.quartier && etat.quartier.id, pres: etat.pres, enVol: !!vol, enMarche: !!boucleId, veille, plafond30, muet,
      az: etat.az, dist: etat.dist, distTout: vueIle().dist, pol: etat.pol, camY: camera.position.y, cpuMs: Math.round(mesure.cpuMs * 100) / 100,
      pixels: renderer.getPixelRatio(), ombres: renderer.shadowMap.enabled ? soleil.shadow.mapSize.x : 0,
      appels: renderer.info.render.calls, triangles: renderer.info.render.triangles}),
    lieux: () => lieux.map(situer),
    lieu: (nom) => { const l = lieux.find((x) => x.nom === nom); return l && situer(l); },
    heure: (h) => { heure = h; heureVisee = null; },
    niveau: (n, fige) => { niveau = n; adapte = !fige; reglerQualite(); },
    choisir: (nom) => { const l = lieux.find((x) => x.nom === nom); if (l) choisir(l, true, true); return !!l; },
    repos: (s) => { repos = s; },
    tourner: (az) => { vol = null; inertie = 0; etat.az = az; repos = 0; placerCamera(0); camera.updateMatrixWorld(); },
    viser: (x, y) => { const l = viser(x, y); return l && l.nom; },
    /* ce qui bouge sur l'eau, et la distance à la terre la plus proche */
    surLEau: () => voiliers.map((b) => ({nom: 'voilier', x: b.o.position.x, z: b.o.position.z}))
      .concat(baleine.visible ? [{nom: 'baleine', x: baleine.position.x, z: baleine.position.z}] : []).map((o) => Object.assign(o, {terre: auLarge(o.x, o.z)})),
    avancer: (s) => { for (let i = 0; i < s * 20; i++) vivre(0.05); },      /* s secondes de vie d'un coup, sans dessiner */
    quartiers: () => D.quartiers.map((q) => ({id: q.id, lieux: quartiers[q.id].lieux.map((l) => l.nom)})),
    retour,
    baleine: () => { baleineEtat.t = 17; },
    juger: (ips, cale) => { const a = adapte; adapte = true; mesure.total = Math.max(mesure.total, 41); jugerVitesse(ips, cale); adapte = a; return niveau; },
    renderer
  };
  function situer(l) {                            /* où est ce lieu à l'écran, et le toucher là le choisit-il ? */
    ecran.copy(l.centre).project(camera);
    const x = (ecran.x * 0.5 + 0.5) * large, y = (-ecran.y * 0.5 + 0.5) * haut;
    return {nom: l.nom, ouvert: l.ouvert, x, y, cache: viser(x, y) !== l};
  }
}
