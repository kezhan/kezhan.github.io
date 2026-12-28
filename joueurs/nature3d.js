// La nature en 3D, pour tous les jeux qui ont un dehors : ciel, brume, vent, sol, herbe, arbres, eau, air (poussière, insectes, neige, pluie, rais de lumière).
// Tout est fabriqué ici, en code (les textures aussi) : aucun fichier à télécharger, rien de copié. Ce fichier ne charge pas three.js : chaque jeu donne le sien.
//
//   import { creeNature } from '../joueurs/nature3d.js';
//   const N = creeNature(THREE, { calme });                      // calme : mouvement réduit, le vent et l'air s'arrêtent
//   N.heure({ haut:'#3f86d8', bas:'#f2d9a8', lueur:'#ffb45a', …, soleil:[x, y, z] });   // l'heure du jour : elle règle le ciel, la brume et l'eau (voir HEURE)
//   scene.fog = new THREE.Fog(0, 30, 150); scene.add(N.ciel(400));   // la brume garde ses distances (near, far), sa couleur vient du ciel : le lointain s'y fond sans couture
//   const sol = N.habille(new THREE.MeshLambertMaterial({ vertexColors: true }), { grain: true });      // un matériau de three.js, plus : grain | vent | feuille | peau
//   scene.add(N.seme(N.plantes.acacia(), [{ x, y, z, e: 1, r: 0, c: '#fff' }, …]));     // des milliers de plantes en un seul appel de dessin
//   L'air vit en mètres autour de l'œil ; pour un paysage agrandi k fois : N.air(…).userData.echelle(k). Sa force, de 0 à 1 : userData.force(x).
//   À chaque image : N.image(dt, camera).   Si l'appareil peine : N.detail(.5) (la moitié des herbes), N.detail(0) (plus d'air ni de rais, des matières simples, quatre arbres sur dix en moins).
//
// Les unités sont des mètres, y vers le haut. Les plantes poussent à l'origine, sur y = 0.
// Combien ça coûte : une touffe d'herbe 18 triangles, une fougère 60 à 84, un palmier 280, un grand arbre 300 à 500. Un appel de dessin par sorte de plante.
// Le ciel, la brume et l'eau partagent la même formule (GLSL_CIEL) : changer l'heure change tout ensemble.

const TAU = Math.PI * 2;
export const borne = (x, a, b) => Math.max(a, Math.min(b, x));
/** Un hasard qui se répète : la même graine donne la même forêt. */
export function graine(s) { return () => { s |= 0; s = s + 0x6D2B79F5 | 0; let t = Math.imul(s ^ s >>> 15, 1 | s); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }

/** L'heure du jour. Couleurs telles qu'on les voit à l'écran. relief : deux lignes de collines dessinées dans le ciel, [hauteur, couleur]. */
export const HEURE = { haut: '#3f86d8', bas: '#f2d9a8', lueur: '#ffc070', nuage: '#fff4e2', ombre: '#b9a8b0', nuages: .45, relief: [[.05, '#b8a088'], [.028, '#9a8a60']], soleil: [.5, .4, .3], disque: 1, eau: '#1f5a68', reflet: '#5a5a38' };

// la couleur du ciel dans une direction, à l'horizon (la brume) et plus haut ; en couleurs d'écran, comme la brume de three.js
const GLSL_CIEL = `
uniform vec3 nHaut, nBas, nLueur, nSoleil; uniform float nTemps;
vec3 brumeN(vec3 d) { vec3 h = normalize(vec3(d.x, 0.0, d.z) + 1e-5); vec3 s = normalize(vec3(nSoleil.x, 0.0, nSoleil.z) + 1e-5); float k = max(dot(h, s), 0.0); return mix(nBas, nLueur, k * k * k * .85); }
vec3 cielN(vec3 d) { float t = pow(clamp(d.y * 1.5, 0.0, 1.0), .5); return mix(brumeN(d), nHaut, t); }
`;
const VENT = `
uniform float nTempsV, nVent; uniform vec4 nPas[6]; attribute float souple;
vec3 souffleN(vec3 p, float s) {
  float r = sin(p.x * .13 + p.z * .09 - nTempsV * 1.1) * .5 + .5, f = sin(nTempsV * 2.3 + p.x * 1.7 + p.z * 2.1) * .35 + sin(nTempsV * 3.9 + p.x * 3.1 - p.z * 1.3) * .15;
  vec3 q = vec3(.8, 0.0, .45) * (r * .8 + f) * nVent * s; q.y = -dot(q.xz, q.xz) * .35 / max(s, .05);
  return q;
}`;

export function creeNature(THREE, { calme = false, taille = 128 } = {}) {
  const rgb = c => { const n = parseInt(String(c).slice(1), 16); return new THREE.Vector3((n >> 16 & 255) / 255, (n >> 8 & 255) / 255, (n & 255) / 255); };      // la couleur d'écran, sans conversion
  const V3 = THREE.Vector3;

  // ---------------------------------------------------------------- les textures, dessinées ici
  /** Du bruit qui se répète sans couture : quatre bruits (gros, moyen, fin, crêtes) dans une seule petite image. */
  function fabriqueBruit() {
    const n = taille, d = new Uint8Array(n * n * 4), al = graine(77);
    const couche = f => { const g = new Float32Array(f * f); for (let i = 0; i < g.length; i++) g[i] = al(); const l = t => t * t * (3 - 2 * t); return (x, y) => { x *= f; y *= f; const i = Math.floor(x), j = Math.floor(y), u = l(x - i), v = l(y - j), a = (p, q) => g[(q % f) * f + p % f]; return (a(i, j) * (1 - u) + a(i + 1, j) * u) * (1 - v) + (a(i, j + 1) * (1 - u) + a(i + 1, j + 1) * u) * v; }; };
    const L = [4, 8, 16, 32, 64].map(couche), M = [8, 16, 32, 64].map(couche), F = [32, 64].map(couche), R = [4, 9, 18, 36].map(couche);
    const fbm = (l, x, y) => { let s = 0, k = .5, t = 0; for (const c of l) { s += c(x, y) * k; t += k; k *= .5; } return s / t; };
    for (let j = 0, i = 0; j < n; j++) for (let k = 0; k < n; k++, i += 4) {
      const x = k / n, y = j / n; d[i] = borne((fbm(L, x, y) - .5) * 1.9 + .5, 0, 1) * 255; d[i + 1] = borne((fbm(M, x, y) - .5) * 1.9 + .5, 0, 1) * 255; d[i + 2] = fbm(F, x, y) * 255; d[i + 3] = (1 - Math.abs(fbm(R, x, y) * 2 - 1)) * 255;
    }
    const t = new THREE.DataTexture(d, n, n, THREE.RGBAFormat); t.wrapS = t.wrapT = THREE.RepeatWrapping; t.magFilter = THREE.LinearFilter; t.minFilter = THREE.LinearMipmapLinearFilter; t.generateMipmaps = true; t.needsUpdate = true; return t;
  }
  /** La planche des feuillages : huit cases de 256 points, dessinées au pinceau. Une plante pioche dans une case ; sa teinte vient de ses sommets. */
  const CASES = { penne: 0, fougere: 1, rondes: 2, fines: 3, aiguilles: 4, large: 5, ecorce: 6, fleurs: 7 };
  function fabriqueFeuillage() {
    const c = document.createElement('canvas'); c.width = 1024; c.height = 512; const x = c.getContext('2d', { willReadFrequently: true }), al = graine(5);
    const gris = (a, b) => { const v = Math.round((a + al() * (b - a)) * 255); return `rgb(${v},${v},${Math.round(v * .93)})`; };
    const feuille = (px, py, a, l, w, coul, nerf) => { x.save(); x.translate(px, py); x.rotate(a); x.fillStyle = coul; x.beginPath(); x.moveTo(0, 0); x.quadraticCurveTo(l * .4, -w, l, 0); x.quadraticCurveTo(l * .4, w, 0, 0); x.fill(); if (nerf) { x.strokeStyle = 'rgba(255,255,230,.45)'; x.lineWidth = nerf; x.beginPath(); x.moveTo(0, 0); x.lineTo(l * .92, 0); x.stroke(); } x.restore(); };
    const dans = (n, f) => { x.save(); x.beginPath(); x.rect(n % 4 * 256 + 3, (n >> 2) * 256 + 3, 250, 250); x.clip(); x.translate(n % 4 * 256, (n >> 2) * 256); f(); x.restore(); };
    dans(0, () => { for (let i = 0; i < 30; i++) { const u = i / 29, l = Math.sin(Math.PI * (.12 + u * .84)) * 118 + 8; for (const s of [-1, 1]) feuille(10 + u * 228, 128, s * (1.15 - u * .55), l, 6.5, gris(.62, .95), .8); } x.fillStyle = '#d8d8b0'; x.fillRect(4, 125, 236, 6); });
    dans(1, () => { for (let i = 0; i < 17; i++) { const u = i / 16, L = (1 - u) * 112 + 6; for (const s of [-1, 1]) { const a = s * (1.2 - u * .35), px = 8 + u * 232; for (let k = 1; k < 9; k++) { const v = k / 9, qx = px + Math.cos(a) * L * v, qy = 128 + Math.sin(a) * L * v; for (const e of [-1, 1]) feuille(qx, qy, a + e * .95, L * .17 * (1.15 - v * .7) + 3, 3.4, gris(.55, .95)); } x.strokeStyle = '#c8c8a0'; x.lineWidth = 2; x.beginPath(); x.moveTo(px, 128); x.lineTo(px + Math.cos(a) * L, 128 + Math.sin(a) * L); x.stroke(); } } x.fillStyle = '#c8c0a0'; x.fillRect(4, 126, 236, 4); });
    dans(2, () => { for (let i = 0; i < 150; i++) { const a = al() * TAU, r = Math.sqrt(al()) * 100; feuille(128 + Math.cos(a) * r, 128 + Math.sin(a) * r, a + (al() - .5) * 1.6, 20 + al() * 14, 9 + al() * 4, gris(.45 + .3 * (i / 150), .7 + .3 * (i / 150)), .8); } });
    dans(3, () => { for (let i = 0; i < 46; i++) { const a = al() * TAU, r = Math.sqrt(al()) * 92, px = 128 + Math.cos(a) * r, py = 128 + Math.sin(a) * r * .8, b = al() * TAU, v0 = .45 + .3 * i / 46; for (let k = 0; k < 9; k++) for (const s of [-1, 1]) feuille(px + Math.cos(b) * k * 4.5, py + Math.sin(b) * k * 4.5, b + s * 1.2, 11, 3.6, gris(v0, v0 + .25)); } });
    dans(4, () => { x.strokeStyle = '#a89878'; x.lineWidth = 7; x.beginPath(); x.moveTo(4, 128); x.lineTo(236, 128); x.stroke(); for (let i = 0; i < 260; i++) { const u = i / 260; for (const s of [-1, 1]) feuille(6 + u * 232, 128 + (al() - .5) * 8, s * (.35 + al() * .8), (30 + al() * 34) * (1 - u * .55), 3.4, gris(.5, .95)); } });
    dans(5, () => { feuille(4, 128, 0, 246, 118, '#d8d8c8', 4); x.strokeStyle = 'rgba(90,90,70,.35)'; x.lineWidth = 2; for (let i = 0; i < 18; i++) for (const s of [-1, 1]) { const px = 18 + i * 12; x.beginPath(); x.moveTo(px, 128); x.quadraticCurveTo(px + 22, 128 + s * 34, px + 34, 128 + s * 70); x.stroke(); } });
    dans(6, () => { x.fillStyle = '#c4c4c4'; x.fillRect(0, 0, 256, 256); for (let i = 0; i < 420; i++) { x.fillStyle = al() < .5 ? 'rgba(70,64,56,.22)' : 'rgba(255,250,240,.2)'; x.fillRect(al() * 256, al() * 256, 2 + al() * 5, 14 + al() * 60); } });
    dans(7, () => { for (let i = 0; i < 90; i++) { const a = al() * TAU, r = Math.sqrt(al()) * 92; feuille(128 + Math.cos(a) * r, 128 + Math.sin(a) * r, a + (al() - .5) * 1.2, 34 + al() * 18, 13, gris(.4 + .3 * i / 90, .6 + .3 * i / 90), 1); } for (const [fx, fy] of [[80, 92], [170, 78], [132, 172]]) { for (let k = 0; k < 8; k++) feuille(fx, fy, k * TAU / 8, 27, 11, k % 2 ? '#ffffff' : '#fff0f2'); x.fillStyle = '#e8b838'; x.beginPath(); x.arc(fx, fy, 6, 0, TAU); x.fill(); } });
    // les points transparents prennent la teinte moyenne de leur case : pas de liseré noir au bord des feuilles
    const im = x.getImageData(0, 0, 1024, 512), d = im.data;
    for (let k = 0; k < 8; k++) { const X = k % 4 * 256, Y = (k >> 2) * 256; let r = 0, g = 0, b = 0, n = 0; for (let j = Y; j < Y + 256; j += 2) for (let i = X; i < X + 256; i += 2) { const o = (j * 1024 + i) * 4; if (d[o + 3] > 200) { r += d[o]; g += d[o + 1]; b += d[o + 2]; n++; } } r /= n; g /= n; b /= n; for (let j = Y; j < Y + 256; j++) for (let i = X; i < X + 256; i++) { const o = (j * 1024 + i) * 4; if (d[o + 3] < 90) { d[o] = r; d[o + 1] = g; d[o + 2] = b; } } }
    const t = new THREE.DataTexture(new Uint8Array(d.buffer), 1024, 512, THREE.RGBAFormat); t.colorSpace = THREE.SRGBColorSpace; t.magFilter = THREE.LinearFilter; t.minFilter = THREE.LinearMipmapLinearFilter; t.generateMipmaps = true; t.needsUpdate = true; return t;
  }
  const tBruit = fabriqueBruit(); let _feuillage = null; const feuillage = () => _feuillage || (_feuillage = fabriqueFeuillage());

  // ---------------------------------------------------------------- l'heure, le vent : ce que tous les matériaux partagent
  const U = { nHaut: { value: new V3() }, nBas: { value: new V3() }, nLueur: { value: new V3() }, nSoleil: { value: new V3(.5, .5, .5).normalize() }, nTemps: { value: 0 }, nTempsV: { value: 0 }, nVent: { value: 1 }, nBruit: { value: tBruit },
    nNuage: { value: new V3() }, nOmbre: { value: new V3() }, nNuages: { value: .4 }, nRel1: { value: new THREE.Vector4() }, nRel2: { value: new THREE.Vector4() }, nDisque: { value: 1 }, nEau: { value: new V3() }, nReflet: { value: new V3() },
    nPas: { value: Array.from({ length: 6 }, () => new THREE.Vector4(0, -999, 0, 1)) }, nCam: { value: new V3() } };
  const etat = {}, simplifiables = new Set(); let simple = false;
  const simplifie = m => { simplifiables.add(m); m.defines = m.defines || {}; if (simple) m.defines.SIMPLE_N = 1; else delete m.defines.SIMPLE_N; return m; };
  /** Change l'heure. On peut mêler plusieurs heures : heure([[h1, poids1], [h2, poids2]…]). */
  function heure(h) {
    const L = (Array.isArray(h) ? h : [[h, 1]]).map(([a, k]) => [{ ...HEURE, ...a }, k]);
    const mel = (u, f) => { u.set(0, 0, 0); for (const [a, k] of L) u.addScaledVector(memo(f(a)), k); };
    const num = f => L.reduce((s, [a, k]) => s + f(a) * k, 0);
    mel(U.nHaut.value, a => a.haut); mel(U.nBas.value, a => a.bas); mel(U.nLueur.value, a => a.lueur); mel(U.nNuage.value, a => a.nuage); mel(U.nOmbre.value, a => a.ombre); mel(U.nEau.value, a => a.eau); mel(U.nReflet.value, a => a.reflet);
    U.nNuages.value = num(a => a.nuages); U.nDisque.value = num(a => a.disque);
    [U.nRel1, U.nRel2].forEach((u, i) => { mel(v0, a => a.relief[i][1]); u.value.set(v0.x, v0.y, v0.z, num(a => a.relief[i][0])); });
    U.nSoleil.value.set(num(a => a.soleil[0]), num(a => a.soleil[1]), num(a => a.soleil[2])).normalize();
    return etat;
  }
  const v0 = new V3(), couleurs = {}; const memo = c => couleurs[c] || (couleurs[c] = rgb(c));

  /** Ajoute la nature à un matériau de three.js (Lambert, Standard ou Basic). La brume prend toujours la couleur du ciel. Options :
      vent : les sommets plient selon leur attribut `souple` ; feuille : une feuille éclairée par derrière laisse passer le soleil ;
      grain : le sol reçoit terre, taches et grain (attribut `sorte` au besoin : x sable ridé, y neige qui scintille, z feuilles mortes) ; peau : poil et plis fins, et un filet de lumière sur le contour. */
  function habille(m, o = {}) {
    const cle = 'nature' + ['vent', 'feuille', 'grain', 'sorte', 'peau'].map(k => o[k] ? 1 : 0).join('');
    m.customProgramCacheKey = () => cle;
    m.onBeforeCompile = s => {
      Object.assign(s.uniforms, { nHaut: U.nHaut, nBas: U.nBas, nLueur: U.nLueur, nSoleil: U.nSoleil, nTemps: U.nTemps, nTempsV: U.nTempsV, nVent: U.nVent, nBruit: U.nBruit, nPas: U.nPas });
      let v = s.vertexShader, f = s.fragmentShader;
      v = v.replace('#include <common>', '#include <common>\nvarying vec3 vDirN; varying vec3 vMondeN;' + (o.vent ? VENT : '') + (o.sorte ? '\nattribute vec3 sorte; varying vec3 vSorte;' : '') + (o.peau ? '\nvarying vec3 vRepos; varying vec3 vNRepos;' : ''));
      if (o.peau) v = v.replace('#include <begin_vertex>', '#include <begin_vertex>\nvRepos = position; vNRepos = normal;');
      if (o.sorte) v = v.replace('#include <begin_vertex>', '#include <begin_vertex>\nvSorte = sorte;');
      v = v.replace('#include <project_vertex>', `vec4 mvPosition = vec4(transformed, 1.0);
#ifdef USE_INSTANCING
  mvPosition = instanceMatrix * mvPosition;
#endif
  mvPosition = modelMatrix * mvPosition;
` + (o.vent ? `
  float tailleN = 1.0;
#ifdef USE_INSTANCING
  tailleN = length(instanceMatrix[1].xyz);
#endif
  float sN = souple * tailleN * length(modelMatrix[1].xyz); mvPosition.xyz += souffleN(mvPosition.xyz, sN);
` + (o.vent === 'herbe' ? `
#ifndef SIMPLE_N
for (int i = 0; i < 6; i++) { vec2 e = mvPosition.xz - nPas[i].xz; float l = length(e), k = clamp(1.0 - l / nPas[i].w, 0.0, 1.0) * step(abs(nPas[i].y - mvPosition.y), 3.0); mvPosition.xz += e / max(l, .05) * k * sN * 1.1; mvPosition.y -= k * sN * .75; }
#endif
` : '') : '') + `
  vMondeN = mvPosition.xyz; vDirN = mvPosition.xyz - cameraPosition; mvPosition = viewMatrix * mvPosition; gl_Position = projectionMatrix * mvPosition;`);
      f = f.replace('#include <common>', '#include <common>\nvarying vec3 vDirN; varying vec3 vMondeN; uniform sampler2D nBruit;' + GLSL_CIEL + (o.sorte ? 'varying vec3 vSorte;' : '') + (o.peau ? 'varying vec3 vRepos; varying vec3 vNRepos;' : ''));
      f = f.replace('#include <fog_fragment>', '#ifdef USE_FOG\n float bN = smoothstep(fogNear, fogFar, vFogDepth); bN = bN * (2.0 - bN); gl_FragColor.rgb = mix(gl_FragColor.rgb, brumeN(vDirN), bN);\n#endif');
      if (o.grain) f = f.replace('#include <color_fragment>', `#include <color_fragment>
#ifdef SIMPLE_N
  { vec2 p = vMondeN.xz; vec4 g1 = texture2D(nBruit, p * .021), g3 = texture2D(nBruit, p * .37); diffuseColor.rgb *= .8 + g1.r * .3 + g3.g * .25;` + (o.sorte ? `
    diffuseColor.rgb = mix(diffuseColor.rgb, diffuseColor.rgb * .35 + vec3(.6, .66, .76) * (.62 + .22 * g1.r), vSorte.y * .75);
    diffuseColor.rgb = mix(diffuseColor.rgb, vec3(.16, .085, .035), smoothstep(.5, .72, g3.g) * vSorte.z * .5);` : '') + ` }
#else
  { vec2 p = vMondeN.xz; vec4 g1 = texture2D(nBruit, p * .021), g2 = texture2D(nBruit, p * .13), g3 = texture2D(nBruit, p * .61);
    float pres = 1.0 - smoothstep(12.0, 60.0, length(vDirN)); vec2 so = normalize(nSoleil.xz + 1e-4);
    float bosse = (g3.g - texture2D(nBruit, p * .61 + so * .012).g) * pres;
    diffuseColor.rgb *= .84 + g1.r * .3 + (g2.g - .5) * .3 + (g3.b - .5) * .4 * pres + bosse * 1.1;` + (o.sorte ? `
    float ride = sin(dot(p, vec2(2.6, 1.1)) + g2.r * 9.0 + g1.g * 14.0) * .5 + .5;
    diffuseColor.rgb *= mix(1.0, .86 + .22 * ride, vSorte.x * (.35 + .65 * pres) * smoothstep(.25, .6, g2.a));
    diffuseColor.rgb = mix(diffuseColor.rgb, diffuseColor.rgb * .35 + vec3(.6, .66, .76) * (.62 + .22 * g1.r + bosse), vSorte.y * .75);
    float eclat = step(.985, fract(sin(dot(floor(p * 22.0), vec2(12.9898, 78.233))) * 43758.5453)) * pres; diffuseColor.rgb += eclat * vSorte.y * .35;
    float litiere = smoothstep(.5, .72, texture2D(nBruit, p * .37 + 3.0).g) * vSorte.z; diffuseColor.rgb = mix(diffuseColor.rgb, vec3(.16, .085, .035) * (.6 + g3.b), litiere * .55);` : '') + ' }\n#endif');
      if (o.feuille) {
        f = f.replace('#include <normal_fragment_begin>', 'float faceDirection = 1.0; vec3 normal = normalize(vNormal); vec3 nonPerturbedNormal = normal;');      // une feuille s'éclaire comme le feuillage entier, pas face par face
        f = f.replace('#include <map_fragment>', '#include <map_fragment>\n#ifdef USE_MAP\n { vec2 t = vMapUv * vec2(1024.0, 512.0); float l = .5 * log2(max(dot(dFdx(t), dFdx(t)), dot(dFdy(t), dFdy(t))) + 1e-6); diffuseColor.a *= 1.0 + max(l, 0.0) * .32; }\n#endif');      // au loin, les feuilles ne s'évaporent pas
        f = f.replace('#include <opaque_fragment>', 'float traN = pow(max(dot(normalize(vDirN), nSoleil), 0.0), 2.0); outgoingLight += diffuseColor.rgb * nLueur * traN * .75;\n#include <opaque_fragment>');
      }
      if (o.peau) {
        f = f.replace('#include <color_fragment>', `#include <color_fragment>
#ifndef SIMPLE_N
  { vec3 a = abs(normalize(vNRepos)); a /= a.x + a.y + a.z; vec3 q = vRepos * ${(o.peau.finesse || 1.6).toFixed(2)};
    vec4 b = texture2D(nBruit, q.zy * vec2(1.0, .45)) * a.x + texture2D(nBruit, q.xz * vec2(.45, 1.0)) * a.y + texture2D(nBruit, q.xy * vec2(.45, 1.0)) * a.z;
    diffuseColor.rgb *= 1.0 + (b.b - .5) * ${(o.peau.force || .5).toFixed(2)} + (b.g - .5) * ${((o.peau.force || .5) * .55).toFixed(2)}; }
#endif`);
        f = f.replace('#include <opaque_fragment>', `#ifndef SIMPLE_N
{ float c = 1.0 - max(dot(normalize(normal), normalize(vViewPosition)), 0.0); float dN = max(dot(normalize(vDirN), nSoleil), 0.0); outgoingLight += (diffuseColor.rgb + .06) * (mix(nBas, nLueur, dN) * (.35 + 1.1 * dN)) * c * c * c; }\n#endif\n#include <opaque_fragment>`);
      }
      s.vertexShader = v; s.fragmentShader = f;
    };
    simplifie(m); m.needsUpdate = true; return m;
  }

  // ---------------------------------------------------------------- le ciel
  function ciel(R = 400) {
    const m = new THREE.Mesh(new THREE.SphereGeometry(R, 32, 16), new THREE.ShaderMaterial({ side: THREE.BackSide, depthWrite: false, fog: false, uniforms: U,
      vertexShader: 'varying vec3 d; void main() { d = position; gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.0); }',
      fragmentShader: `varying vec3 d; uniform sampler2D nBruit; uniform vec3 nNuage, nOmbre; uniform float nNuages, nDisque; uniform vec4 nRel1, nRel2;` + GLSL_CIEL + `
#ifdef SIMPLE_N
float amas(vec2 p) { return texture2D(nBruit, p).r * .72 + .14; }
#else
float amas(vec2 p) { return texture2D(nBruit, p).r * .62 + texture2D(nBruit, p * 2.7 + .3).g * .28 + texture2D(nBruit, p * 7.1).g * .1; }
#endif
void main() {
  vec3 v = normalize(d); vec3 c = cielN(v); float s = max(dot(v, nSoleil), 0.0);
  c += nLueur * (pow(s, 6.0) * .22 + pow(s, 48.0) * .4) * nDisque; c = mix(c, vec3(1.0, .98, .9), smoothstep(.99925, .9996, s) * nDisque);
  if (v.y > .015) {
    vec2 p = v.xz / (v.y + .16) * .085 + nTemps * .0011; float n = amas(p), k = smoothstep(1.0 - nNuages, 1.0 - nNuages + .24, n + .16), l = clamp((n - amas(p + nSoleil.xz * .03)) * 3.5 + .62, 0.0, 1.0);
    c = mix(c, mix(nOmbre, nNuage, l) + nLueur * pow(s, 10.0) * .25, k * smoothstep(.012, .11, v.y) * .92);
  }
  float az = atan(v.z, v.x) / 6.2831853; vec3 b = brumeN(v);
  float h1 = nRel1.w * (.35 + texture2D(nBruit, vec2(az * 2.0, .37)).r * .9 + texture2D(nBruit, vec2(az * 9.0, .11)).g * .16), h2 = nRel2.w * (.3 + texture2D(nBruit, vec2(az * 3.0 + .4, .71)).r + texture2D(nBruit, vec2(az * 23.0, .53)).g * .3);
  c = mix(c, mix(b, nRel1.rgb, .42), smoothstep(h1 + .0022, h1 - .0022, v.y) * step(.0001, nRel1.w)); c = mix(c, mix(b, nRel2.rgb, .6 * smoothstep(-.03, h2, v.y)), smoothstep(h2 + .0022, h2 - .0022, v.y) * step(.0001, nRel2.w));
  gl_FragColor = vec4(c, 1.0);
}` }));
    simplifie(m.material); m.renderOrder = 9; m.frustumCulled = false; m.name = 'ciel'; m.raycast = () => {};      // dessiné après le reste : le ciel caché par le paysage ne coûte rien
    m.onBeforeRender = (r, s, c) => { m.position.setFromMatrixPosition(c.matrixWorld); if (m.parent) m.parent.worldToLocal(m.position); m.updateMatrixWorld(); m.modelViewMatrix.multiplyMatrices(c.matrixWorldInverse, m.matrixWorld); };
    return m;
  }

  // ---------------------------------------------------------------- l'eau
  /** Une étendue d'eau. `fond(x, z)` : la profondeur (en mètres, négative hors de l'eau), pour des bords doux. Sinon l'attribut `prof` de la géométrie. */
  function eau(geo, fond, { vague = 1 } = {}) {
    if (fond) { const p = geo.attributes.position, a = new Float32Array(p.count); for (let i = 0; i < p.count; i++) a[i] = fond(p.getX(i), p.getZ(i)); geo.setAttribute('prof', new THREE.BufferAttribute(a, 1)); }
    const m = new THREE.Mesh(geo, new THREE.ShaderMaterial({ transparent: true, depthWrite: false, fog: true, uniforms: Object.assign({ fogColor: { value: new THREE.Color() }, fogNear: { value: 1 }, fogFar: { value: 200 }, nVague: { value: vague } }, U),
      vertexShader: '#include <fog_pars_vertex>\nattribute float prof; varying float vProf; varying vec3 vP; void main() { vProf = prof; vec4 w = modelMatrix * vec4(position, 1.0); vP = w.xyz; vec4 mvPosition = viewMatrix * w; gl_Position = projectionMatrix * mvPosition;\n#include <fog_vertex>\n}',
      fragmentShader: '#include <common>\n#include <fog_pars_fragment>\nvarying float vProf; varying vec3 vP; uniform sampler2D nBruit; uniform vec3 nEau, nReflet; uniform float nVague;' + GLSL_CIEL + `
void main() {
  vec3 v = normalize(vP - cameraPosition); float loin = length(vP - cameraPosition), t = nTemps * .02;
  vec2 a = texture2D(nBruit, vP.xz * .09 + vec2(t, t * .6)).rg - .5, b = texture2D(nBruit, vP.xz * .27 - vec2(t * 1.3, -t)).gr - .5;
  vec3 n = normalize(vec3((a.x + b.x * .7) * .28 * nVague, 1.0, (a.y + b.y * .7) * .28 * nVague)); vec3 r = reflect(v, n); r.y = abs(r.y);
  float fr = .04 + .96 * pow(1.0 - max(dot(-v, n), 0.0), 4.0); vec3 ref = mix(mix(brumeN(r), nReflet, .55), cielN(r), smoothstep(.02, .22, r.y));
  vec3 fondC = mix(nEau * 1.35 + .05, nEau * .8, smoothstep(.1, 1.1, vProf)); vec3 c = mix(fondC, ref, clamp(fr + .16, 0.0, 1.0));
  c += nLueur * pow(max(dot(r, nSoleil), 0.0), 160.0) * 1.3; float bord = smoothstep(.0, .05, vProf + b.x * .05), ecume = (1.0 - smoothstep(.03, .13, vProf + b.y * .12)); c = mix(c, vec3(1.0), ecume * .3);
  gl_FragColor = vec4(c, bord * mix(.72, .97, smoothstep(.0, .6, vProf)));
#ifdef USE_FOG
  float bN = smoothstep(fogNear, fogFar, vFogDepth); bN = bN * (2.0 - bN); gl_FragColor.rgb = mix(gl_FragColor.rgb, brumeN(v), bN);
#endif
}` }));
    m.renderOrder = 1; m.name = 'eau'; return m;
  }

  // ---------------------------------------------------------------- les plantes
  /** Un petit chantier de géométrie : des tiges et des feuilles, réunies en un seul maillage. */
  function chantier(g0 = 1) {
    const P = [], NO = [], UV = [], C = [], S = [], I = [], al = graine(g0); const k = new THREE.Color();
    const teinte = (c, f) => { k.set(c); return [k.r * f, k.g * f, k.b * f]; };
    const uv = (cas, u, v) => [(cas % 4 + .016 + u * .968) / 4, ((cas >> 2) + .016 + v * .968) / 2];
    const B = { al,
      pt(p, n, t, c, s) { P.push(p.x, p.y, p.z); NO.push(n.x, n.y, n.z); UV.push(...t); C.push(...c); S.push(s); return P.length / 3 - 1; },
      /** Une tige le long de points [x, y, z, rayon] ; souple de s0 à s1. */
      tige(L, cotes, c, s0 = 0, s1 = 0, cas = CASES.ecorce) {
        const pts = L.map(q => new V3(q[0], q[1], q[2])), base = P.length / 3; const d = new V3(), a = new V3(), b = new V3(), n = new V3(), q = new V3();
        L.forEach((e, i) => { d.copy(pts[Math.min(i + 1, L.length - 1)]).sub(pts[Math.max(i - 1, 0)]).normalize(); a.set(d.y > .9 ? 1 : 0, d.y > .9 ? 0 : 1, 0).cross(d).normalize(); b.copy(d).cross(a);
          for (let j = 0; j <= cotes; j++) { const t = TAU * j / cotes; n.copy(a).multiplyScalar(Math.cos(t)).addScaledVector(b, Math.sin(t)); q.copy(pts[i]).addScaledVector(n, e[3]); const f = i / (L.length - 1); this.pt(q, n, uv(cas, j / cotes, i % 2), teinte(c, .72 + .28 * f), s0 + (s1 - s0) * f); } });
        for (let i = 0; i < L.length - 1; i++) for (let j = 0; j < cotes; j++) { const o = base + i * (cotes + 1) + j; I.push(o, o + 1, o + cotes + 1, o + 1, o + cotes + 2, o + cotes + 1); }
        return this;
      },
      /** Une palme, une fronde, une grande feuille : une bande courbée, pliée en gouttière, qui part de o vers l'angle a, monte de `leve` puis retombe de `chute`. */
      fronde(o, a, long, larg, { leve = .5, chute = 1, seg = 4, cas = 0, c = '#6a9a3a', pli = .25, s = 1, s0 = 0, bas = .6 } = {}) {
        const base = P.length / 3, ca = Math.cos(a), sa = Math.sin(a), q = new V3(), n = new V3();
        for (let i = 0; i <= seg; i++) { const u = i / seg, x = long * u * (1 - .14 * u * chute), y = long * (leve * u - chute * .62 * u * u), pente = Math.atan2(leve - chute * 1.24 * u, 1);
          for (let j = -1; j <= 1; j++) { const w = j * larg / 2; q.set(o[0] + ca * x - sa * w, o[1] + y + Math.abs(w) * -pli * 1.2, o[2] + sa * x + ca * w); n.set(-ca * Math.sin(pente) * .6 - sa * j * .35, 1, -sa * Math.sin(pente) * .6 + ca * j * .35).normalize(); this.pt(q, n, uv(cas, u, j / 2 + .5), teinte(c, bas + (1.1 - bas) * u), s0 + s * u * u * long * .22); } }
        for (let i = 0; i < seg; i++) for (let j = 0; j < 2; j++) { const e = base + i * 3 + j; I.push(e, e + 3, e + 1, e + 1, e + 3, e + 4); }
        return this;
      },
      /** Un bouquet : `n` carrés de feuilles semés dans un ellipsoïde (r = [x, y, z]) autour de o ; l'ombre est dans le bas et le cœur. */
      bouquet(o, r, n, t, { cas = CASES.rondes, c = '#5a8a34', s = .25, plat = .35, sombre = .5 } = {}) {
        const u = new V3(), v = new V3(), w = new V3(), p = new V3(), q = new V3(), no = new V3();
        for (let i = 0; i < n; i++) {
          const z = al() * 2 - 1, a = al() * TAU, rr = Math.sqrt(1 - z * z), pr = .55 + .45 * Math.cbrt(al()); w.set(rr * Math.cos(a), z, rr * Math.sin(a)); p.set(o[0] + w.x * r[0] * pr, o[1] + w.y * r[1] * pr, o[2] + w.z * r[2] * pr);
          no.set(w.x / r[0], w.y / r[1] + .5 / Math.max(r[1], .4), w.z / r[2]).normalize(); u.set(al() - .5, (al() - .5) * (1 - plat), al() - .5).normalize(); v.copy(u).cross(q.set(al() - .5, al() * .4 + plat * 1.6, al() - .5)).normalize(); const e = t * (.75 + al() * .5), f = sombre + (1.12 - sombre) * borne(w.y * pr * .5 + .5, 0, 1) * (.86 + al() * .28), b = P.length / 3, col = teinte(c, f);
          for (const [x, y] of [[-1, -1], [1, -1], [1, 1], [-1, 1]]) this.pt(q.copy(p).addScaledVector(u, x * e / 2).addScaledVector(v, y * e / 2), no, uv(cas, x / 2 + .5, y / 2 + .5), col, s * (.6 + .4 * al()));
          I.push(b, b + 1, b + 2, b, b + 2, b + 3);
        }
        return this;
      },
      fin() { const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); g.setAttribute('normal', new THREE.Float32BufferAttribute(NO, 3)); g.setAttribute('uv', new THREE.Float32BufferAttribute(UV, 2)); g.setAttribute('color', new THREE.Float32BufferAttribute(C, 3)); g.setAttribute('souple', new THREE.Float32BufferAttribute(S, 1)); g.setIndex(I); return g; }
    };
    return B;
  }
  const P = {
    /** L'herbe : des brins pointus en gerbe, plus sombres au pied. haut en mètres ; loin : un seul triangle par brin, pour les touffes qu'on ne voit jamais de près. */
    herbe({ brins = 5, haut = 1, large = .055, ecart = .22, c = ['#8a7a34', '#e2c878'], g = 3, penche = .35, loin = false } = {}) {
      const al = graine(g), p = [], n = [], col = [], s = [], ix = [], a = new THREE.Color(c[0]), b = new THREE.Color(c[1]), k = new THREE.Color();
      for (let i = 0; i < brins; i++) { const t = al() * TAU, r = al() * ecart, x = Math.cos(t) * r, z = Math.sin(t) * r, d = al() * TAU, h = haut * (.6 + al() * .4), pe = penche * (.3 + al()) * h, w = large * (.7 + al() * .6), ax = Math.cos(d), az = Math.sin(d), o = p.length / 3;
        for (const [u, l] of loin ? [[0, 1], [1, 0]] : [[0, 1], [.5, .8], [1, 0]]) for (const e of l ? [-1, 1] : [0]) { p.push(x + ax * pe * u * u - az * e * w * l, h * u, z + az * pe * u * u + ax * e * w * l); n.push(ax * .25, 1, az * .25); k.copy(a).lerp(b, u); k.multiplyScalar(.62 + .5 * u); col.push(k.r, k.g, k.b); s.push(u * u * h * .4); }
        if (loin) ix.push(o, o + 1, o + 2); else ix.push(o, o + 1, o + 2, o + 1, o + 3, o + 2, o + 2, o + 3, o + 4); }
      const q = new THREE.BufferGeometry(); q.setAttribute('position', new THREE.Float32BufferAttribute(p, 3)); q.setAttribute('normal', new THREE.Float32BufferAttribute(n, 3)); q.setAttribute('color', new THREE.Float32BufferAttribute(col, 3)); q.setAttribute('souple', new THREE.Float32BufferAttribute(s, 1)); q.setIndex(ix); q.userData.brins = true; return q;
    },
    /** L'acacia parasol (Vachellia tortilis) : un tronc qui fourche bas, des branches en éventail, une cime plate à étages. */
    acacia(g = 1) {
      const B = chantier(g), al = B.al, H = 5.2, br = [], bois = '#8a6a4a'; B.tige([[0, -.3, 0, .34], [.12, 1, .05, .25], [.05, 2, .1, .22]], 6, bois);
      for (let i = 0; i < 5; i++) { const a = i * TAU / 5 + al() * .7, r = 1.7 + al() * 1.1, h = H - .35 + (al() - .5) * .8, x = Math.cos(a) * r, z = Math.sin(a) * r; B.tige([[.05, 1.75, .1, .16], [x * .42, 3.3, z * .42, .1], [x, h, z, .035]], 4, bois, 0, .1); br.push([x, h, z]); }
      for (const [x, h, z] of br) B.bouquet([x * 1.05, h + .22, z * 1.05], [1.75, .36, 1.75], 15, 1.25, { cas: 3, c: '#7f9440', plat: .9, s: .16, sombre: .42 });
      return B.bouquet([0, H + .3, 0], [2.2, .34, 2.2], 18, 1.3, { cas: 3, c: '#8ba045', plat: .9, s: .16, sombre: .42 }).fin();
    },
    /** Un buisson rond : feuilles rondes par défaut. */
    buisson({ g = 2, r = .8, c = '#6a8a34', cas = 2, n = 16, t = .8 } = {}) { return chantier(g).bouquet([0, r * .55, 0], [r, r * .6, r], n, t, { cas, c, s: .14, sombre: .4 }).fin(); },
    /** Une fougère basse : des frondes en couronne. */
    fougere({ g = 4, n = 7, long = 1, c = '#4f8f34' } = {}) { const B = chantier(g); for (let i = 0; i < n; i++) B.fronde([0, .02, 0], i * TAU / n + B.al() * .5, long * (.75 + B.al() * .4), long * .52, { cas: 1, c, leve: 1.05 + B.al() * .35, chute: 1.25, seg: 3, pli: .12, bas: .42 }); return B.fin(); },
    /** Un cycas ou un bennettitale : un tronc trapu en écailles et une couronne de palmes raides. */
    cycas({ g = 6, tronc = .7, n = 11, long = 1.5, c = '#4a7a3a' } = {}) { const B = chantier(g); B.tige([[0, -.2, 0, .27], [0, tronc * .5, 0, .3], [0, tronc, 0, .2]], 7, '#7a5a3c'); for (let i = 0; i < n; i++) B.fronde([0, tronc, 0], i * 2.4, long * (.8 + B.al() * .3), long * .34, { cas: 0, c, leve: 1.1 - (i % 3) * .35, chute: .85, seg: 4, pli: .3, s: .5, bas: .55 }); return B.fin(); },
    /** Un palmier : tronc penché, grandes palmes qui retombent. */
    palmier({ g = 7, haut = 5.5, n = 12, long = 2.7, c = '#5a8a34', bois = '#8a6c4c', penche = .7, dattes = 0 } = {}) { const B = chantier(g), x = penche; B.tige([[0, -.3, 0, .25], [x * .25, haut * .4, 0, .17], [x * .65, haut * .75, 0, .15], [x, haut, 0, .17]], 6, bois, 0, .18); for (let i = 0; i < n; i++) B.fronde([x, haut, 0], i * 2.4, long * (.85 + B.al() * .25), long * .36, { cas: 0, c, leve: 1.0 - (i % 4) * .38, chute: 1.35, seg: 5, pli: .3, s0: .18, s: .55, bas: .5 }); if (dattes) for (let i = 0; i < 4; i++) B.bouquet([x + Math.cos(i * 1.7) * .34, haut - .55, Math.sin(i * 1.7) * .34], [.14, .34, .14], 4, .42, { cas: 2, c: '#c06a24', s: .1 }); return B.fin(); },
    /** Une fougère arborescente (Cyathea, Dicksonia) : tronc mince et droit, ombelle de grandes frondes. */
    fougereArbre({ g = 8, haut = 3.6, n = 11, long = 2.3, c = '#4f8c38' } = {}) { const B = chantier(g); B.tige([[0, -.3, 0, .2], [.08, haut * .5, 0, .13], [.1, haut, .04, .15]], 6, '#5a4632', 0, .1); for (let i = 0; i < n; i++) B.fronde([.1, haut, .04], i * 2.4, long * (.85 + B.al() * .25), long * .5, { cas: 1, c, leve: .85 - (i % 3) * .28, chute: 1.0, seg: 4, pli: .1, s0: .1, s: .5, bas: .5 }); return B.fin(); },
    /** Des prêles (Equisetites) : des tiges creuses à nœuds, des collerettes d'aiguilles. */
    prele({ g = 9, n = 6, haut = 1.5, c = '#6f9a4a' } = {}) { const B = chantier(g); for (let i = 0; i < n; i++) { const a = B.al() * TAU, r = B.al() * .4, x = Math.cos(a) * r, z = Math.sin(a) * r, h = haut * (.6 + B.al() * .5); B.tige([[x, -.05, z, .035], [x + .04, h * .5, z, .03], [x + .09, h, z, .01]], 3, c, 0, h * .16); for (let k = 1; k < 5; k++) { const y = h * k / 5; for (const d of [0, 1]) B.fronde([x + .02 * k, y, z], k + d * Math.PI, .3 * (1.15 - k * .14), .2, { cas: 4, c, leve: .9, chute: .5, seg: 1, pli: 0, s0: y * .1, s: .1, bas: .7 }); } } return B.fin(); },
    /** Un araucaria : tronc droit et nu, branches en étages qui se relèvent, cime en dôme. */
    araucaria({ g = 10, haut = 15, c = '#2f5f38' } = {}) { const B = chantier(g), al = B.al; B.tige([[0, -.4, 0, .5], [0, haut * .5, 0, .34], [0, haut, 0, .06]], 7, '#6e5846', 0, .25); for (let e = 0; e < 8; e++) { const u = e / 7, y = haut * (.48 + .5 * u), l = haut * .26 * Math.sin(Math.PI * (.32 + .6 * u)), n = e > 6 ? 4 : 6; for (let i = 0; i < n; i++) { const a = i * TAU / n + e * .55 + al() * .3; B.fronde([0, y, 0], a, l * (.85 + al() * .3), l * .62, { cas: 4, c, leve: .12 + u * .55, chute: .25, seg: 2, pli: .75, s0: .1, s: .35, bas: .55 }); } } return B.bouquet([0, haut, 0], [.9, .7, .9], 6, 1.4, { cas: 4, c, s: .3 }).fin(); },
    /** Un conifère en cône (cyprès chauve, séquoia, Voltzia). */
    conifere({ g = 11, haut = 12, c = '#3a6a38', large = .24 } = {}) { const B = chantier(g), al = B.al; B.tige([[0, -.4, 0, .46], [0, haut * .35, 0, .3], [0, haut, 0, .04]], 6, '#7a5640', 0, .25); for (let e = 0; e < 13; e++) { const u = e / 12, y = haut * (.16 + .82 * u), l = haut * large * (1 - u * .86); for (let i = 0; i < 6; i++) B.fronde([0, y, 0], i * TAU / 6 + e * .8 + al() * .3, l * (.8 + al() * .4), l * .95, { cas: 4, c, leve: .05, chute: .7, seg: 2, pli: .8, s0: .08, s: .3, bas: .5 }); } return B.fin(); },
    /** Un grand arbre à feuilles : tronc, contreforts au besoin, cimes en boules. */
    feuillu({ g = 12, haut = 9, r = 2.6, c = '#3f7a30', cas = 2, bois = '#6a5444', contreforts = 0, boules = 5, n = 22, t = 1.7, lianes = 0 } = {}) {
      const B = chantier(g), al = B.al; B.tige([[0, -.4, 0, .5], [.05, haut * .18, 0, .3], [.1, haut * .55, .1, .24], [0, haut * .85, 0, .1]], 7, bois, 0, .1);
      for (let i = 0; i < contreforts; i++) { const a = i * TAU / contreforts + al() * .4; B.tige([[Math.cos(a) * 1.15, -.35, Math.sin(a) * 1.15, .1], [Math.cos(a) * .42, .75, Math.sin(a) * .42, .13], [Math.cos(a) * .12, 2.2, Math.sin(a) * .12, .14]], 4, bois); }
      for (let i = 0; i < boules; i++) { const a = i * TAU / boules + al(), q = i ? r * .75 : 0, x = Math.cos(a) * q, z = Math.sin(a) * q, y = haut * (.78 + al() * .16) + (i ? 0 : r * .35); B.tige([[.08, haut * .5, .08, .13], [x * .6, y - r * .35, z * .6, .07], [x, y, z, .03]], 3, bois, 0, .1); B.bouquet([x, y, z], [r * .72, r * .5, r * .72], n, t, { cas, c, s: .22, sombre: .34 }); }
      for (let i = 0; i < lianes; i++) { const a = al() * TAU, q = r * (.3 + al() * .7), x = Math.cos(a) * q, z = Math.sin(a) * q, y = haut * .75; B.tige([[x, y, z, .025], [x + .2, y - 1.8, z, .02], [x + .1, y - 3.2 - al() * 2, z, .015]], 3, '#4a6a30', .1, .7); }
      return B.fin();
    },
    /** Un vieux tronc couvert de mousse, sa fougère, et une branche nue où un oiseau se pose : son dessus est à `haut` au-dessus de x = 1,2. */
    perchoir({ g = 15, haut = 2.12, c = '#4a8a34', bois = '#7a6350' } = {}) {
      const B = chantier(g), al = B.al, y = haut - .075;
      B.tige([[0, -.35, 0, .44], [.02, .25, .01, .31], [.06, 1, .03, .25], [.03, 1.8, 0, .24], [-.05, 2.6, -.03, .2], [-.12, 3.5, -.02, .15], [-.1, 4.3, .05, .06]], 11, bois);
      for (let i = 0; i < 4; i++) { const a = i * TAU / 4 + .5 + al() * .4, x = Math.cos(a), z = Math.sin(a); B.tige([[x * .8, -.3, z * .8, .05], [x * .42, .16, z * .42, .1], [x * .15, .75, z * .15, .12]], 6, bois); }
      B.tige([[-.02, y - .26, 0, .13], [.3, y - .07, .01, .1], [.7, y, 0, .082], [1.2, y, 0, .075], [1.7, y - .02, .02, .058], [2.15, y + .1, .06, .02]], 8, bois);
      B.tige([[1.62, y - .02, .02, .04], [1.86, y - .02, .22, .025], [2.05, y + .06, .4, .01]], 5, bois); B.tige([[-.05, 2.6, -.03, .1], [-.5, 3.2, .12, .06], [-.85, 3.9, .2, .02]], 6, bois); B.tige([[-.12, 3.4, -.02, .09], [.1, 3.9, -.4, .05], [.2, 4.4, -.7, .02]], 6, bois);
      for (const [x, h, z, r] of [[-.85, 4, .2, .8], [.1, 4.6, -.6, .8], [-.2, 4.75, .2, .85]]) B.bouquet([x, h, z], [r, r * .55, r], 15, .8, { cas: 2, c, s: .1, sombre: .4 });
      B.bouquet([2.12, y + .12, .06], [.22, .14, .22], 5, .42, { cas: 2, c, s: .06, sombre: .6 }); B.bouquet([2.05, y + .1, .42], [.18, .12, .18], 4, .38, { cas: 2, c, s: .06, sombre: .6 });
      for (let i = 0; i < 7; i++) B.fronde([-.2, 1.72, .1], i * TAU / 7 + al() * .4 + .3, .62 * (.8 + al() * .4), .24, { cas: 1, c: '#5a9a3c', leve: .8, chute: 1.3, seg: 4, pli: .15, bas: .5, s: .3 });      // une fougère posée sur le tronc : elle vit là-haut sans prendre rien à l'arbre
      return B.fin();
    },
    /** De grandes feuilles du sous-bois (héliconia, bananier sauvage). */
    grandesFeuilles({ g = 13, n = 7, long = 1.5, c = '#3f8f38' } = {}) { const B = chantier(g); for (let i = 0; i < n; i++) B.fronde([0, 0, 0], i * 2.4, long * (.7 + B.al() * .5), long * .36, { cas: 5, c, leve: 1.7 - (i % 3) * .35, chute: 1.45, seg: 4, pli: .35, bas: .45, s: .7 }); return B.fin(); }
  };
  const materiaux = {};
  /** Le matériau des plantes à feuilles, et celui des herbes : un seul de chaque pour tout le jeu. */
  const matFeuille = () => materiaux.f || (materiaux.f = habille(new THREE.MeshLambertMaterial({ map: feuillage(), vertexColors: true, alphaTest: .42, side: THREE.DoubleSide }), { vent: true, feuille: true }));
  const matHerbe = () => materiaux.h || (materiaux.h = habille(new THREE.MeshLambertMaterial({ vertexColors: true, side: THREE.DoubleSide }), { vent: 'herbe', feuille: true }));

  /** Sème une plante : `places` = [{ x, y, z, e (échelle), ey (échelle en hauteur), r (rotation), c (teinte) }]. `allege` : N.detail en retire si l'appareil peine. */
  const allegeables = [], autres = [];
  function seme(geo, places, { ombre = false, allege = false, nom = 'plante', recoit = true } = {}) {
    const im = new THREE.InstancedMesh(geo, geo.userData.brins ? matHerbe() : matFeuille(), places.length), o = new THREE.Object3D(), k = new THREE.Color();
    places.forEach((p, i) => { o.position.set(p.x, p.y, p.z); o.rotation.set(0, p.r || 0, 0); o.scale.set(p.e || 1, p.ey || p.e || 1, p.e || 1); o.updateMatrix(); im.setMatrixAt(i, o.matrix); im.setColorAt(i, k.set(p.c || '#ffffff')); });
    im.castShadow = ombre; im.receiveShadow = recoit; im.name = nom; im.computeBoundingSphere(); im.userData.tous = places.length;
    if (ombre && !geo.userData.brins) im.customDepthMaterial = materiaux.d || (materiaux.d = new THREE.MeshDepthMaterial({ depthPacking: THREE.RGBADepthPacking, map: feuillage(), alphaTest: .42, side: THREE.DoubleSide }));
    if (allege) { im.raycast = () => {}; allegeables.push(im); } else autres.push(im); return im;
  }

  // ---------------------------------------------------------------- l'air
  const airs = [];
  const PLUS = { poussiere: { n: 150, boite: [34, 9, 34], taille: .09, c: '#ffe9b8', v: [.35, .05, .2], a: .55, flotte: 1.2 }, insectes: { n: 40, boite: [26, 5, 26], taille: .05, c: '#2a2418', v: [.1, 0, .1], a: .8, flotte: 3.5 }, lucioles: { n: 36, boite: [24, 4, 24], taille: .13, c: '#e8ff9a', v: [.1, .03, 0], a: .95, flotte: 1.6, pulse: 1 }, neige: { n: 320, boite: [44, 20, 44], taille: .13, c: '#ffffff', v: [.5, -1.5, .2], a: .95, flotte: .7 }, pollen: { n: 90, boite: [26, 8, 26], taille: .07, c: '#f4ffd8', v: [.12, -.06, .1], a: .7, flotte: .9 } };
  /** Des grains dans l'air autour de l'œil, calculés par la carte graphique : poussiere, insectes, lucioles, neige, pollen. */
  function air(sorte, plus = {}) {
    const S = { ...PLUS[sorte], ...plus }, al = graine(sorte.length * 31), p = new Float32Array(S.n * 3); for (let i = 0; i < p.length; i++) p[i] = al();
    const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.BufferAttribute(p, 3));
    const m = new THREE.Points(g, new THREE.ShaderMaterial({ transparent: true, depthWrite: false, uniforms: { nCam: U.nCam, nTemps: U.nTemps, b: { value: new V3(...S.boite) }, v: { value: new V3(...S.v) }, t: { value: S.taille }, f: { value: S.flotte }, c: { value: rgb(S.c) }, a: { value: S.a }, pu: { value: S.pulse || 0 }, h: { value: 700 }, base: { value: S.base || 0 }, e: { value: 1 } },
      vertexShader: 'uniform vec3 nCam, b, v; uniform float nTemps, t, f, h, pu, base, e; varying float q; void main() { vec3 p = position * b + v * nTemps; p += e * f * .35 * vec3(sin(nTemps * f * .7 + position.y * 40.0), sin(nTemps * f * .9 + position.z * 50.0) * .5, cos(nTemps * f * .6 + position.x * 60.0)); vec3 o = vec3(nCam.x - b.x * .5, base, nCam.z - b.z * .5); p = mod(p - o, b) + o; vec4 g = viewMatrix * vec4(p, 1.0); q = smoothstep(.5 * e, 3.0 * e, -g.z) * (1.0 - smoothstep(b.x * .36, b.x * .5, length(p.xz - nCam.xz))); q *= mix(1.0, max(0.0, sin(nTemps * 1.7 + position.x * 90.0)), pu); gl_Position = projectionMatrix * g; gl_PointSize = clamp(t * h / max(-g.z, .4) * (.6 + position.x * .8), 1.0, 26.0); }',
      fragmentShader: 'uniform vec3 c; uniform float a; varying float q; void main() { float d = length(gl_PointCoord - .5); gl_FragColor = vec4(c, a * q * smoothstep(.5, .12, d)); }' }));
    m.frustumCulled = false; m.renderOrder = 11; m.name = 'air-' + sorte; m.raycast = () => {}; m.onBeforeRender = r => { m.material.uniforms.h.value = r.domElement.height * .9; }; m.userData.echelle = e => { const u = m.material.uniforms; u.b.value.set(...S.boite).multiplyScalar(e); u.v.value.set(...S.v).multiplyScalar(e); u.t.value = S.taille * e; u.f.value = S.flotte; u.e.value = e; u.base.value = (S.base || 0) * e; }; m.userData.force = x => { m.material.uniforms.a.value = S.a * x; m.visible = x > .02 && vif > 0 && (!calme || sorte === 'lucioles'); }; if (calme) m.visible = false; airs.push(m); return m;
  }
  /** La pluie : des traits fins qui tombent autour de l'œil. force(x) la règle de 0 à 1. */
  function pluie(n = 420) {
    const al = graine(19), p = [], e = []; for (let i = 0; i < n; i++) { const q = [al(), al(), al()]; p.push(...q, ...q); e.push(0, 1); }
    const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(p, 3)); g.setAttribute('bout', new THREE.Float32BufferAttribute(e, 1));
    const m = new THREE.LineSegments(g, new THREE.ShaderMaterial({ transparent: true, depthWrite: false, uniforms: { nCam: U.nCam, nTemps: U.nTemps, a: { value: 0 }, k: { value: 1 } }, vertexShader: 'attribute float bout; uniform vec3 nCam; uniform float nTemps, k; varying float q; void main() { vec3 b = vec3(26.0, 14.0, 26.0) * k, p = position * b + vec3(1.2, -13.0, .6) * k * nTemps, o = nCam - b * vec3(.5, .55, .5); p = mod(p - o, b) + o; p -= vec3(.06, -.62, .03) * k * bout; vec4 e = viewMatrix * vec4(p, 1.0); q = (1.0 - bout * .8) * smoothstep(1.0 * k, 4.0 * k, -e.z); gl_Position = projectionMatrix * e; }', fragmentShader: 'uniform float a; varying float q; void main() { gl_FragColor = vec4(.86, .92, .96, a * q); }' }));
    m.frustumCulled = false; m.renderOrder = 12; m.visible = false; m.name = 'pluie'; m.raycast = () => {}; m.userData.echelle = e => { m.material.uniforms.k.value = e; }; m.userData.force = x => { m.material.uniforms.a.value = x * .42; m.visible = x > .02 && vif > 0 && !calme; }; airs.push(m); return m;
  }
  /** Des rais de lumière : `places` = [{ x, y, z (le pied), l (largeur), h (longueur) }], couchés dans l'axe du soleil. */
  function rais(places, { c = '#fff2c0', force = .22 } = {}) {
    const p = [], d = [], ix = []; places.forEach((r, i) => { for (const [u, v] of [[-1, 0], [1, 0], [1, 1], [-1, 1]]) { p.push(r.x, r.y, r.z); d.push(u * r.l, v * r.h, i * 7.3 % 1, v); } const o = i * 4; ix.push(o, o + 1, o + 2, o, o + 2, o + 3); });
    const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(p, 3)); g.setAttribute('rai', new THREE.Float32BufferAttribute(d, 4)); g.setIndex(ix);
    const m = new THREE.Mesh(g, new THREE.ShaderMaterial({ transparent: true, depthWrite: false, side: THREE.DoubleSide, blending: THREE.AdditiveBlending, uniforms: { nSoleil: U.nSoleil, nTemps: U.nTemps, nBruit: U.nBruit, c: { value: rgb(c) }, a: { value: force } },
      vertexShader: 'attribute vec4 rai; uniform vec3 nSoleil; varying vec3 q; varying float loin; void main() { vec4 w = modelMatrix * vec4(position, 1.0); float e = length(modelMatrix[0].xyz); vec3 s = normalize(nSoleil + vec3(0.0, .25, 0.0)), k = normalize(cross(s, w.xyz - cameraPosition)); w.xyz += s * rai.y * e + k * rai.x * e * (1.0 - rai.w * .35); q = vec3(sign(rai.x), rai.w, rai.z); vec4 v = viewMatrix * w; loin = -v.z; gl_Position = projectionMatrix * v; }',
      fragmentShader: 'uniform vec3 c; uniform float a, nTemps; uniform sampler2D nBruit; varying vec3 q; varying float loin; void main() { float b = 1.0 - abs(q.x); b *= b * (3.0 - 2.0 * b); float s = texture2D(nBruit, vec2(q.x * .13 + q.z, q.z + nTemps * .008)).r; gl_FragColor = vec4(c * a * b * (.35 + s) * smoothstep(0.0, .25, q.y) * (1.0 - smoothstep(.55, 1.0, q.y)) * smoothstep(2.0, 9.0, loin), 1.0); }' }));
    m.frustumCulled = false; m.renderOrder = 10; m.name = 'rais'; m.raycast = () => {}; m.userData.force = x => { m.material.uniforms.a.value = force * x; m.visible = x > .02 && vif > .3; }; airs.push(m); return m;
  }
  /** Des oiseaux au loin qui tournent en battant des ailes. */
  function oiseaux(n = 9, { R = 60, haut = 26, c = '#3a3028', taille: t = 1.3 } = {}) {
    const al = graine(41), p = [], d = [], a = [], ix = []; for (let i = 0; i < n; i++) { const s = [al() * TAU, R * (.55 + al() * .5), haut * (.8 + al() * .4), al() * 6]; for (const [x, z, e] of [[0, .45, 0], [0, -.4, 0], [-1, -.1, 1], [1, -.1, 1]]) { p.push(x * t, 0, z * t); d.push(...s); a.push(e); } const o = i * 4; ix.push(o, o + 1, o + 2, o, o + 3, o + 1); }
    const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(p, 3)); g.setAttribute('vol', new THREE.Float32BufferAttribute(d, 4)); g.setAttribute('aile', new THREE.Float32BufferAttribute(a, 1)); g.setIndex(ix);
    const m = new THREE.Mesh(g, new THREE.ShaderMaterial({ side: THREE.DoubleSide, uniforms: { nTemps: U.nTemps, c: { value: rgb(c) }, nBas: U.nBas }, vertexShader: 'attribute vec4 vol; attribute float aile; uniform float nTemps; void main() { float t = vol.x + nTemps * 5.0 / vol.y, b = sin(nTemps * 7.0 + vol.w) * smoothstep(-.2, .4, sin(nTemps * .5 + vol.w)); vec3 q = position; q.y += aile * (b * .55 + .22); vec2 r = vec2(cos(t), sin(t)); vec3 o = vec3(r.x, 0.0, r.y) * (vol.y + q.x) + vec3(-r.y, 0.0, r.x) * q.z; o.y = vol.z + q.y + sin(t * 2.0) * 2.0; gl_Position = projectionMatrix * modelViewMatrix * vec4(o, 1.0); }', fragmentShader: 'uniform vec3 c, nBas; void main() { gl_FragColor = vec4(mix(c, nBas, .3), 1.0); }' }));
    m.frustumCulled = false; m.name = 'oiseaux'; m.raycast = () => {}; return m;
  }

  // ---------------------------------------------------------------- à chaque image
  let vif = 1;
  /** Combien de nature : 1 tout, .5 la moitié des herbes, 0 ni air ni rais et le quart des herbes. */
  function detail(x) { vif = x; if ((x <= 0) !== simple) { simple = x <= 0; for (const m of simplifiables) { simplifie(m); m.needsUpdate = true; } } for (const m of allegeables) m.count = Math.ceil(m.userData.tous * Math.max(.22, x)); for (const m of autres) m.count = x > 0 ? m.userData.tous : Math.ceil(m.userData.tous * .6); for (const m of airs) if (x <= 0) m.visible = false; }
  function image(dt, cam) { U.nTemps.value += dt; if (!calme) U.nTempsV.value += dt; if (cam) U.nCam.value.setFromMatrixPosition(cam.matrixWorld); }
  /** Les bêtes couchent l'herbe où elles passent : [{ x, y, z, r }], six au plus. */
  function pas(L) { for (let i = 0; i < 6; i++) { const p = L[i], u = U.nPas.value[i]; if (p) u.set(p.x, p.y, p.z, p.r); else u.set(0, -999, 0, 1); } }

  return { U, heure, habille, ciel, eau, plantes: P, chantier, seme, air, pluie, rais, oiseaux, detail, image, pas, matFeuille, matHerbe, bruit: tBruit, vent(x) { U.nVent.value = x; } };
}
