/* Le grand chantier : le monde (three.js).
 *
 * Un terrain dont on creuse, remplit et tasse vraiment la terre (une grille de hauteurs), l'école qui monte morceau
 * par morceau, le décor fondu en deux maillages, la poussière, les mottes, la caméra et la qualité qui s'adapte.
 * Les modèles viennent de modeles/*.glb (voir outils/). Les engins articulés sont dans engins.js, les règles dans
 * missions.js. Repère : 1 unité = 1 m, x vers la droite, y vers le haut, z vers l'enfant. L'école est au centre. */
import * as T from '../jeu-3d-globe/moteur/three.min.js';
import { matiereTout, cielReflets, preparer } from './matieres.js';
import { cherche, petiteImage, ajuste } from './chargeur.js';

export const TAU = Math.PI * 2;
export const mel = (a, b, t) => a + (b - a) * t;
export const borne = (v, a, b) => Math.max(a, Math.min(b, v));
export const lisse = (a, b, x) => { const t = borne((x - a) / (b - a), 0, 1); return t * t * (3 - 2 * t); };
export const amorti = (k, dt) => 1 - Math.exp(-k * dt);
export function hasard(graine) { let a = graine >>> 0; return () => { a |= 0; a = a + 0x6D2B79F5 | 0; let t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }
const h2 = (x, z) => { const s = Math.sin(x * 127.1 + z * 311.7) * 43758.5453; return s - Math.floor(s); };
export function bruit(x, z) { const i = Math.floor(x), j = Math.floor(z), u = x - i, v = z - j, a = u * u * (3 - 2 * u), b = v * v * (3 - 2 * v); return mel(mel(h2(i, j), h2(i + 1, j), a), mel(h2(i, j + 1), h2(i + 1, j + 1), a), b); }

export function webglPossible() {
  try { const c = document.createElement('canvas'); return !!(c.getContext('webgl2')); } catch (e) { return false; }
}

/* la grille fine, là où l'on travaille */
const X0 = -22, X1 = 22, Z0 = -14, Z1 = 18, PAS = 0.25, NX = (X1 - X0) / PAS + 1, NZ = (Z1 - Z0) / PAS + 1;

export function creerMonde(toile, opt = {}) {
  const calme = !!opt.calme;
  const rendu = new T.WebGLRenderer({canvas: toile, antialias: opt.qualite !== 'mini', powerPreference: 'high-performance'});
  rendu.toneMapping = T.ACESFilmicToneMapping; rendu.toneMappingExposure = 1.08; rendu.localClippingEnabled = true;
  rendu.shadowMap.enabled = true; rendu.shadowMap.type = T.PCFShadowMap; rendu.shadowMap.autoUpdate = false;
  let ratio = Math.min(window.devicePixelRatio || 1, 1.6), niveau = 0, largeur = 1, haut = 1, temps = 0;
  const scene = new T.Scene(), camera = new T.PerspectiveCamera(32, 1, 0.5, 600);
  scene.fog = new T.Fog(0xd9e4e2, 75, 330);
  const reflets = cielReflets(rendu); scene.environment = reflets; scene.environmentIntensity = 0.55;
  const _v = new T.Vector3(), _w = new T.Vector3(), _c = new T.Color(), _m = new T.Matrix4(), _q = new T.Quaternion(), _s = new T.Vector3(), _e = new T.Euler();
  const mat = matiereTout(), gab = {};

  /* ---- la lumière : un soleil d'après-midi, chaud, et un ciel qui adoucit les ombres ---- */
  scene.add(new T.HemisphereLight(0xd6e8ff, 0xb98d5a, 0.75));
  const soleil = new T.DirectionalLight(0xffdfae, 3.3), DIR = new T.Vector3(-0.56, 0.78, 0.46).normalize();
  soleil.castShadow = true; soleil.shadow.mapSize.set(2048, 2048); soleil.shadow.radius = 3.2; soleil.shadow.bias = -0.0004; soleil.shadow.normalBias = 0.05;
  soleil.shadow.camera.near = 1; soleil.shadow.camera.far = 160; scene.add(soleil, soleil.target);
  let rOmbre = 0;
  function placerSoleil(c, r) {
    r = Math.ceil(r / 4) * 4; const k = soleil.shadow.camera;
    if (r !== rOmbre) { rOmbre = r; k.left = k.bottom = -r; k.right = k.top = r; k.updateProjectionMatrix(); }
    const p = 2 * r / 512;                          // on avance par petits pas : l'ombre ne scintille pas
    soleil.target.position.set(Math.round(c.x / p) * p, 0, Math.round(c.z / p) * p); soleil.position.copy(soleil.target.position).addScaledVector(DIR, 80);
  }

  /* ---- petits outils de scène ---- */
  function copie(nom, ombre = true) {
    if (!gab[nom]) throw new Error('modèle inconnu : ' + nom);
    const o = gab[nom].clone(true); o.traverse(x => { if (x.isMesh) { x.material = mat; x.castShadow = ombre; x.receiveShadow = true; } }); return o;
  }
  function piece(o, nom) { let r = null; o.traverse(x => { if (!r && x.name === nom) r = x; }); return r; }
  /* fond plusieurs objets en un seul maillage : un seul appel de dessin */
  function fusion(liste) {
    let n = 0, ni = 0; const L = [];
    for (const o of liste) { o.updateMatrixWorld(true); o.traverse(x => { if (x.isMesh) { L.push(x); n += x.geometry.attributes.position.count; ni += x.geometry.index.count; } }); }
    const P = new Float32Array(n * 3), N = new Int8Array(n * 4), C = new Uint8Array(n * 4), I = new Uint32Array(ni), nm = new T.Matrix3(); let a = 0, b = 0;
    for (const x of L) {
      const g = x.geometry, p = g.attributes.position, q = g.attributes.normal, c = g.attributes.color, m = x.matrixWorld; nm.getNormalMatrix(m); const inv = m.determinant() < 0;
      for (let i = 0; i < p.count; i++) {
        _v.fromBufferAttribute(p, i).applyMatrix4(m); P[(a + i) * 3] = _v.x; P[(a + i) * 3 + 1] = _v.y; P[(a + i) * 3 + 2] = _v.z;
        _v.fromBufferAttribute(q, i).applyMatrix3(nm).normalize(); N[(a + i) * 4] = _v.x * 127; N[(a + i) * 4 + 1] = _v.y * 127; N[(a + i) * 4 + 2] = _v.z * 127;
        for (let k = 0; k < 4; k++) C[(a + i) * 4 + k] = Math.round(c.getComponent(i, k) * 255);
      }
      for (let i = 0; i < g.index.count; i += 3) { I[b + i] = a + g.index.getX(i); I[b + i + 1] = a + g.index.getX(i + (inv ? 2 : 1)); I[b + i + 2] = a + g.index.getX(i + (inv ? 1 : 2)); }
      a += p.count; b += g.index.count;
    }
    const g = new T.BufferGeometry(); g.setAttribute('position', new T.BufferAttribute(P, 3)); g.setAttribute('normal', new T.BufferAttribute(N, 4, true)); g.setAttribute('color', new T.BufferAttribute(C, 4, true)); g.setIndex(new T.BufferAttribute(I, 1));
    g.computeBoundingSphere(); const me = new T.Mesh(g, mat); me.castShadow = me.receiveShadow = true; return me;
  }
  const pose = (nom, x, y, z, r = 0, e = 1) => { const o = copie(nom); o.position.set(x, y, z); o.rotation.y = r; o.scale.setScalar(e); return o; };

  /* ================================================================ LE SOL */
  function toileGrains() {        // des grains de terre et des cailloux, pour la couleur et le relief fin
    const n = 512, c = document.createElement('canvas'); c.width = c.height = n; const g = c.getContext('2d'), al = hasard(5);
    g.fillStyle = 'rgb(206,206,206)'; g.fillRect(0, 0, n, n);
    const rond = (x, y, r, col) => { g.fillStyle = col; for (const dx of [0, n, -n]) for (const dy of [0, n, -n]) if (x + dx > -r && x + dx < n + r && y + dy > -r && y + dy < n + r) { g.beginPath(); g.ellipse(x + dx, y + dy, r, r * (0.6 + 0.4 * h2(x, y)), x, 0, TAU); g.fill(); } };
    for (let i = 0; i < 260; i++) { const v = al() < 0.5 ? 150 : 246; rond(al() * n, al() * n, 14 + al() * 42, `rgba(${v},${v},${v},.10)`); }
    for (let i = 0; i < 5200; i++) { const v = 150 + al() * 105 | 0; rond(al() * n, al() * n, 0.7 + al() * 1.9, `rgba(${v},${v},${v},.6)`); }
    for (let i = 0; i < 120; i++) { const x = al() * n, y = al() * n, r = 2.4 + al() * 4.2; rond(x + 1.5, y + 2, r, 'rgba(95,95,95,.75)'); const v = 205 + al() * 50 | 0; rond(x, y, r, `rgb(${v},${v},${v})`); }
    const t = new T.CanvasTexture(c); t.wrapS = t.wrapT = T.RepeatWrapping; t.anisotropy = 4; t.generateMipmaps = true; return t;
  }
  const grains = toileGrains();
  function matSol() {
    const m = new T.MeshStandardMaterial({vertexColors: true, roughness: 0.96, metalness: 0});
    m.onBeforeCompile = sh => {
      sh.uniforms.uGrains = {value: grains};
      sh.vertexShader = sh.vertexShader.replace('#include <common>', '#include <common>\nvarying vec3 vMonde;').replace('#include <begin_vertex>', '#include <begin_vertex>\n vMonde = position;');
      sh.fragmentShader = sh.fragmentShader.replace('#include <common>', '#include <common>\nvarying vec3 vMonde; uniform sampler2D uGrains; float gr;')
        .replace('#include <color_fragment>', `#include <color_fragment>
          { vec3 nn = abs(normalize(cross(dFdx(vMonde), dFdy(vMonde)))); vec2 uvp = nn.y > .55 ? vMonde.xz : nn.x > nn.z ? vMonde.zy : vMonde.xy;
            float a = texture2D(uGrains, uvp * .31).r, b = texture2D(uGrains, uvp * .067 + .37).r; float d = length(vViewPosition);
            gr = mix(a, .8, smoothstep(18., 95., d)); diffuseColor.rgb *= mix(.52, 1.28, gr) * mix(.8, 1.17, b); }`)
        .replace('#include <normal_fragment_maps>', `
          { vec3 sx = dFdx(-vViewPosition), sy = dFdy(-vViewPosition); float f = 1. - smoothstep(12., 60., length(vViewPosition));
            vec3 r1 = cross(sy, normal), r2 = cross(normal, sx); float det = dot(sx, r1);
            vec3 g = sign(det) * (dFdx(gr) * r1 + dFdy(gr) * r2) * .035 * f; normal = normalize(abs(det) * normal - g); }`);
    };
    return m;
  }
  const mSol = matSol(), mSolLoin = matSol();
  const TERRE = new T.Color(0xc08a52), CLAIRE = new T.Color(0xd8aa70), FOND = new T.Color(0x8f5c34), HERBE1 = new T.Color(0x86b84a), HERBE2 = new T.Color(0x5f9a3c), LOIN = new T.Color(0x86b273), TASSE = new T.Color(0xcdb083), PISTE = new T.Color(0xc99c66);
  function pelouse(x, z) {          // 1 : herbe ; 0 : terre
    const b = (bruit(x * 0.35, z * 0.35) - 0.5) * 3 + (bruit(x * 1.3, z * 1.3) - 0.5) * 1.2;
    const dedans = Math.max(Math.abs(x) - 19.5, Math.abs(z - 2) - 14.2) + b;
    const piste = x > 0 && x < 96 ? Math.max(Math.abs(z) - (x > 70 ? 8.5 : 8) + 0.1, x - 92) + b * 0.8 : 9;
    return lisse(-0.4, 0.7, Math.min(dedans, piste));
  }
  function relief(x, z) {
    const r = Math.max(Math.hypot(x * 0.8, z) - 42, 0), a = Math.atan2(z, x), route = x > 0 ? 1 - lisse(14, 26, Math.abs(z)) * 1 : 0;
    return Math.pow(Math.min(r, 150) / 150, 1.35) * (22 + 11 * Math.sin(a * 3 + 1) + 6 * Math.sin(a * 7 + 2)) * (1 - route * lisse(130, 90, x)) + pelouse(x, z) * 0.06 + (bruit(x * 0.12, z * 0.12) - 0.5) * 0.9 * lisse(24, 40, Math.max(Math.abs(x) * (x > 0 && Math.abs(z) < 14 ? 0 : 1), Math.abs(z) + 4));
  }
  const H = new Float32Array(NX * NZ), H0 = new Float32Array(NX * NZ), DUR = new Float32Array(NX * NZ);     // hauteur, hauteur de départ, terre tassée (0 à 1)
  let geoSol = null, sale = null, salir = false;
  /* ce qui ne change jamais d'une mission à l'autre (relief, herbe, taches de couleur) : calculé une fois, au premier terrain */
  let FIXE = null;
  function fixe() {
    if (FIXE) return FIXE; const n = NX * NZ, f = {relief: new Float64Array(n), herbe: new Float64Array(n), clair: new Float64Array(n), vert: new Float64Array(n), b1: new Float64Array(n), b2: new Float64Array(n), b3: new Float64Array(n), b4: new Float64Array(n)};
    for (let j = 0; j < NZ; j++) for (let i = 0; i < NX; i++) { const k = j * NX + i, x = X0 + i * PAS, z = Z0 + j * PAS; f.relief[k] = relief(x, z); f.herbe[k] = pelouse(x, z); f.clair[k] = bruit(x * 0.5 + 9, z * 0.5); f.vert[k] = bruit(x * 0.4, z * 0.4); f.b1[k] = bruit(x * 0.55, z * 0.55); f.b2[k] = bruit(x * 1.7, z * 1.7); f.b3[k] = bruit(x * 0.7, z * 0.7); f.b4[k] = bruit(x * 0.8 + 3, z * 0.8); }
    return FIXE = f;
  }
  const ind = (i, j) => j * NX + i;
  function teinteSol(k, x, z, out) {
    const F = fixe(), prof = H0[k] - H[k], g = F.herbe[k];
    out.copy(TERRE).lerp(CLAIRE, F.clair[k] * 0.75);
    out.lerp(FOND, lisse(0.02, 0.8, prof) * 0.75); if (prof < -0.02) out.lerp(FOND, lisse(0.02, 0.5, -prof) * 0.45);
    out.lerp(TASSE, DUR[k] * 0.85);
    if (g > 0) { _c.copy(HERBE2).lerp(HERBE1, F.vert[k]); out.lerp(_c, g * (1 - lisse(0.05, 0.2, Math.abs(prof)))); }
    return out;
  }
  const _t = new T.Color();
  function majSol(i0, i1, j0, j1) {       // recalcule sommets, couleurs et normales d'un rectangle de la grille
    const P = geoSol.attributes.position, N = geoSol.attributes.normal, C = geoSol.attributes.color;
    i0 = Math.max(0, i0 - 1); j0 = Math.max(0, j0 - 1); i1 = Math.min(NX - 1, i1 + 1); j1 = Math.min(NZ - 1, j1 + 1);
    for (let j = j0; j <= j1; j++) for (let i = i0; i <= i1; i++) {
      const k = ind(i, j), x = X0 + i * PAS, z = Z0 + j * PAS;
      P.array[k * 3 + 1] = H[k];
      const nx = (H[ind(Math.max(0, i - 1), j)] - H[ind(Math.min(NX - 1, i + 1), j)]) / (2 * PAS), nz = (H[ind(i, Math.max(0, j - 1))] - H[ind(i, Math.min(NZ - 1, j + 1))]) / (2 * PAS), l = 1 / Math.hypot(nx, 1, nz);
      N.array[k * 3] = nx * l; N.array[k * 3 + 1] = l; N.array[k * 3 + 2] = nz * l;
      teinteSol(k, x, z, _t); C.array[k * 3] = _t.r; C.array[k * 3 + 1] = _t.g; C.array[k * 3 + 2] = _t.b;
    }
    P.needsUpdate = N.needsUpdate = C.needsUpdate = true;
  }
  const sol = {
    X0, X1, Z0, Z1, PAS, NX, NZ, H, H0, DUR, ind, matiere: mSol,
    hauteur(x, z) {
      if (x <= X0 || x >= X1 || z <= Z0 || z >= Z1) return relief(x, z);
      const u = (x - X0) / PAS, v = (z - Z0) / PAS, i = Math.min(NX - 2, Math.floor(u)), j = Math.min(NZ - 2, Math.floor(v)), a = u - i, b = v - j;
      return mel(mel(H[ind(i, j)], H[ind(i + 1, j)], a), mel(H[ind(i, j + 1)], H[ind(i + 1, j + 1)], a), b);
    },
    /* f(x, z, hauteur, k) -> nouvelle hauteur, sur tous les points du rectangle */
    modifier(x0, x1, z0, z1, f) {
      const i0 = Math.max(1, Math.ceil((x0 - X0) / PAS)), i1 = Math.min(NX - 2, Math.floor((x1 - X0) / PAS)), j0 = Math.max(1, Math.ceil((z0 - Z0) / PAS)), j1 = Math.min(NZ - 2, Math.floor((z1 - Z0) / PAS));
      if (i1 < i0 || j1 < j0) return;
      for (let j = j0; j <= j1; j++) for (let i = i0; i <= i1; i++) { const k = ind(i, j); H[k] = f(X0 + i * PAS, Z0 + j * PAS, H[k], k); }
      if (!sale) sale = [i0, i1, j0, j1]; else sale = [Math.min(sale[0], i0), Math.max(sale[1], i1), Math.min(sale[2], j0), Math.max(sale[3], j1)];
      salir = true;
    },
    creuser(x, z, r, prof, fond = -9) { sol.modifier(x - r, x + r, z - r, z + r, (a, b, h, k) => { const d = Math.hypot(a - x, b - z) / r; if (d >= 1) return h; const e = Math.max(fond, h - prof * (1 - d * d) * (0.88 + 0.24 * h2(a, b))); if (e < h) DUR[k] = 0; return Math.min(h, e); }); },
    verser(x, z, r, q) { sol.modifier(x - r, x + r, z - r, z + r, (a, b, h, k) => { const d = Math.hypot(a - x, b - z) / r; if (d >= 1) return h; DUR[k] = 0; return h + q * Math.pow(1 - d, 1.2) * (0.85 + 0.3 * h2(b, a)); }); },
    /* le terrain de départ d'une mission */
    remettre(genre) {
      const F = fixe();
      for (let j = 0; j < NZ; j++) for (let i = 0; i < NX; i++) {
        const k = ind(i, j), x = X0 + i * PAS, z = Z0 + j * PAS; H0[k] = F.relief[k]; DUR[k] = 0; let h = H0[k];
        const bord = lisse(0, 2.5, Math.min(x - X0, X1 - x, z - Z0, Z1 - z));
        const plat = lisse(1.2, 0, Math.max(Math.abs(x) - 7.4, Math.abs(z) - 4.9));        // la plateforme de l'école
        const bosse = ((F.b1[k] - 0.4) * 0.42 + (F.b2[k] - 0.5) * 0.16) * bord;
        if (genre === 'brut') h += bosse * lisse(-15, -9, -Math.abs(x)) * 0.8;
        else if (genre === 'nu') h += (F.b3[k] - 0.5) * 0.05 * bord;
        else if (genre === 'bosses') h += plat * (0.1 + Math.max(0, F.b4[k] - 0.25) * 0.75);
        else if (genre === 'plat' || genre === 'fini') { DUR[k] = plat; h += (F.b3[k] - 0.5) * 0.05 * bord * (1 - plat); }
        if (genre === 'fini') DUR[k] = Math.max(plat, lisse(1, 0, Math.max(Math.abs(x) - 13, Math.abs(z - 4) - 10)) * 0.9);
        H[k] = h;
      }
      sale = null; salir = false; majSol(0, NX - 1, 0, NZ - 1);
    },
    maj() { if (salir) { salir = false; const s = sale; sale = null; majSol(...s); if (coupe.visible) majCoupe(); } }
  };
  let maillageSol = null, maillageLoin = null, herbe = null, herbeTotal = 0;
  const uVent = {value: 0};
  function construireSol() {
    const g = geoSol = new T.BufferGeometry(), P = new Float32Array(NX * NZ * 3), I = new Uint32Array((NX - 1) * (NZ - 1) * 6);
    for (let j = 0, k = 0; j < NZ; j++) for (let i = 0; i < NX; i++, k++) { P[k * 3] = X0 + i * PAS; P[k * 3 + 2] = Z0 + j * PAS; }
    for (let j = 0, q = 0; j < NZ - 1; j++) for (let i = 0; i < NX - 1; i++) { const a = ind(i, j), b = a + 1, c = a + NX, d = c + 1; if ((i + j) & 1) { I[q++] = a; I[q++] = c; I[q++] = b; I[q++] = b; I[q++] = c; I[q++] = d; } else { I[q++] = a; I[q++] = c; I[q++] = d; I[q++] = a; I[q++] = d; I[q++] = b; } }
    g.setAttribute('position', new T.BufferAttribute(P, 3)); g.setAttribute('normal', new T.BufferAttribute(new Float32Array(NX * NZ * 3), 3)); g.setAttribute('color', new T.BufferAttribute(new Float32Array(NX * NZ * 3), 3)); g.setIndex(new T.BufferAttribute(I, 1));
    maillageSol = new T.Mesh(g, mSol); maillageSol.receiveShadow = true; maillageSol.castShadow = true; maillageSol.frustumCulled = false; scene.add(maillageSol);
    sol.remettre('brut');
    /* autour : des mailles de plus en plus larges jusqu'aux collines */
    const axe = (a, b, bouts) => { const L = [a, b]; for (let v = a + 2; v < b - 0.5; v += 2) L.push(v); let p = 2, v = a; while (v > -bouts) { p *= 1.13; v -= p; L.push(v); } p = 2; v = b; while (v < bouts) { p *= 1.13; v += p; L.push(v); } return [...new Set(L)].sort((q, r) => q - r); };
    const xs = axe(X0, X1, 300), zs = axe(Z0, Z1, 300), nx = xs.length, nz = zs.length, p2 = [], c2 = [], i2 = [];
    for (const z of zs) for (const x of xs) {
      p2.push(x, relief(x, z), z); const gz = pelouse(x, z), d = Math.hypot(x, z);
      _t.copy(PISTE).lerp(CLAIRE, bruit(x * 0.5, z * 0.5) * 0.5); _c.copy(HERBE2).lerp(HERBE1, bruit(x * 0.13, z * 0.13)); _t.lerp(_c, gz); _t.lerp(LOIN, lisse(50, 200, d) * 0.7); c2.push(_t.r, _t.g, _t.b);
    }
    for (let j = 0; j < nz - 1; j++) for (let i = 0; i < nx - 1; i++) { if (xs[i] >= X0 && xs[i + 1] <= X1 && zs[j] >= Z0 && zs[j + 1] <= Z1) continue; const a = j * nx + i, b = a + 1, c = a + nx, d = c + 1; i2.push(a, c, b, b, c, d); }
    const g2 = new T.BufferGeometry(); g2.setAttribute('position', new T.Float32BufferAttribute(p2, 3)); g2.setAttribute('color', new T.Float32BufferAttribute(c2, 3)); g2.setIndex(i2); g2.computeVertexNormals();
    maillageLoin = new T.Mesh(g2, mSolLoin); maillageLoin.receiveShadow = true; scene.add(maillageLoin);
    /* l'herbe : des touffes recopiées par la carte graphique, seulement là où il y a de la pelouse */
    const br = [], cb = [], ib = [];
    for (let b = 0; b < 6; b++) { const a = b * TAU / 6 + 0.4, l = 0.05, hb = 0.32 + 0.14 * (b % 3), pen = 0.5, q = br.length / 3; for (let k = 0; k < 3; k++) { const t = k / 2, w = l * (1 - t * 0.9), d = 0.08 + pen * t * t * hb; br.push(Math.cos(a) * d + Math.sin(a) * w, t * hb, Math.sin(a) * d - Math.cos(a) * w, Math.cos(a) * d - Math.sin(a) * w, t * hb, Math.sin(a) * d + Math.cos(a) * w); const c = mel(0.62, 1.2, t); cb.push(c, c, c, c, c, c); } for (let k = 0; k < 2; k++) { const i = q + k * 2; ib.push(i, i + 1, i + 2, i + 1, i + 3, i + 2); } }
    const gh = new T.BufferGeometry(); gh.setAttribute('position', new T.Float32BufferAttribute(br, 3)); gh.setAttribute('color', new T.Float32BufferAttribute(cb, 3)); gh.setAttribute('normal', new T.Float32BufferAttribute(br.map((v, i) => i % 3 === 1 ? 1 : 0), 3)); gh.setIndex(ib);
    const mh = new T.MeshLambertMaterial({vertexColors: true, side: T.DoubleSide});
    mh.onBeforeCompile = sh => { sh.uniforms.uVent = uVent; sh.vertexShader = sh.vertexShader.replace('#include <common>', '#include <common>\nuniform float uVent;').replace('#include <begin_vertex>', '#include <begin_vertex>\n { float ph = instanceMatrix[3].x * .4 + instanceMatrix[3].z * .3; transformed.x += sin(uVent * 1.6 + ph) * .28 * transformed.y * transformed.y; }'); };
    const N = 5200, al = hasard(77); herbe = new T.InstancedMesh(gh, mh, N); herbe.receiveShadow = true; herbe.frustumCulled = false; let n = 0, es = 0;
    while (n < N && es++ < 90000) {
      const loin = al() < 0.4, x = loin ? -40 + al() * 135 : -30 + al() * 60, z = loin ? -30 + al() * 58 : -22 + al() * 46;
      if (pelouse(x, z) < 0.75) continue; const e = 0.8 + al() * 0.9;
      _m.compose(_v.set(x, relief(x, z) - 0.04, z), _q.setFromEuler(_e.set(0, al() * TAU, 0)), _s.set(e, e * (0.8 + al() * 0.7), e)); herbe.setMatrixAt(n, _m); herbe.setColorAt(n, _c.copy(HERBE1).lerp(HERBE2, al()).multiplyScalar(0.95 + al() * 0.35)); n++;
    }
    herbe.count = herbeTotal = n; scene.add(herbe);
  }

  /* ---- la coupe : le terrain tranché comme un gâteau, pour voir les couches du sol ---- */
  let zCoupe = 0; const planCoupe = new T.Plane(new T.Vector3(0, 0, -1), 0), CX = 40, CN = 641;
  const gCoupe = new T.BufferGeometry();
  { const P = new Float32Array(CN * 2 * 3), N = new Float32Array(CN * 2 * 3), I = []; for (let i = 0; i < CN; i++) { N[i * 6 + 2] = N[i * 6 + 5] = 1; if (i) { const a = i * 2 - 2; I.push(a, a + 1, a + 3, a, a + 3, a + 2); } } gCoupe.setAttribute('position', new T.BufferAttribute(P, 3)); gCoupe.setAttribute('normal', new T.BufferAttribute(N, 3)); gCoupe.setIndex(I); }
  const mCoupe = new T.MeshStandardMaterial({roughness: 0.95});
  mCoupe.onBeforeCompile = sh => {
    sh.uniforms.uGrains = {value: grains};
    sh.vertexShader = sh.vertexShader.replace('#include <common>', '#include <common>\nvarying vec3 vMonde;').replace('#include <begin_vertex>', '#include <begin_vertex>\n vMonde = position;');
    sh.fragmentShader = sh.fragmentShader.replace('#include <common>', '#include <common>\nvarying vec3 vMonde; uniform sampler2D uGrains;').replace('#include <color_fragment>', `
      { float a = texture2D(uGrains, vMonde.xy * .3).r, b = texture2D(uGrains, vMonde.xy * .06 + .2).r, y = vMonde.y + (b - .75) * .5 + sin(vMonde.x * .9) * .05;
        vec3 c = vec3(.17, .085, .035); c = mix(vec3(.43, .235, .10), c, smoothstep(-.36, -.30, y));
        vec3 dur = mix(vec3(.38, .36, .33), vec3(.62, .58, .5), smoothstep(.62, .95, texture2D(uGrains, vMonde.xy * .16).r));
        c = mix(dur, c, smoothstep(-1.55, -1.46, y)); c *= mix(.6, 1.25, a); c *= mix(1., .82, smoothstep(-3., -6., vMonde.y)); diffuseColor.rgb = c; }`);
  };
  const coupe = new T.Mesh(gCoupe, mCoupe); coupe.visible = false; coupe.receiveShadow = true; coupe.frustumCulled = false; scene.add(coupe);
  function majCoupe() { const P = gCoupe.attributes.position; for (let i = 0; i < CN; i++) { const x = mel(-CX, CX, i / (CN - 1)); P.setXYZ(i * 2, x, sol.hauteur(x, zCoupe - 0.02), zCoupe); P.setXYZ(i * 2 + 1, x, -14, zCoupe); } P.needsUpdate = true; }
  function couper(z) {       // z : le plan de coupe, ou null pour refermer
    const oui = z !== null; coupe.visible = oui; herbe.visible = !oui || false;
    mSol.clippingPlanes = mSolLoin.clippingPlanes = oui ? [planCoupe] : null; mSol.clipShadows = false; if (!oui) { herbe.visible = true; return; }
    zCoupe = z; planCoupe.constant = z; majCoupe();
  }

  /* ================================================================ LE DÉCOR */
  const decor = {};
  function construireDecor() {
    const dome = new T.Mesh(new T.SphereGeometry(500, 32, 18), new T.ShaderMaterial({side: T.BackSide, depthWrite: false, fog: false, toneMapped: false,
      vertexShader: 'varying vec3 vP; void main(){ vP = position; gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.); }',
      fragmentShader: `varying vec3 vP; void main(){ vec3 d = normalize(vP); float h = d.y; vec3 c = mix(vec3(.99, .93, .82), vec3(.62, .82, .95), smoothstep(-.01, .16, h)); c = mix(c, vec3(.25, .56, .88), smoothstep(.1, .7, h));
        float s = max(0., dot(d, normalize(vec3(-.56, .5, -.7)))); c += vec3(1., .85, .55) * pow(s, 24.) * .35; gl_FragColor = vec4(c, 1.); }`}));
    dome.renderOrder = -10; dome.frustumCulled = false; scene.add(dome); decor.dome = dome;
    /* les nuages : des boules fondues ensemble */
    const al = hasard(31), geo = new T.IcosahedronGeometry(1, 3), P = [], N = [];
    for (let i = 0; i < 12; i++) { const a = -Math.PI * (0.02 + 0.96 * i / 11), d = 260 + al() * 90, cx = Math.cos(a) * d, cz = Math.sin(a) * d, cy = 62 + al() * 60, n = 5 + Math.floor(al() * 4); for (let k = 0; k < n; k++) { const r = 8 + al() * 10 - Math.abs(k - n / 2) * 1.5, ox = (k - n / 2) * 10 + al() * 4, oy = al() * 4, oz = al() * 6, p = geo.attributes.position, q = geo.attributes.normal; for (let v = 0; v < p.count; v++) { P.push(cx + ox + p.getX(v) * r * 1.3, cy + Math.max(-3, oy + p.getY(v) * r * 0.8), cz + oz + p.getZ(v) * r); N.push(q.getX(v), q.getY(v), q.getZ(v)); } } }
    const gn = new T.BufferGeometry(); gn.setAttribute('position', new T.Float32BufferAttribute(P, 3)); gn.setAttribute('normal', new T.Float32BufferAttribute(N, 3));
    decor.nuages = new T.Mesh(gn, new T.MeshLambertMaterial({color: 0xffffff, emissive: 0xf5e6d2, emissiveIntensity: 0.5, fog: false})); decor.nuages.frustumCulled = false; scene.add(decor.nuages);
    /* ce qui fait de l'ombre, tout près */
    const y = (x, z) => relief(x, z) - 0.03, pres = [], loin = [], mis = (L, nom, x, z, r = 0, e = 1) => L.push(pose(nom, x, y(x, z), z, r, e));
    for (let k = 0; k < 13; k++) if (k !== 6) mis(pres, 'cloture', -18 + k * 3, -13.4 + 0.1 * Math.sin(k * 2), 0.02 * Math.sin(k * 3));
    for (let k = 0; k < 8; k++) mis(pres, 'cloture', -20.6, -11.8 + k * 3, Math.PI / 2 + 0.02 * Math.sin(k)); for (const z of [-11.5, 11.5, 14.4]) mis(pres, 'cloture', 20.8, z, Math.PI / 2);
    mis(pres, 'baraque', -17.2, 6.5, 0.12);
    for (const [n, x, z, r, e] of [['arbre', -25.5, -6, 1, 1.25], ['arbre2', -24, 3, 2, 1.2], ['arbre', -27, 13, 3, 1.35], ['arbre2', -13, -18, 1, 1.25], ['arbre', -6.5, -19.5, 4, 1.3], ['arbre', 9, -19, 2.4, 1.35], ['arbre2', 15.5, -17.5, 0.5, 1.2], ['arbre', 25, -15.5, 5, 1.3], ['arbre2', 26, 14, 1.2, 1.2], ['arbre', 34, 15.5, 2.2, 1.35], ['arbre', 46, -15, 0.4, 1.3], ['arbre2', 56, 14.5, 3, 1.2], ['arbre', 68, -14.5, 1.7, 1.3], ['arbre2', 40, -13.5, 0, 1.1], ['arbre', 80, 15, 1, 1.4]]) mis(pres, n, x, z, r, e);
    for (const [x, z, r, e] of [[-23.5, -10, 0, 1.1], [-22.8, 8.5, 2, 1], [-2, -17, 1, 1.2], [4, -16.5, 3, 1], [19, -16, 2, 1.1], [24, -11, 0.4, 1], [30, 12, 1, 1], [50, 12.2, 2, 1.2], [62, -12.5, 1, 1.1], [74, 12.5, 0, 1]]) mis(pres, 'buisson', x, z, r, e);
    decor.pres = fusion(pres); scene.add(decor.pres);
    /* le village et la forêt, au loin */
    const V = [['maison1', -34, -30, 0.3], ['maison2', -22, -33, 0.1], ['maison1', -9, -32, -0.1], ['maison2', 3, -35, 0], ['maison1', 15, -32, -0.15], ['maison2', 28, -34, -0.3], ['maison1', 41, -31, -0.35], ['maison2', -46, -20, 0.9], ['maison1', 58, -30, -0.4], ['maison2', 110, -14, -1.5], ['maison1', 108, 2, -1.6], ['maison2', 112, 17, -1.7]];
    for (const [n, x, z, r] of V) mis(loin, n, x, z, r, 1.25);
    const b = hasard(9); let m = 0, es = 0; while (m < 74 && es++ < 900) { const a = b() * TAU, d = 38 + b() * 95, x = Math.cos(a) * d + 15, z = Math.sin(a) * d; if (z > 24 || pelouse(x, z) < 0.9 || (Math.abs(z) < 13 && x > 0 && x < 100) || V.some(q => Math.hypot(q[1] - x, q[2] - z) < 9)) continue; mis(loin, b() < 0.5 ? 'arbre' : 'arbre2', x, z, b() * 6, 1.2 + b() * 0.8); m++; }
    decor.loin = fusion(loin); decor.loin.castShadow = false; decor.loin.receiveShadow = false; scene.add(decor.loin);
  }

  /* ================================================================ L'ÉCOLE ET SA COUR */
  const ecole = {}, SOL = 0.3;          // SOL : le dessus de la dalle
  function construireEcole() {
    const g = new T.Group(); scene.add(g); ecole.groupe = g; const met = (nom, o) => { ecole[nom] = o; o.visible = false; g.add(o); return o; };
    met('dalle', pose('dalle', 0, SOL, 0)); met('perron', pose('perron', 0, 0, 3.75)); met('mursBas', pose('murs_bas', 0, SOL, 0)); met('coffrage', pose('coffrage', 0, -0.02, 0));
    met('murAv', pose('mur_avant', 0, SOL, 3.35)); met('murAr', pose('mur_arriere', 0, SOL, -3.35, Math.PI)); met('murG', pose('mur_cote', -5.85, SOL, 0, -Math.PI / 2)); met('murD', pose('mur_cote', 5.85, SOL, 0, Math.PI / 2));
    const f = []; for (const x of [-4.25, -2.2, 2.2, 4.25]) f.push(pose('fenetre', x, SOL, 3.35)); for (const x of [-3.85, 0, 3.85]) f.push(pose('fenetre_ar', x, SOL, -3.35, Math.PI)); f.push(pose('fenetre', -5.85, SOL, 0, -Math.PI / 2), pose('fenetre', 5.85, SOL, 0, Math.PI / 2), pose('porte', 0, SOL, 3.35)); met('fenetres', fusion(f));
    met('charpente', pose('charpente', 0, SOL + 3.2, 0)); const t = fusion([pose('toit', 0, 0, 0), pose('toit', 0, 0, 0, Math.PI)]); t.position.y = SOL + 3.2; met('toit', t);
    met('clocher', pose('clocher', 0, SOL + 3.2 + 2.55, 0)); met('enseigne', pose('enseigne', 0, 0, 0));
    /* le tracé : quatre piquets et leurs cordeaux */
    const p = [], K = [[-6, 4], [6, 4], [6, -4], [-6, -4]]; K.forEach(([x, z]) => p.push(pose('piquet', x, 0, z))); const tr = new T.Group(); tr.add(fusion(p)); K.forEach(([x, z], i) => { const [a, b] = K[(i + 1) % 4], c = corde(0.022, 0xffffff); c.entre(_v.set(x, 1.05, z), _w.set(a, 1.05, b)); tr.add(c.m); }); met('trace', tr);
    met('materiaux', fusion([pose('palette', -3.6, SOL, -1.4, 0.2), pose('palette', 3.9, SOL, -1.6, -0.15), pose('sacs', 0.6, SOL, -1.9, 0.4), pose('sacs', -1.6, SOL, 0.6, 1.2), pose('tonneau', 4.4, SOL + 0.42, 1.2, 0.5), pose('tonneau', 3.2, SOL + 0.42, 1.5, 0.3)]));
    met('chantier', fusion([pose('panneau', -11.5, 0, 9.5, 0.25), pose('cone', -8.8, 0, 9.3), pose('cone', 9.2, 0, 8.6), pose('cone', 10.4, 0, 8.3), pose('barriere', 12.6, 0, 9.2, 1.2), pose('barriere', 14.6, 0, 8.2, 1.0)]));
    met('courArbre', pose('arbre', -11.5, 0, 6.5, 2, 0.85)); met('courBanc', pose('banc', -8.6, 0, 8.6, -Math.PI / 2 + 0.3)); met('courToboggan', pose('toboggan', 10.2, 0, 4.4, 0.35)); met('courDrapeau', pose('drapeau', 4.6, 0, 6.2));
    const al = new T.Mesh(new T.BoxGeometry(2.6, 0.08, 9.5), new T.MeshStandardMaterial({color: 0xcfc9bc, roughness: 0.9})); al.position.set(0, 0.03, 9.9); al.receiveShadow = true; met('courAllee', al);
  }
  const RIEN = ['dalle', 'perron', 'mursBas', 'coffrage', 'murAv', 'murAr', 'murG', 'murD', 'fenetres', 'charpente', 'toit', 'clocher', 'enseigne', 'trace', 'materiaux', 'chantier', 'courArbre', 'courBanc', 'courToboggan', 'courDrapeau', 'courAllee'];
  const MURS = ['murAv', 'murAr', 'murG', 'murD'], COUR = ['courArbre', 'courBanc', 'courToboggan', 'courDrapeau', 'courAllee'];
  /* ce qui est déjà construit après n missions réussies */
  const PLAN = {
    4: [['brut', []], ['brut', ['chantier']], ['brut', ['chantier']], ['bosses', ['chantier']], ['plat', ['chantier']], ['plat', ['chantier', 'dalle']], ['plat', ['chantier', 'dalle', ...MURS]], ['plat', ['chantier', 'dalle', 'perron', ...MURS, 'fenetres']], ['plat', ['chantier', 'dalle', 'perron', ...MURS, 'fenetres', 'charpente', 'toit', 'clocher']], ['fini', ['dalle', 'perron', ...MURS, 'fenetres', 'toit', 'clocher', 'enseigne', ...COUR]]],
    7: [['brut', []], ['plat', ['chantier', 'trace']], ['plat', ['chantier', 'dalle']], ['plat', ['chantier', 'dalle', 'perron']], ['plat', ['chantier', 'dalle', 'perron', 'materiaux']], ['plat', ['chantier', 'dalle', 'perron', 'mursBas']], ['plat', ['chantier', 'dalle', 'perron', ...MURS, 'fenetres']], ['plat', ['chantier', 'dalle', 'perron', ...MURS, 'fenetres', 'charpente']], ['plat', ['chantier', 'dalle', 'perron', ...MURS, 'fenetres', 'charpente']], ['fini', ['dalle', 'perron', ...MURS, 'fenetres', 'toit', 'clocher', 'enseigne', ...COUR]]],
    9: Array.from({length: 10}, () => ['plat', ['dalle', 'perron', ...MURS, 'fenetres', 'toit', 'clocher', 'enseigne']])      // l'école est finie : l'atelier s'installe devant
  };
  function batir(age, n) { const [t, L] = PLAN[age][borne(n, 0, 9)]; for (const k of RIEN) ecole[k].visible = L.includes(k); sol.remettre(t); }

  /* ================================================================ POUSSIÈRE, MOTTES, CONFETTIS */
  function nappe(n, doux) {
    const g = new T.BufferGeometry(), pos = new Float32Array(n * 3).fill(-999), col = new Float32Array(n * 3), inf = new Float32Array(n * 2);
    g.setAttribute('position', new T.BufferAttribute(pos, 3)); g.setAttribute('color', new T.BufferAttribute(col, 3)); g.setAttribute('info', new T.BufferAttribute(inf, 2));
    const m = new T.ShaderMaterial({uniforms: {px: {value: 1}}, transparent: true, depthWrite: false,
      vertexShader: 'attribute vec2 info; attribute vec3 color; varying vec3 vC; varying float vA; uniform float px; void main(){ vC = color; vA = info.y; vec4 mv = modelViewMatrix * vec4(position, 1.); gl_PointSize = min(info.x * px / max(.1, -mv.z), 400.); gl_Position = projectionMatrix * mv; }',
      fragmentShader: doux ? 'varying vec3 vC; varying float vA; void main(){ vec2 p = gl_PointCoord - .5; float d = length(p); float a = smoothstep(.5, .05, d); a *= a * vA; if (a < .01) discard; vec3 c = vC * (1. - p.y * .35 - p.x * .2); gl_FragColor = vec4(c, a); }'
        : 'varying vec3 vC; varying float vA; void main(){ if (vA < .02) discard; vec2 p = abs(gl_PointCoord - .5); if (max(p.x, p.y * 1.6) > .42) discard; gl_FragColor = vec4(vC, min(1., vA * 3.)); }'});
    const pts = new T.Points(g, m); pts.frustumCulled = false; pts.renderOrder = 6; scene.add(pts); const P = []; for (let i = 0; i < n; i++) P.push({vie: 0}); let s = 0, vif = false;
    return {m, jet(x, y, z, couleur, nb, o = {}) {
      _c.set(couleur); vif = true;
      for (let k = 0; k < nb; k++) { const p = P[s]; s = (s + 1) % n; const a = Math.random() * TAU, f = (0.35 + Math.random() * 0.65) * (o.force ?? 1.4), R = o.rayon ?? 0.4; p.x = x + (Math.random() - 0.5) * R * 2; p.y = y + Math.random() * R * 0.6; p.z = z + (Math.random() - 0.5) * R * 2; p.vx = Math.cos(a) * f; p.vz = Math.sin(a) * f; p.vy = (o.monte ?? 0.5) * (0.4 + Math.random() * 0.8); p.g = o.poids ?? -0.05; p.f = o.frein ?? 1.6; p.vie = p.duree = (o.duree ?? 1.6) * (0.6 + Math.random() * 0.7); p.t0 = (o.taille ?? 0.7) * (0.6 + Math.random() * 0.7); p.gros = o.gros ?? 1.8; p.op = o.opacite ?? 0.5; const l = 0.9 + Math.random() * 0.2; p.r = _c.r * l; p.v = _c.g * l; p.b = _c.b * l; }
    }, maj(dt) {
      if (!vif) return; vif = false;
      for (let i = 0; i < n; i++) { const p = P[i]; if (p.vie > 0) { vif = true; p.vie -= dt; p.vy -= p.g * dt; const k = Math.max(0, 1 - p.f * dt); p.vx *= k; p.vz *= k; if (p.g < 1) p.vy *= k; p.x += p.vx * dt; p.y += p.vy * dt; p.z += p.vz * dt; const t = 1 - p.vie / p.duree; pos[i * 3] = p.x; pos[i * 3 + 1] = p.y; pos[i * 3 + 2] = p.z; col[i * 3] = p.r; col[i * 3 + 1] = p.v; col[i * 3 + 2] = p.b; inf[i * 2] = p.t0 * (1 + p.gros * t); inf[i * 2 + 1] = p.op * Math.min(1, t * 8) * Math.min(1, (1 - t) * 1.6); } else if (inf[i * 2 + 1] !== 0) { inf[i * 2 + 1] = 0; pos[i * 3 + 1] = -999; } }
      g.attributes.position.needsUpdate = g.attributes.color.needsUpdate = g.attributes.info.needsUpdate = true;
    }, vider() { P.forEach(p => { p.vie = 0; }); vif = true; }};
  }
  const poudre = nappe(260, true), papiers = nappe(260, false);
  const poussiere = (x, y, z, nb = 8, o) => poudre.jet(x, y, z, 0xd9b98c, calme ? Math.ceil(nb / 2) : nb, o);
  const CONF = [0xff5a4e, 0xffc42e, 0x3aa0ff, 0x52c46a, 0xff8ad0, 0xffffff];
  function confettis(x, y, z, nb = 60) { for (let k = 0; k < (calme ? nb / 3 : nb); k++) papiers.jet(x, y, z, CONF[k % 6], 1, {force: 4.5, monte: 7, poids: 5, duree: 2.6, taille: 0.26, gros: 0, rayon: 1, opacite: 1, frein: 0.8}); }
  /* les mottes de terre qui volent et retombent */
  const NM = 90, mottes = new T.InstancedMesh(new T.IcosahedronGeometry(1, 1), new T.MeshStandardMaterial({color: 0x9a6338, roughness: 1}), NM), LM = []; mottes.castShadow = true; mottes.frustumCulled = false; scene.add(mottes);
  { const p = mottes.geometry.attributes.position; for (let i = 0; i < p.count; i++) { const k = 0.8 + 0.35 * h2(Math.round(p.getX(i) * 99), Math.round(p.getY(i) * 99 + p.getZ(i) * 57)); p.setXYZ(i, p.getX(i) * k, p.getY(i) * k, p.getZ(i) * k); } mottes.geometry.computeVertexNormals(); }
  for (let i = 0; i < NM; i++) LM.push({vie: 0}); mottes.count = 0; let iM = 0;
  function jeterMottes(x, y, z, nb, o = {}) { for (let k = 0; k < nb; k++) { const p = LM[iM]; iM = (iM + 1) % NM; const a = Math.random() * TAU, f = Math.random() * (o.force ?? 1); p.x = x + (Math.random() - 0.5) * (o.rayon ?? 0.6); p.y = y + (Math.random() - 0.5) * 0.4; p.z = z + (Math.random() - 0.5) * (o.rayon ?? 0.6); p.vx = Math.cos(a) * f + (o.vx || 0); p.vz = Math.sin(a) * f + (o.vz || 0); p.vy = (o.monte ?? 0.5) * Math.random(); p.t = 0.05 + Math.random() * 0.13; p.vie = 1.8; p.fond = o.fond; } }
  function majMottes(dt) { let n = 0; for (const p of LM) { if (p.vie <= 0) continue; p.vie -= dt; p.vy -= 9.8 * dt; p.x += p.vx * dt; p.y += p.vy * dt; p.z += p.vz * dt; const s = p.fond ?? sol.hauteur(p.x, p.z); if (p.y < s + p.t * 0.4) { p.y = s + p.t * 0.4; p.vy *= -0.2; p.vx *= 0.5; p.vz *= 0.5; } const t = p.t * Math.min(1, p.vie * 3); _m.compose(_v.set(p.x, p.y, p.z), _q.setFromEuler(_e.set(p.x * 3, p.z * 3, p.y * 2)), _s.setScalar(t)); mottes.setMatrixAt(n++, _m); } if (n || mottes.count) { mottes.count = n; mottes.instanceMatrix.needsUpdate = true; } }

  /* ---- câbles, repères lumineux, fantômes ---- */
  const geoCorde = new T.CylinderGeometry(1, 1, 1, 7, 1); geoCorde.translate(0, 0.5, 0); const HAUT = new T.Vector3(0, 1, 0);
  function corde(r = 0.03, couleur = 0x33383f) { const m = new T.Mesh(geoCorde, new T.MeshStandardMaterial({color: couleur, roughness: 0.7})); m.castShadow = true; return {m, entre(a, b) { _s.subVectors(b, a); const l = _s.length(); m.position.copy(a); if (l > 1e-4) m.quaternion.setFromUnitVectors(HAUT, _s.multiplyScalar(1 / l)); m.scale.set(r, Math.max(l, 0.001), r); }}; }
  const mLueur = new T.MeshBasicMaterial({color: 0xffd428, transparent: true, opacity: 0.85, depthWrite: false, side: T.DoubleSide, toneMapped: false, fog: false});
  const anneaux = [];
  for (let i = 0; i < 6; i++) { const g = new T.Group(), a = new T.Mesh(new T.RingGeometry(0.82, 1, 40), mLueur), b = new T.Mesh(new T.CircleGeometry(0.82, 32), new T.MeshBasicMaterial({color: 0xffd428, transparent: true, opacity: 0.22, depthWrite: false, toneMapped: false})); a.rotation.x = b.rotation.x = -Math.PI / 2; g.add(a, b); g.visible = false; g.renderOrder = 4; scene.add(g); anneaux.push(g); }
  /* la grosse flèche jaune qui saute au-dessus de ce qu'il faut viser */
  const fleche = new T.Group(); { const m = new T.MeshStandardMaterial({color: 0xffc81e, emissive: 0xff9d00, emissiveIntensity: 0.45, roughness: 0.4}), a = new T.Mesh(new T.ConeGeometry(0.62, 0.95, 26), m), b = new T.Mesh(new T.CylinderGeometry(0.25, 0.25, 0.9, 20), m); a.rotation.x = Math.PI; a.position.y = 0.48; b.position.y = 1.35; a.castShadow = b.castShadow = true; fleche.add(a, b); fleche.visible = false; scene.add(fleche); }
  let pFleche = null, eFleche = 1;
  /* liste de {x, z, r, y} : ronds de lumière au sol ; fl : {x, y, z, e} : la flèche */
  function montrer(liste, fl) { anneaux.forEach((a, i) => { const q = liste && liste[i]; a.visible = !!q; if (q) { a.position.set(q.x, (q.y ?? sol.hauteur(q.x, q.z)) + 0.07, q.z); a.userData.r = q.r || 1; } }); pFleche = fl || null; fleche.visible = !!fl; if (fl) { eFleche = fl.e || 1; fleche.position.set(fl.x, fl.y, fl.z); fleche.scale.setScalar(eFleche); } }
  const mFantome = new T.MeshBasicMaterial({color: 0x3fd0ff, transparent: true, opacity: 0.32, depthWrite: false, toneMapped: false});
  function fantome(o) { const c = o.clone(true); c.traverse(x => { if (x.isMesh) { x.material = mFantome; x.castShadow = x.receiveShadow = false; x.renderOrder = 5; } }); c.visible = true; return c; }

  /* ================================================================ LA CAMÉRA */
  /* cadre : {x, y, z : le point regardé ; l, h : largeur et hauteur à faire tenir dans la partie libre de l'écran ; az, el en degrés} */
  const cam = {but: {x: 0, y: 1, z: 0, l: 26, h: 14, az: 0, el: 20}, vu: null, vitesse: 2.6, marges: {h: 0, b: 0, g: 0, d: 0}, secousse: 0};
  function distance(c) {
    const m = cam.marges, lw = Math.max(0.3, (largeur - m.g - m.d) / largeur), lh = Math.max(0.3, (haut - m.h - m.b) / haut), t = Math.tan(camera.fov * Math.PI / 360);
    return Math.max(c.h / 2 / (t * lh), c.l / 2 / (t * camera.aspect * lw));
  }
  function cadrer(c, net = false) { Object.assign(cam.but, c); if (net || !cam.vu || calme) cam.vu = null; reposCam = 0; }
  let reposCam = 0;
  function majCam(dt) {
    const b = cam.but, v = cam.vu || (cam.vu = Object.assign({}, b, {d: distance(b)})), k = amorti(cam.vitesse, dt), d = distance(b); let e = 0;
    for (const n of ['x', 'y', 'z', 'el']) { e += Math.abs(b[n] - v[n]); v[n] = mel(v[n], b[n], k); } let da = ((b.az - v.az + 540) % 360) - 180; e += Math.abs(da); v.az += da * k; e += Math.abs(d - v.d); v.d = mel(v.d, d, k);
    reposCam = e < 0.05 ? reposCam + dt : 0;
    const a = v.az * Math.PI / 180, l = v.el * Math.PI / 180; let sx = 0, sy = 0; if (cam.secousse > 0) { cam.secousse = Math.max(0, cam.secousse - dt * 1.6); if (!calme) { sx = Math.sin(temps * 61) * cam.secousse * 0.12; sy = Math.cos(temps * 53) * cam.secousse * 0.12; } }
    camera.position.set(v.x + v.d * Math.sin(a) * Math.cos(l) + sx, Math.max(v.y + v.d * Math.sin(l) + sy, 0.4), v.z + v.d * Math.cos(a) * Math.cos(l)); camera.lookAt(v.x, v.y, v.z);
    const m = cam.marges; camera.setViewOffset(largeur, haut, Math.round((m.d - m.g) / 2), Math.round((m.b - m.h) / 2), largeur, haut);
    placerSoleil(v, Math.min(46, Math.max(9, v.d * 0.42)));
    camera.near = Math.max(0.3, v.d * 0.05); camera.updateProjectionMatrix(); camera.updateMatrixWorld();
  }

  /* ================================================================ RENDU ET QUALITÉ */
  function taille() {
    largeur = toile.clientWidth || innerWidth; haut = toile.clientHeight || innerHeight; ajuste(rendu, largeur, haut, ratio); camera.aspect = largeur / haut; camera.updateProjectionMatrix();
    const px = haut * ratio / (2 * Math.tan(camera.fov * Math.PI / 360)); poudre.m.uniforms.px.value = papiers.m.uniforms.px.value = px; reposCam = 0;
  }
  const suivis = new Set();         // les objets qui s'animent tout seuls (engins, personnages) : maj(dt)
  function maj(dt) {
    temps += dt; if (!calme) uVent.value = temps; for (const o of suivis) o.maj(dt); sol.maj(); poudre.maj(dt); papiers.maj(dt); majMottes(dt);
    const k = 1 + (calme ? 0 : 0.09 * Math.sin(temps * 5)); for (const a of anneaux) if (a.visible) a.scale.setScalar(a.userData.r * k); if (pFleche) { fleche.position.y = pFleche.y + (calme ? 0.2 : 0.35 * Math.abs(Math.sin(temps * 3.4))) * eFleche; fleche.rotation.y = calme ? 0 : temps * 1.4; } mFantome.opacity = 0.32 + (calme ? 0 : 0.12 * Math.sin(temps * 4));
    if (!calme) { decor.nuages.rotation.y = Math.sin(temps * 0.004) * 0.2; }
    majCam(dt);
  }
  let nImg = 0; const compte = {images: 0};
  function rendre() { if (rendu.shadowMap.enabled && (niveau < 2 || (nImg & 1) === 0)) rendu.shadowMap.needsUpdate = true; nImg++; compte.images++; rendu.render(scene, camera); }
  /* si l'appareil peine, on allège par paliers : moins de points, ombres plus petites, moins d'herbe, puis plus d'ombres */
  let t0 = 0, nb = 0, ips = 60, lent = 0;
  function mesure(pause) {
    if (pause) { t0 = 0; return; } nb++; const n = performance.now(); if (!t0) { t0 = n; nb = 0; return; } if (n - t0 < 1400) return;
    ips = nb * 1000 / (n - t0); t0 = n; nb = 0; if (opt.adapte === false) return; if (ips < 32) { if (++lent >= 2 || ips < 20) { lent = 0; alleger(); } } else lent = 0;
  }
  function alleger() {
    if (niveau >= 4) return; niveau++;
    if (niveau === 1) ratio = Math.max(0.75, ratio * 0.75);
    else if (niveau === 2) { soleil.shadow.mapSize.set(1024, 1024); if (soleil.shadow.map) { soleil.shadow.map.dispose(); soleil.shadow.map = null; } herbe.count = Math.floor(herbeTotal * 0.5); }
    else if (niveau === 3) { rendu.shadowMap.enabled = false; soleil.castShadow = false; ratio = Math.max(0.7, ratio * 0.85); mottes.castShadow = false; }
    else { ratio = Math.max(0.5, ratio * 0.75); herbe.count = Math.floor(herbeTotal * 0.2); }
    taille();
  }

  /* ---- toucher : où tombe le doigt ? ---- */
  const rayon = new T.Raycaster(), _n = new T.Vector2(), plan = new T.Plane();
  function viser(x, y) { _n.set(x / largeur * 2 - 1, 1 - y / haut * 2); rayon.setFromCamera(_n, camera); return rayon.ray; }
  const surSol = (x, y, h = 0) => { const p = new T.Vector3(); plan.set(HAUT, -h); return viser(x, y).intersectPlane(plan, p) ? p : null; };
  const surPlan = (x, y, normale, point) => { const p = new T.Vector3(); plan.setFromNormalAndCoplanarPoint(normale, point); return viser(x, y).intersectPlane(plan, p) ? p : null; };
  function ecran(p) { _v.copy(p).project(camera); return {x: (_v.x + 1) / 2 * largeur, y: (1 - _v.y) / 2 * haut, devant: _v.z < 1}; }
  /* le rectangle à l'écran d'un objet */
  const boite = new T.Box3();
  function cadreEcran(o) { boite.setFromObject(o); const r = {x0: 1e9, y0: 1e9, x1: -1e9, y1: -1e9}; for (let i = 0; i < 8; i++) { const q = ecran(_w.set(i & 1 ? boite.max.x : boite.min.x, i & 2 ? boite.max.y : boite.min.y, i & 4 ? boite.max.z : boite.min.z)); r.x0 = Math.min(r.x0, q.x); r.x1 = Math.max(r.x1, q.x); r.y0 = Math.min(r.y0, q.y); r.y1 = Math.max(r.y1, q.y); } return r; }

  /* ---- petits portraits des modèles, pour les boutons et les cartes ---- */
  function portraits(liste) {
    const sc = new T.Scene(), res = {}; sc.environment = reflets; sc.environmentIntensity = 0.6; sc.background = new T.Color(0xa9d8ee); sc.add(new T.HemisphereLight(0xe6f2ff, 0xd8a868, 1)); const l = new T.DirectionalLight(0xffe2b4, 3); l.position.set(-3, 6, 5); sc.add(l);
    const s = new T.Mesh(new T.CircleGeometry(60, 40), new T.MeshStandardMaterial({color: 0xd9a565, roughness: 1})); s.rotation.x = -Math.PI / 2; sc.add(s);
    const cm = new T.PerspectiveCamera(26, 4 / 3, 0.1, 300), ctr = new T.Vector3(), tl = new T.Vector3(), om = rendu.shadowMap.enabled; rendu.shadowMap.enabled = false;
    for (const [nom, o, vue = [0.8, 0.42, 1], zoom = 1, dy = 0] of liste) { sc.add(o); o.updateMatrixWorld(true); boite.setFromObject(o); boite.getCenter(ctr); const r = boite.getSize(tl).length() / 2; ctr.y += dy * r; cm.position.copy(ctr).add(tl.set(...vue).normalize().multiplyScalar(r * 4 / zoom)); cm.position.y = Math.max(cm.position.y, 0.3); cm.lookAt(ctr); res[nom] = petiteImage(rendu, 320, 240, () => rendu.render(sc, cm)); sc.remove(o); }
    rendu.shadowMap.enabled = om; return res;
  }

  const POIDS = {entree: {ecole: 113, engins: 116, objets: 217}, suite: {engins: 285, objets: 106}};
  /* les modèles d'une partie (modeles/*.PARTIE.glb.gz, faits par outils-jeux/partager-glb.js) ; poids : en ko, pour la barre */
  async function modeles(partie, poids, progres) {
    const L = Object.keys(poids), f = {}, tot = L.reduce((a, n) => a + poids[n], 0), ch = new T.GLTFLoader();
    const G = await Promise.all(L.map(async n => (await ch.parseAsync(await cherche('modeles/' + n + '.' + partie + '.glb.gz', k => { f[n] = k; progres(L.reduce((a, q) => a + (f[q] || 0) * poids[q], 0) / tot); }), '')).scene));
    for (const g of G) { g.traverse(o => { if (o.userData.name) o.name = o.userData.name; }); preparer(g); for (const o of g.children.slice()) gab[o.name] = o; }
  }
  /* l'école, sa cour et ce que montre l'accueil ; les autres engins et outils viennent après, avec chargerSuite */
  async function charger(progres) {
    const arrive = modeles('entree', POIDS.entree, k => progres(k * 0.85)); arrive.catch(() => {}); construireSol(); await arrive;
    progres(0.9); construireDecor(); construireEcole(); taille(); progres(1);
  }
  const chargerSuite = progres => modeles('suite', POIDS.suite, progres);
  if (opt.qualite === 'mini') { ratio = 0.5; niveau = 4; rendu.shadowMap.enabled = false; soleil.castShadow = false; }
  return {
    T, scene, camera, rendu, mat, gab, sol, ecole, decor, cam, suivis, copie, piece, pose, fusion, corde, batir, couper, poussiere, poudre, confettis, jeterMottes, montrer, fantome, mFantome, cadrer, charger, chargerSuite, taille, maj, rendre, mesure, surSol, surPlan, ecran, cadreEcran, portraits, relief,
    finaliser() { if (opt.qualite === 'mini') herbe.count = 200; }, videEffets() { poudre.vider(); papiers.vider(); LM.forEach(p => { p.vie = 0; }); },
    get ips() { return ips; }, get niveau() { return niveau; }, get ratio() { return ratio; }, get temps() { return temps; }, get repos() { return reposCam; }, get info() { return rendu.info.render; }, get images() { return compte.images; }, get l() { return largeur; }, get h() { return haut; }, SOL
  };
}
