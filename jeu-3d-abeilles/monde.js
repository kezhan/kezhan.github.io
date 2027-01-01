/* La ruche en 3D : le monde (three.js).
 *
 * Deux lieux. Le pré, vu à hauteur d'abeille : la ruche sous son pommier, des massifs de fleurs grandes comme
 * des arbres, un jardin à semer, une mare, d'autres petites bêtes. Et l'intérieur de la ruche : un rayon de
 * cire aux alvéoles hexagonales, où marchent les ouvrières, la reine et les faux bourdons.
 *
 * Les modèles viennent de modeles/ruche.glb (fabriqué par outils/modeles.py dans Blender) : couleurs par
 * sommet, pas de texture ; ce fichier les anime (ailes, corolles) et dessine le reste (terrain, herbe, ciel,
 * rayon). Les règles du jeu sont dans jeu.js.
 */
import * as T from '../jeu-3d-globe/moteur/three.min.js';
import { cherche } from './chargeur.js';

const TAU = Math.PI * 2;
const mel = (a, b, t) => a + (b - a) * t;
const borne = (v, a, b) => Math.max(a, Math.min(b, v));
const lisse = (a, b, x) => { const t = borne((x - a) / (b - a), 0, 1); return t * t * (3 - 2 * t); };
const amorti = (k, dt) => 1 - Math.exp(-k * dt);

function hasard(graine) {   // toujours le même pré d'une visite à l'autre
  let a = graine >>> 0;
  return () => { a |= 0; a = a + 0x6D2B79F5 | 0; let t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; };
}

/* ---- le relief du pré ------------------------------------------------------------------ */
export const JARDIN = {x0: -7, x1: 7, z0: 10.2, z1: 14.6};
export const RUCHE = {x: 0, z: -6, ech: 1.3};
export const LIMITES = {x0: -27, x1: 27, z0: -3, z1: 23};
const MARE = {x: -23, z: 7, r: 4.6};
function dansJardin(x, z, marge = 0) { return x > JARDIN.x0 - marge && x < JARDIN.x1 + marge && z > JARDIN.z0 - marge && z < JARDIN.z1 + marge; }
export function hauteur(x, z) {
  const r = Math.hypot(x, z);
  let h = 0.55 * Math.sin(x * 0.11 + 1) * Math.cos(z * 0.09) + 0.3 * Math.sin(x * 0.23 + z * 0.17);
  h *= lisse(7, 18, Math.hypot(x - RUCHE.x, z - RUCHE.z)) * (1 - lisse(3, 0, Math.max(Math.abs(x) - 7, Math.abs(z - 12.4) - 2.2, 0)));
  const a = Math.atan2(z, x);
  h += Math.pow(lisse(40, 95, r), 1.3) * (15 + 7 * Math.sin(a * 3 + 1) + 3.5 * Math.sin(a * 7 + 2));
  h -= 0.7 * lisse(MARE.r + 1.5, MARE.r - 1.5, Math.hypot(x - MARE.x, z - MARE.z));
  return h;
}

function textureDisque(dessin, taille = 128) {
  const c = document.createElement('canvas'); c.width = c.height = taille;
  dessin(c.getContext('2d'), taille);
  const t = new T.CanvasTexture(c); t.colorSpace = T.SRGBColorSpace; return t;
}
const texLueur = () => textureDisque((g, n) => {
  const d = g.createRadialGradient(n / 2, n / 2, 0, n / 2, n / 2, n / 2);
  d.addColorStop(0, 'rgba(255,255,255,1)'); d.addColorStop(0.3, 'rgba(255,255,255,.6)'); d.addColorStop(1, 'rgba(255,255,255,0)');
  g.fillStyle = d; g.fillRect(0, 0, n, n);
});
const texAnneau = () => textureDisque((g, n) => {
  g.lineWidth = n * 0.07; g.strokeStyle = 'rgba(255,255,255,.95)'; g.shadowColor = '#fff'; g.shadowBlur = n * 0.08;
  g.beginPath(); g.arc(n / 2, n / 2, n * 0.36, 0, TAU); g.stroke();
});
const texOmbre = () => textureDisque((g, n) => {
  const d = g.createRadialGradient(n / 2, n / 2, 0, n / 2, n / 2, n / 2);
  d.addColorStop(0, 'rgba(0,0,0,.5)'); d.addColorStop(0.6, 'rgba(0,0,0,.25)'); d.addColorStop(1, 'rgba(0,0,0,0)');
  g.fillStyle = d; g.fillRect(0, 0, n, n);
});

export function webglPossible() {
  try { const c = document.createElement('canvas'); return !!(window.WebGLRenderingContext && (c.getContext('webgl2') || c.getContext('webgl'))); }
  catch (e) { return false; }
}

export function creerMonde(toile, opt = {}) {
  const calme = !!opt.calme;
  const rendu = new T.WebGLRenderer({canvas: toile, antialias: true, powerPreference: 'high-performance'});
  let ratio = Math.min(window.devicePixelRatio || 1, 1.5), niveau = 0;
  rendu.setPixelRatio(ratio);
  rendu.shadowMap.enabled = true; rendu.shadowMap.type = T.PCFShadowMap;
  const camera = new T.PerspectiveCamera(40, 1, 0.3, 420);
  const _v = new T.Vector3(), _v2 = new T.Vector3(), _c = new T.Color(), _m = new T.Matrix4(), _q = new T.Quaternion(), _s = new T.Vector3(), _e = new T.Euler();
  let temps = 0, lieu = 'pre', largeur = 1, haut = 1;
  const sur = {arrive: null};

  /* ---- matières partagées ---- */
  const mats = {
    peau: new T.MeshStandardMaterial({vertexColors: true, side: T.DoubleSide, roughness: 0.78}),
    luisant: new T.MeshStandardMaterial({vertexColors: true, side: T.DoubleSide, roughness: 0.22}),
    bois: new T.MeshStandardMaterial({vertexColors: true, roughness: 0.9}),
    lueur: new T.MeshBasicMaterial({vertexColors: true}),
    aile: new T.MeshStandardMaterial({vertexColors: true, side: T.DoubleSide, transparent: true, opacity: 0.62, roughness: 0.2, depthWrite: false, emissive: 0x8fb4d0, emissiveIntensity: 0.35}),
    aileron: new T.MeshStandardMaterial({vertexColors: true, side: T.DoubleSide, roughness: 0.7}),
    eau: new T.MeshStandardMaterial({color: 0x54c0ee, transparent: true, opacity: 0.78, roughness: 0.08, metalness: 0.1}),
    nymphe: new T.MeshStandardMaterial({color: 0xf6ecd4, roughness: 0.6}),
    nympheOeil: new T.MeshStandardMaterial({color: 0xb98a7a, roughness: 0.3})
  };
  /* les pétales laissent passer la lumière : sans cela, ceux qui tournent le dos au soleil paraissent noirs */
  mats.petale = new T.MeshStandardMaterial({vertexColors: true, side: T.DoubleSide, roughness: 0.8});
  mats.petale.onBeforeCompile = sh => { sh.fragmentShader = sh.fragmentShader.replace('#include <emissivemap_fragment>', '#include <emissivemap_fragment>\n totalEmissiveRadiance += vColor.rgb * 0.24;'); };
  const gab = {};
  function habiller(o, ombre = true) {
    o.traverse(m => {
      if (!m.isMesh) return;
      const nom = m.material && m.material.name;
      m.material = mats[nom] || mats.peau;
      m.castShadow = ombre && nom !== 'aile' && nom !== 'eau' && nom !== 'lueur';
      m.receiveShadow = nom === 'bois';
    });
    return o;
  }
  function copie(nom, ombre = true) { return habiller(gab[nom].clone(true), ombre); }
  function piece(o, debut) { let r = null; o.traverse(x => { if (!r && x !== o && x.name.indexOf(debut) === 0) r = x; }); return r; }

  /* ---- les étincelles : pollen, nectar, bravo (une seule nappe de points par lieu) ---- */
  function nappe(scene, n) {
    const g = new T.BufferGeometry();
    const pos = new Float32Array(n * 3), col = new Float32Array(n * 3), inf = new Float32Array(n * 2);
    g.setAttribute('position', new T.BufferAttribute(pos, 3)); g.setAttribute('color', new T.BufferAttribute(col, 3)); g.setAttribute('info', new T.BufferAttribute(inf, 2));
    const mat = new T.ShaderMaterial({
      uniforms: {px: {value: 1}}, transparent: true, depthWrite: false,
      vertexShader: 'attribute vec2 info; attribute vec3 color; varying vec3 vC; varying float vA; uniform float px; void main(){ vC = color; vA = info.y; vec4 mv = modelViewMatrix * vec4(position, 1.0); gl_PointSize = info.x * px / max(0.1, -mv.z); gl_Position = projectionMatrix * mv; }',
      fragmentShader: 'varying vec3 vC; varying float vA; void main(){ float d = length(gl_PointCoord - 0.5); float a = smoothstep(0.5, 0.28, d) * vA; if (a < 0.01) discard; gl_FragColor = vec4(vC, a); }'
    });
    const pts = new T.Points(g, mat); pts.frustumCulled = false; pts.renderOrder = 6; scene.add(pts);
    const P = [];
    for (let i = 0; i < n; i++) P.push({vie: 0, duree: 1, x: 0, y: -999, z: 0, vx: 0, vy: 0, vz: 0, g: 0, taille: 1, r: 1, v: 1, b: 1});
    let suivant = 0;
    return {
      mat,
      jet(x, y, z, couleur, nb, o = {}) {
        _c.set(couleur);
        for (let k = 0; k < nb; k++) {
          const p = P[suivant]; suivant = (suivant + 1) % n;
          const a = Math.random() * TAU, e = o.etale === undefined ? 1 : o.etale, f = (0.4 + Math.random() * 0.6) * (o.force === undefined ? 2 : o.force);
          p.x = x + (Math.random() - 0.5) * (o.rayon || 0.3); p.y = y + (Math.random() - 0.5) * (o.rayon || 0.3); p.z = z + (Math.random() - 0.5) * (o.rayon || 0.3);
          p.vx = Math.cos(a) * f * e; p.vz = Math.sin(a) * f * e * (o.plat ? 0 : 1); p.vy = (o.plat ? Math.sin(a) * e * f : (0.6 + Math.random()) * f) + (o.monte || 0);
          p.g = o.poids === undefined ? 3 : o.poids; p.duree = p.vie = (o.duree || 1.1) * (0.6 + Math.random() * 0.6); p.taille = (o.taille || 0.22) * (0.6 + Math.random() * 0.7);
          const cl = 0.85 + Math.random() * 0.3; p.r = _c.r * cl; p.v = _c.g * cl; p.b = _c.b * cl;
        }
      },
      maj(dt) {
        for (let i = 0; i < n; i++) {
          const p = P[i];
          if (p.vie > 0) {
            p.vie -= dt; p.vy -= p.g * dt; p.x += p.vx * dt; p.y += p.vy * dt; p.z += p.vz * dt; p.vx *= 1 - dt; p.vz *= 1 - dt;
            pos[i * 3] = p.x; pos[i * 3 + 1] = p.y; pos[i * 3 + 2] = p.z; col[i * 3] = p.r; col[i * 3 + 1] = p.v; col[i * 3 + 2] = p.b;
            inf[i * 2] = p.taille; inf[i * 2 + 1] = Math.min(1, p.vie / p.duree * 2.2);
          } else if (inf[i * 2 + 1] !== 0) { inf[i * 2 + 1] = 0; pos[i * 3 + 1] = -999; }
        }
        g.attributes.position.needsUpdate = true; g.attributes.color.needsUpdate = true; g.attributes.info.needsUpdate = true;
      }
    };
  }
  /* des ronds de lumière pour montrer où aller (l'aide) */
  const texA = texAnneau(), texL = texLueur();
  function signaux(scene, n) {
    const liste = [];
    for (let i = 0; i < n; i++) {
      const s = new T.Sprite(new T.SpriteMaterial({map: texA, color: 0xffe14a, transparent: true, depthTest: false, depthWrite: false}));
      s.visible = false; s.renderOrder = 9; scene.add(s); liste.push(s);
    }
    return liste;
  }

  /* ================================================================================================
   *  LE PRÉ
   * ================================================================================================ */
  const pre = new T.Scene();
  pre.fog = new T.Fog(0xcfeaf7, 70, 230);
  const cielPre = new T.HemisphereLight(0xdff2ff, 0x86b04a, 1.9); pre.add(cielPre);
  const soleil = new T.DirectionalLight(0xfff1cf, 3.0);
  soleil.castShadow = true; soleil.shadow.mapSize.set(2048, 2048); soleil.shadow.bias = -0.0005; soleil.shadow.normalBias = 0.06; soleil.shadow.radius = 4;
  { const c = soleil.shadow.camera; c.left = -30; c.right = 30; c.top = 30; c.bottom = -30; c.near = 1; c.far = 120; }
  pre.add(soleil, soleil.target);
  const DIR_SOLEIL = new T.Vector3(-0.5, 1, 0.42).normalize();

  const fleurs = [], betes = [], trous = [], pnj = [], nuages = [], cibles = [];
  const etincellesPre = nappe(pre, 420), signauxPre = signaux(pre, 10);
  let herbe = null, herbeTotal = 0;
  const uVent = {value: 0};
  const abeille = {pos: new T.Vector3(0, 2.6, 3), vit: new T.Vector3(), cap: Math.PI / 2, roulis: 0, tangage: 0, but: null, mode: 'vol', action: 0, actionDuree: 0, apres: null,
    groupe: new T.Group(), pivot: new T.Group(), ailes: [], pelotes: [], langue: null, suite: null, pollen: 0, touches: {x: 0, y: 0}, vitesseMax: 10, ombre: null, fleur: null};
  const cam = {foyer: new T.Vector3(0, 0, 3), zoom: 0, zoomVoulu: 0, secousse: 0};

  function construirePre() {
    const alea = hasard(20261223);
    /* le ciel : un grand dôme en dégradé */
    const dome = new T.Mesh(new T.SphereGeometry(380, 24, 14), new T.ShaderMaterial({
      side: T.BackSide, depthWrite: false, fog: false,
      vertexShader: 'varying vec3 vP; void main(){ vP = position; gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.0); }',
      fragmentShader: 'varying vec3 vP; void main(){ float h = normalize(vP).y; vec3 bas = vec3(0.86, 0.95, 1.0), haut = vec3(0.16, 0.5, 0.93); vec3 c = mix(bas, haut, pow(clamp(h * 1.25 + 0.03, 0.0, 1.0), 0.6)); gl_FragColor = vec4(c, 1.0); }'}));
    dome.renderOrder = -10; pre.add(dome);
    /* les nuages */
    const matNuage = new T.MeshLambertMaterial({color: 0xffffff, emissive: 0xdfeefa, emissiveIntensity: 0.75, fog: false});
    const geoB = new T.IcosahedronGeometry(1, 2);
    for (let i = 0; i < 11; i++) {
      const g = new T.Group(), n = 4 + Math.floor(alea() * 4);
      for (let k = 0; k < n; k++) { const b = new T.Mesh(geoB, matNuage); const r = 5 + alea() * 6; b.scale.set(r * 1.5, r * 0.8, r); b.position.set((k - n / 2) * 7 + alea() * 3, alea() * 3, alea() * 5); g.add(b); }
      const a = -Math.PI * (0.05 + 0.9 * (i / 10)) + (alea() - 0.5) * 0.2, d = 170 + alea() * 90;
      g.position.set(Math.cos(a) * d, 48 + alea() * 45, Math.sin(a) * d); g.userData.v = 0.6 + alea();
      pre.add(g); nuages.push(g);
    }
    /* le sol : collines douces, chemin de terre devant la ruche, jardin à semer */
    const N = 120, geo = new T.PlaneGeometry(420, 420, N, N); geo.rotateX(-Math.PI / 2);
    const p = geo.attributes.position, col = new Float32Array(p.count * 3);
    const vert1 = new T.Color(0x6fc546), vert2 = new T.Color(0x4aa73a), vert3 = new T.Color(0xa8dc5a), terre = new T.Color(0x8d5b34), sable = new T.Color(0xd8c58c), loin = new T.Color(0x5fae6a);
    for (let i = 0; i < p.count; i++) {
      // la grille est plus serrée au milieu, là où l'on joue
      let x = p.getX(i), z = p.getZ(i);
      x = Math.sign(x) * Math.pow(Math.abs(x) / 210, 1.7) * 210; z = Math.sign(z) * Math.pow(Math.abs(z) / 210, 1.7) * 210;
      const h = hauteur(x, z); p.setXYZ(i, x, h, z);
      const b = 0.5 + 0.5 * Math.sin(x * 0.31 + Math.sin(z * 0.27) * 2) * Math.sin(z * 0.23 + 1.3);
      _c.copy(vert1).lerp(vert2, b).lerp(vert3, lisse(0.5, 1.2, h) * 0.6);
      _c.lerp(loin, lisse(45, 110, Math.hypot(x, z)) * 0.8);
      const chemin = lisse(1.6, 0.5, Math.abs(x - 0.6 * Math.sin(z * 0.4))) * lisse(-4.6, -3, z) * lisse(9.5, 7.5, z);
      _c.lerp(sable, chemin * 0.85);
      _c.lerp(sable, lisse(3.4, 2.2, Math.hypot(x - RUCHE.x, (z - RUCHE.z) * 1.1)) * 0.8);
      _c.lerp(terre, lisse(0.5, -0.5, Math.max(JARDIN.x0 - x, x - JARDIN.x1, JARDIN.z0 - z, z - JARDIN.z1)));
      _c.lerp(sable, lisse(MARE.r + 1.6, MARE.r + 0.2, Math.hypot(x - MARE.x, z - MARE.z)) * 0.8);
      col[i * 3] = _c.r; col[i * 3 + 1] = _c.g; col[i * 3 + 2] = _c.b;
    }
    geo.setAttribute('color', new T.BufferAttribute(col, 3)); geo.computeVertexNormals();
    const sol = new T.Mesh(geo, new T.MeshStandardMaterial({vertexColors: true, roughness: 0.95})); sol.receiveShadow = true; pre.add(sol);
    /* la mare */
    const eau = new T.Mesh(new T.CircleGeometry(MARE.r + 0.4, 40), mats.eau); eau.rotation.x = -Math.PI / 2; eau.position.set(MARE.x, -0.32, MARE.z); eau.receiveShadow = true; pre.add(eau);

    /* l'herbe : des milliers de touffes qui ondulent au vent (une seule pièce, copiée par la carte graphique) */
    const brins = [], coulB = [], idx = [];
    for (let b = 0; b < 5; b++) {
      const a = b * TAU / 5 + 0.4, pen = 0.25 + 0.2 * (b % 3), l = 0.065, hb = 0.52 + 0.2 * (b % 2), base = brins.length / 3;
      for (let k = 0; k <= 2; k++) {
        const t = k / 2, w = l * (1 - t * 0.85), d = pen * t * t * hb;
        const cx = Math.cos(a) * (0.12 + d), cz = Math.sin(a) * (0.12 + d), sx = -Math.sin(a) * w, sz = Math.cos(a) * w;
        brins.push(cx - sx, t * hb, cz - sz, cx + sx, t * hb, cz + sz);
        const c = mel(0.55, 1.12, t); coulB.push(c, c, c, c, c, c);
      }
      for (let k = 0; k < 2; k++) { const i = base + k * 2; idx.push(i, i + 1, i + 2, i + 1, i + 3, i + 2); }
    }
    const geoH = new T.BufferGeometry();
    geoH.setAttribute('position', new T.Float32BufferAttribute(brins, 3)); geoH.setAttribute('color', new T.Float32BufferAttribute(coulB, 3)); geoH.setIndex(idx);
    geoH.computeVertexNormals();
    { const nn = geoH.attributes.normal; for (let i = 0; i < nn.count; i++) nn.setXYZ(i, 0, 1, 0); }   // éclairée comme le sol : pas de brins noirs
    const matH = new T.MeshLambertMaterial({vertexColors: true, side: T.DoubleSide});
    matH.onBeforeCompile = sh => {
      sh.uniforms.uVent = uVent;
      sh.vertexShader = sh.vertexShader.replace('#include <common>', '#include <common>\nuniform float uVent;')
        .replace('#include <begin_vertex>', `#include <begin_vertex>
          { float ph = instanceMatrix[3].x * 0.35 + instanceMatrix[3].z * 0.27;
            float k = transformed.y * transformed.y;
            transformed.x += (sin(uVent * 1.7 + ph) * 0.16 + sin(uVent * 3.1 + ph * 2.3) * 0.05) * k;
            transformed.z += cos(uVent * 1.3 + ph * 1.4) * 0.1 * k; }`);
    };
    herbeTotal = 6000;
    herbe = new T.InstancedMesh(geoH, matH, herbeTotal); herbe.receiveShadow = true; herbe.frustumCulled = false;
    const teintes = [new T.Color(0x63b83e), new T.Color(0x4f9f36), new T.Color(0x86cc4c), new T.Color(0x9bd658)];
    let posees = 0, essais = 0;
    while (posees < herbeTotal && essais < 60000) {
      essais++;
      // d'abord près du milieu (ce sont celles qu'on garde quand il faut alléger), puis plus loin
      const prem = posees < herbeTotal * 0.45, r = prem ? Math.sqrt(alea()) * 30 : 20 + Math.sqrt(alea()) * 52, a = alea() * TAU;
      const x = Math.cos(a) * r, z = Math.sin(a) * r * (prem ? 0.8 : 1) + (prem ? 8 : 0);
      if (dansJardin(x, z, 0.5) || Math.hypot(x - RUCHE.x, z - RUCHE.z) < 3.6 || Math.hypot(x - MARE.x, z - MARE.z) < MARE.r + 0.8) continue;
      if (Math.abs(x - 0.6 * Math.sin(z * 0.4)) < 1.2 && z > -4 && z < 8.5 && alea() < 0.85) continue;
      const e = 0.8 + alea() * 0.9;
      _m.compose(_v.set(x, hauteur(x, z) - 0.03, z), _q.setFromEuler(_e.set(0, alea() * TAU, 0)), _s.set(e, e * (0.7 + alea() * 0.8), e));
      herbe.setMatrixAt(posees, _m); herbe.setColorAt(posees, _c.copy(teintes[Math.floor(alea() * 4)]).multiplyScalar(0.9 + alea() * 0.25));
      posees++;
    }
    herbe.count = herbeTotal = posees; pre.add(herbe);

    /* la ruche, sous son pommier */
    const ruche = copie('ruche'); ruche.scale.setScalar(RUCHE.ech); ruche.position.set(RUCHE.x, hauteur(RUCHE.x, RUCHE.z), RUCHE.z); pre.add(ruche);
    ruche.updateMatrixWorld(true);
    monde.entree = piece(ruche, 'entree').getWorldPosition(new T.Vector3());
    cibles.push({type: 'ruche', pos: new T.Vector3(RUCHE.x, 3.6, RUCHE.z), rayon: 3.9, ref: ruche, atterrir: monde.entree.clone().add(new T.Vector3(0, 0.55, 0.3))});
    const arbres = [[8.5, -15, 1.25, 0.3, true], [-13, -17, 1.1, 2.1, false], [-34, -8, 1.3, 1, false], [35, -10, 1.35, 4, true], [-38, 16, 1.2, 5, false], [39, 14, 1.15, 3, false],
      [22, -24, 1.4, 0.7, false], [-26, -27, 1.5, 2.9, true], [0, -34, 1.6, 1.4, false], [52, -30, 1.7, 0.2, false], [-55, -22, 1.7, 3.3, false]];
    for (const [x, z, e, r, pommes] of arbres) {
      const a = copie('pommier'); a.scale.setScalar(e); a.rotation.y = r; a.position.set(x, hauteur(x, z) - 0.1, z);
      piece(a, 'pommes').visible = pommes; piece(a, 'fleurs').visible = !pommes; pre.add(a);
    }
    const semis = (nom, liste, ech = 1) => { for (const [x, z, e = 1, r = 0] of liste) { const o = copie(nom); o.scale.setScalar(e * ech); o.rotation.y = r; o.position.set(x, hauteur(x, z), z); pre.add(o); } };
    semis('buisson', [[-19, -11, 1.5, 0.4], [18, -12, 1.4, 2], [-30, 2, 1.6, 1], [31, 4, 1.5, 3], [-31, 21, 1.3, 2], [30, 24, 1.5, 5], [12, -20, 1.6, 1], [-6, -22, 1.4, 4], [44, -4, 2, 1], [-46, 8, 2, 2]]);
    semis('rocher', [[6.2, 7.6, 1.5, 0.5], [-27, 4.5, 1.3, 2], [-20.5, 10.6, 1, 4], [-18.8, 4.2, 0.8, 1], [24, 19, 1.2, 3], [-12, -9, 1.1, 2.2], [15, -6, 0.9, 5]]);
    semis('champignon', [[-4.6, 19.6, 1.7, 0], [-6, 20.6, 1.1, 2], [26.5, 10.5, 1.5, 1], [-17, -4, 1.3, 3], [17.5, -3, 1.2, 0]]);
    semis('barriere', [[-10.5, -11, 1.25, 0], [-14.6, -11, 1.25, 0], [-18.7, -11, 1.25, 0], [10.5, -11, 1.25, 0], [14.6, -11, 1.25, 0], [18.7, -11, 1.25, 0], [22.8, -11, 1.25, 0], [-22.8, -11, 1.25, 0]]);
    semis('coupelle', [[9.4, 12.6, 1.15, 0]]);

    /* les massifs de fleurs : chaque espèce a son coin */
    const massifs = [['pissenlit', 10.5, 4.2, 4.6, 7], ['lavande', -11, 3.4, 4.6, 7], ['coquelicot', -15.5, 15.5, 4.8, 7], ['bleuet', 15, 16.5, 4.8, 7],
      ['marguerite', 21.5, 5.5, 4.2, 6], ['marguerite', -12.5, 21, 3, 3], ['pissenlit', -22, 16.5, 3, 3], ['lavande', 23.5, 13.5, 2.5, 2], ['bleuet', -19.5, -1.5, 3, 3], ['coquelicot', 12.5, 21.2, 2.6, 2]];
    for (const [esp, cx, cz, r, n] of massifs) {
      let mis = 0, t = 0;
      while (mis < n && t++ < 400) {
        const a = alea() * TAU, d = Math.sqrt(alea()) * r, x = cx + Math.cos(a) * d, z = cz + Math.sin(a) * d * 0.85;
        if (dansJardin(x, z, 1.6) || fleurs.some(f => Math.hypot(f.pos.x - x, f.pos.z - z) < 2.7) || Math.hypot(x - 6.2, z - 7.6) < 2.6) continue;
        ajouterFleur(esp, x, z, 1.35 + alea() * 0.4, alea() * TAU); mis++;
      }
    }
    /* le jardin : six petits trous dans la terre, où l'on peut semer */
    const geoTrou = new T.CircleGeometry(0.55, 20), matTrou = new T.MeshStandardMaterial({color: 0x4a2c14, roughness: 1});
    const geoBord = new T.TorusGeometry(0.62, 0.16, 8, 20), matBord = new T.MeshStandardMaterial({color: 0x9a6a40, roughness: 1});
    for (let i = 0; i < 6; i++) {
      const x = -5.5 + i * 2.2, z = 12.4 + (i % 2 ? 0.55 : -0.55), y = hauteur(x, z);
      const g = new T.Group(); g.position.set(x, y, z);
      const t = new T.Mesh(geoTrou, matTrou); t.rotation.x = -Math.PI / 2; t.position.y = 0.04; t.receiveShadow = true;
      const b = new T.Mesh(geoBord, matBord); b.rotation.x = -Math.PI / 2; b.receiveShadow = true; b.castShadow = true; g.add(t, b); pre.add(g);
      const trou = {i, pos: new T.Vector3(x, y, z), groupe: g, plante: null, pousse: null, age: 0};
      trous.push(trou);
      cibles.push({type: 'trou', pos: new T.Vector3(x, y + 0.4, z), rayon: 1.15, ref: trou, atterrir: new T.Vector3(x, y + 2.1, z + 0.5)});
    }
    for (let i = 0; i < 30; i++) {     // des mottes de terre
      const x = mel(JARDIN.x0 + 0.4, JARDIN.x1 - 0.4, alea()), z = mel(JARDIN.z0 + 0.3, JARDIN.z1 - 0.3, alea());
      const m = new T.Mesh(geoB, matBord); const e = 0.1 + alea() * 0.16; m.scale.set(e * 1.4, e * 0.6, e); m.position.set(x, hauteur(x, z) + 0.02, z); m.receiveShadow = true; pre.add(m);
    }

    /* les autres petites bêtes */
    ajouterBete('papillon', -3.5, 2.9, 7.2, 2.2, {vole: true, rayon: 3.2});
    ajouterBete('coccinelle', 6.1, 1.42, 7.75, 1.7, {marche: 0.5});
    ajouterBete('libellule', -18.6, 2.4, 8.2, 2.1, {vole: true, plane: true, rayon: 2.4});
    ajouterBete('araignee', 19.5, 2.5, 10.2, 1.5, {toile: true});
    ajouterBete('escargot', -1.6, 0.02, 19.9, 1.9, {rampe: true});
    /* quelques roseaux au bord de la mare */
    const matR = new T.MeshStandardMaterial({color: 0x5f9a3a, roughness: 0.9}), matQ = new T.MeshStandardMaterial({color: 0x6a4020, roughness: 0.9});
    for (let i = 0; i < 12; i++) {
      const a = 2.2 + alea() * 3.4, x = MARE.x + Math.cos(a) * (MARE.r - 0.3 + alea()), z = MARE.z + Math.sin(a) * (MARE.r - 0.3 + alea()), hh = 2.6 + alea() * 1.6;
      const t = new T.Mesh(new T.CylinderGeometry(0.035, 0.05, hh, 5), matR); t.position.set(x, hh / 2 - 0.4, z); t.rotation.z = (alea() - 0.5) * 0.2; t.castShadow = true; pre.add(t);
      if (i % 2 === 0) { const q = new T.Mesh(new T.CapsuleGeometry(0.11, 0.55, 3, 8), matQ); q.position.set(x + t.rotation.z * -hh * 0.42, hh - 0.75, z); q.castShadow = true; pre.add(q); }
    }

    /* notre abeille */
    const m = copie('abeille'); m.scale.setScalar(1.9);
    abeille.pivot.add(m); abeille.groupe.add(abeille.pivot); abeille.pivot.rotation.order = 'YZX';
    abeille.ailes = [piece(m, 'aile_g'), piece(m, 'aile_d')]; abeille.pelotes = [piece(m, 'pelote_g'), piece(m, 'pelote_d')]; abeille.langue = piece(m, 'langue');
    abeille.pelotes.forEach(q => { q.visible = false; }); abeille.langue.visible = false;
    pre.add(abeille.groupe);
    abeille.ombre = new T.Mesh(new T.PlaneGeometry(2.6, 2.6), new T.MeshBasicMaterial({map: texOmbre(), transparent: true, depthWrite: false, opacity: 0.55}));
    abeille.ombre.rotation.x = -Math.PI / 2; abeille.ombre.renderOrder = 2; pre.add(abeille.ombre);
    /* d'autres butineuses vont et viennent entre la ruche et les fleurs */
    for (let i = 0; i < 6; i++) {
      const o = copie('abeille'); o.scale.setScalar(1.25);
      const g = new T.Group(); g.add(o); pre.add(g);
      piece(o, 'pelote_g').visible = piece(o, 'pelote_d').visible = false; piece(o, 'langue').visible = false;
      pnj.push({g, ailes: [piece(o, 'aile_g'), piece(o, 'aile_d')], pos: monde.entree.clone().add(new T.Vector3((i - 2.5) * 0.3, 0.35, 0.1)), but: new T.Vector3(), pause: i * 1.3, vers: 'fleur', ph: i * 1.7, cap: 0, fleur: null});
    }
    /* du pollen et des graines qui flottent dans la lumière */
    const nP = 160, gp = new T.BufferGeometry(), pp = new Float32Array(nP * 3);
    for (let i = 0; i < nP; i++) { pp[i * 3] = (alea() - 0.5) * 70; pp[i * 3 + 1] = 0.6 + alea() * 7; pp[i * 3 + 2] = -12 + alea() * 44; }
    gp.setAttribute('position', new T.BufferAttribute(pp, 3));
    const flot = new T.Points(gp, new T.PointsMaterial({map: texL, color: 0xfffbe0, size: 0.22, transparent: true, opacity: 0.8, depthWrite: false}));
    flot.frustumCulled = false; pre.add(flot); monde.flot = flot;
  }

  function ajouterFleur(espece, x, z, ech, tourne, jeune = false) {
    const o = copie(espece), y = hauteur(x, z);
    o.scale.setScalar(ech); o.rotation.y = tourne; o.position.set(x, y, z); pre.add(o);
    const corolle = piece(o, 'corolle'); corolle.scale.setScalar(1.35); corolle.traverse(m => { if (m.isMesh && m.material === mats.peau) m.material = mats.petale; });
    o.updateMatrixWorld(true);
    const coeur = piece(o, 'coeur').getWorldPosition(new T.Vector3());
    const f = {espece, pos: new T.Vector3(x, y, z), coeur, objet: o, corolle, ech, ph: x * 0.7 + z * 0.4, butinee: 0, pollinisee: false, graine: null, saut: 0, pousse: jeune ? 0.001 : 1, cible: null};
    f.cible = {type: 'fleur', pos: coeur.clone(), rayon: 1.25, ref: f, atterrir: coeur.clone().add(new T.Vector3(0, 0.3 * ech + (espece === 'lavande' ? 0.25 : 0.12), 0))};
    fleurs.push(f); cibles.push(f.cible);
    return f;
  }
  function ajouterBete(id, x, y, z, ech, o) {
    const g = new T.Group(), m = copie(id); m.scale.setScalar(ech); g.add(m);
    g.position.set(x, hauteur(x, z) + y, z); pre.add(g);
    const b = Object.assign({id, groupe: g, modele: m, pos: g.position, origine: g.position.clone(), ailes: [piece(m, 'aile_g'), piece(m, 'aile_d')], ph: x, attend: 0, cap: 0, joie: 0}, o);
    if (o.toile) {      // l'araignée attend au milieu de sa toile, tendue entre deux grandes herbes
      const pts = [], R = 2.3;
      for (let k = 0; k < 12; k++) { const a = k * TAU / 12; pts.push(0, 0, 0, Math.cos(a) * R, Math.sin(a) * R, 0); }
      for (let t = 1; t <= 7; t++) for (let k = 0; k < 12; k++) { const a = k * TAU / 12, a2 = (k + 1) * TAU / 12, r = R * t / 7.4; pts.push(Math.cos(a) * r, Math.sin(a) * r, 0, Math.cos(a2) * r, Math.sin(a2) * r, 0); }
      const gl = new T.BufferGeometry(); gl.setAttribute('position', new T.Float32BufferAttribute(pts, 3));
      const toile_ = new T.LineSegments(gl, new T.LineBasicMaterial({color: 0xffffff, transparent: true, opacity: 0.75})); toile_.position.z = -0.25; g.add(toile_);
      const matT = new T.MeshStandardMaterial({color: 0x5f9a3a, roughness: 0.9});
      for (const s of [-1, 1]) { const t = new T.Mesh(new T.CylinderGeometry(0.05, 0.09, 6, 6), matT); t.position.set(s * 2.35, 0.2, -0.25); t.rotation.z = -s * 0.06; t.castShadow = true; g.add(t); }
      m.rotation.set(Math.PI / 2, 0, 0); m.rotation.order = 'ZXY'; m.rotation.z = -Math.PI / 2;     // à plat sur la toile, le dos vers nous, la tête en bas
    }
    betes.push(b);
    b.cible = {type: 'bete', pos: g.position, rayon: 1.7, ref: b, atterrir: new T.Vector3()};
    cibles.push(b.cible);
    return b;
  }

  /* ---- gestes : où a-t-on touché ? ---- */
  const rayon = new T.Raycaster(), ptr = new T.Vector2();
  function viser(px, py) {
    ptr.set(px / largeur * 2 - 1, -(py / haut) * 2 + 1); rayon.setFromCamera(ptr, camera);
    const o = rayon.ray.origin, d = rayon.ray.direction;
    if (lieu === 'ruche') return viserRuche(o, d);
    let mieux = null, tm = Infinity;
    for (const c of cibles) {
      if (c.inactif) continue;
      _v.copy(c.pos).sub(o); const t = _v.dot(d); if (t < 0) continue;
      const ecart = _v.addScaledVector(d, -t).length(), r = c.rayon * (opt.large ? 1.3 : 1);
      if (ecart < r && t - (r - ecart) * 3 < tm) { tm = t - (r - ecart) * 3; mieux = c; }
    }
    if (mieux) return mieux;
    let t = d.y < -0.01 ? -o.y / d.y : 60;
    for (let k = 0; k < 4; k++) { _v.copy(o).addScaledVector(d, t); const h = hauteur(_v.x, _v.z); if (d.y < -0.01) t += (h - _v.y) / d.y; }
    _v.copy(o).addScaledVector(d, Math.min(t, 90));
    return {type: 'sol', pos: new T.Vector3(borne(_v.x, LIMITES.x0, LIMITES.x1), 0, borne(_v.z, LIMITES.z0, LIMITES.z1))};
  }

  /* ---- l'abeille vole ---- */
  function volerVers(x, z) {
    if (abeille.mode === 'pose' && abeille.action > 0) { abeille.suite = {x, z}; return; }      // elle finit d'abord ce qu'elle fait
    if (abeille.mode === 'pose') decoller();
    x = borne(x, LIMITES.x0, LIMITES.x1); z = borne(z, LIMITES.z0, LIMITES.z1);
    abeille.but = {pos: new T.Vector3(x, hauteur(x, z) + 2.7, z), cible: null};
  }
  function allerSur(cible) {
    if (abeille.mode === 'pose') { if (abeille.fleur === cible.ref) return; if (abeille.action > 0) { abeille.suite = {cible}; return; } decoller(); }
    abeille.but = {pos: cible.atterrir, cible};
    if (cible.type === 'bete') cible.ref.attend = 6;
  }
  function decoller() { abeille.suite = null; abeille.mode = 'vol'; abeille.fleur = null; abeille.langue.visible = false; cam.zoomVoulu = 0; abeille.action = 0; abeille.apres = null; }
  function arreter() { abeille.suite = null; abeille.but = null; abeille.touches.x = abeille.touches.y = 0; }
  function placer(x, z) {
    decoller(); abeille.pos.set(x, hauteur(x, z) + 2.7, z); abeille.vit.set(0, 0, 0); abeille.but = null; abeille.cap = Math.PI / 2;
    cam.foyer.set(borne(x, -22, 22), 0, borne(z, -2, 21)); cam.zoom = 0;
  }
  /* l'abeille posée fait quelque chose pendant `duree` secondes (butiner, déposer), puis prévient */
  function agir(duree, apres, o = {}) {
    abeille.action = abeille.actionDuree = calme ? Math.min(duree, 0.9) : duree; abeille.apres = apres;
    abeille.langue.visible = !!o.langue; cam.zoomVoulu = o.pres ? 1 : 0;
  }
  function chargerPollen(q) { abeille.pollen = q; abeille.pelotes.forEach(p => { p.visible = q > 0.02; p.scale.setScalar(0.45 + 0.75 * Math.min(1, q)); }); }

  function majAbeille(dt) {
    const a = abeille;
    if (a.mode === 'vol') {
      let bx = null, by = 0, bz = 0;
      if (a.touches.x || a.touches.y) { a.but = null; bx = a.pos.x + a.touches.x * 6; bz = a.pos.z - a.touches.y * 6; bx = borne(bx, LIMITES.x0, LIMITES.x1); bz = borne(bz, LIMITES.z0, LIMITES.z1); by = hauteur(bx, bz) + 2.7; }
      else if (a.but) {
        const c = a.but.cible;
        if (c && c.type === 'bete') {   // une bête bouge : on se place à côté d'elle, vers nous
          c.ref.attend = 2; c.atterrir.copy(c.ref.pos).add(_v.set(-1.9, 0.9, 1.4));
        }
        bx = a.but.pos.x; by = a.but.pos.y; bz = a.but.pos.z;
      }
      if (bx !== null) {
        _v.set(bx - a.pos.x, 0, bz - a.pos.z); const d = _v.length();
        const haute = hauteur(a.pos.x, a.pos.z) + 2.7;
        const yv = a.but && a.but.cible ? mel(by, Math.max(by + 1.2, haute), lisse(1.5, 6, d)) : by;
        const v = Math.min(a.vitesseMax, d * 2.6 + 0.6);
        if (d > 0.001) _v.multiplyScalar(v / d);
        _v.y = borne((yv - a.pos.y) * 3, -6, 6);
        a.vit.lerp(_v, amorti(5, dt));
        if (a.but && d < 0.22 && Math.abs(by - a.pos.y) < 0.25) {
          const c = a.but.cible; a.but = null; a.vit.set(0, 0, 0);
          if (c) {
            if (c.type === 'fleur' || c.type === 'ruche') { a.mode = 'pose'; a.pos.copy(c.atterrir); a.fleur = c.ref; }
            if (sur.arrive) sur.arrive(c);
          }
        }
      } else a.vit.multiplyScalar(1 - amorti(4, dt));
      a.pos.addScaledVector(a.vit, dt);
      const bas = hauteur(a.pos.x, a.pos.z) + 0.7; if (a.pos.y < bas) a.pos.y = bas;
      const vh = Math.hypot(a.vit.x, a.vit.z);
      if (vh > 0.6) {
        const cap = Math.atan2(-a.vit.z, a.vit.x); let dc = cap - a.cap; dc = Math.atan2(Math.sin(dc), Math.cos(dc));
        a.cap += dc * amorti(7, dt); a.roulis = mel(a.roulis, borne(-dc * 1.4, -0.6, 0.6), amorti(6, dt));
      } else a.roulis = mel(a.roulis, 0, amorti(4, dt));
      a.tangage = mel(a.tangage, -vh * 0.035 + borne(a.vit.y * 0.05, -0.25, 0.25), amorti(5, dt));
    } else {
      a.roulis = mel(a.roulis, 0, amorti(6, dt));
      a.tangage = mel(a.tangage, a.action > 0 && a.langue.visible ? -0.42 : -0.05, amorti(5, dt));
      if (a.action > 0) {
        a.action -= dt;
        if (a.langue.visible) a.langue.scale.y = 0.8 + 0.35 * Math.sin(temps * 14);
        if (a.action <= 0) {
          const f = a.apres, s = a.suite; a.apres = null; a.suite = null; a.langue.visible = false; cam.zoomVoulu = 0; if (f) f();
          if (s) { if (s.cible) { if (!s.cible.inactif) allerSur(s.cible); } else volerVers(s.x, s.z); }      // là où le doigt a touché pendant qu'elle était occupée
        }
      }
    }
    const flotte = a.mode === 'vol' ? Math.sin(temps * 3.1) * 0.12 : 0;
    a.groupe.position.set(a.pos.x, a.pos.y + flotte, a.pos.z);
    a.pivot.rotation.set(a.roulis, a.cap, a.tangage);
    const bat = a.mode === 'vol' ? 0.25 + 0.85 * Math.sin(temps * (calme ? 30 : 62)) : 0.5 + 0.18 * Math.sin(temps * 9);
    a.ailes[0].rotation.x = bat; a.ailes[1].rotation.x = -bat;
    const sy = hauteur(a.pos.x, a.pos.z), hsol = a.pos.y - sy;
    a.ombre.position.set(a.pos.x + hsol * 0.35, sy + 0.06, a.pos.z - hsol * 0.3);
    a.ombre.material.opacity = niveau >= 3 ? 0.5 : 0.22; a.ombre.scale.setScalar(1 + hsol * 0.08);
  }

  function majPre(dt) {
    uVent.value = calme ? 0 : temps;
    majAbeille(dt);
    for (const n of nuages) { n.position.x += n.userData.v * dt * (calme ? 0 : 1); if (n.position.x > 300) n.position.x = -300; }
    /* les fleurs se balancent ; celles qu'on vient de toucher sursautent ; celles qu'on a semées poussent */
    for (const f of fleurs) {
      const loin = Math.abs(f.pos.x - cam.foyer.x) > 34;
      if (f.pousse < 1) { f.pousse = Math.min(1, f.pousse + dt / 1.6); const k = f.pousse, e = 1 - Math.pow(1 - k, 3); f.objet.scale.setScalar(f.ech * (0.08 + 0.92 * e) * (1 + 0.25 * Math.sin(k * Math.PI))); }
      else if (!loin) {
        const v = calme ? 0 : 1;
        f.objet.rotation.z = (Math.sin(temps * 1.3 + f.ph) * 0.045 + Math.sin(temps * 2.9 + f.ph * 2) * 0.015) * v;
        f.objet.rotation.x = Math.cos(temps * 1.1 + f.ph * 1.3) * 0.035 * v;
      }
      if (f.saut > 0) { f.saut = Math.max(0, f.saut - dt * 1.6); f.corolle.scale.setScalar(1.35 * (1 + 0.3 * Math.sin(f.saut * Math.PI * 3) * f.saut)); }
      if (f.butinee > 0) f.butinee = Math.max(0, f.butinee - dt);
      if (f.graine && f.graine.scale.x < 1) f.graine.scale.setScalar(Math.min(1, f.graine.scale.x + dt * 1.4));
    }
    for (const t of trous) if (t.pousse) { t.age += dt; const k = Math.min(1, t.age / 0.5); t.pousse.scale.setScalar(1.8 * k * (t.age > 0.9 ? Math.max(0, 1 - (t.age - 0.9) * 3) : 1)); if (t.age > 1.3) { pre.remove(t.pousse); t.pousse = null; } }
    /* les bêtes vivent leur vie */
    for (const b of betes) {
      const bouge = b.attend > 0 || calme ? 0 : 1; if (b.attend > 0) b.attend -= dt;
      b.ph += dt * bouge;
      if (b.joie > 0) b.joie = Math.max(0, b.joie - dt);
      const saut = Math.abs(Math.sin(b.joie * 9)) * b.joie * 0.5;
      if (b.vole) {
        const r = b.rayon, p = b.ph * (b.plane ? 0.5 : 0.7);
        const x = b.origine.x + Math.sin(p) * r, z = b.origine.z + Math.sin(p * 2) * r * 0.45, y = b.origine.y + (b.plane ? Math.sin(p * 3) * 0.15 : Math.sin(p * 2.3) * 0.5 + Math.abs(Math.sin(b.ph * 5)) * 0.25);
        const cap = Math.atan2(-(z - b.pos.z), x - b.pos.x);
        if (bouge && (Math.abs(x - b.pos.x) + Math.abs(z - b.pos.z)) > 1e-4) b.cap = cap;
        // un papillon ne se colle pas à l'abeille : il s'écarte doucement quand elle passe (sauf si elle vient le voir)
        const ex = x - abeille.pos.x, ez = z - abeille.pos.z, ed = Math.hypot(ex, ez) || 1, pousse = b.attend > 0 ? 0 : Math.max(0, 2.4 - ed);
        b.ecx = mel(b.ecx || 0, ex / ed * pousse, Math.min(1, dt * 3)); b.ecz = mel(b.ecz || 0, ez / ed * pousse, Math.min(1, dt * 3));
        b.pos.set(x + b.ecx, y + saut, z + b.ecz); b.modele.rotation.y = b.cap;
        const bat = b.plane ? 0.12 * Math.sin(temps * 55) : 0.15 + 0.95 * Math.sin(temps * (b.attend > 0 ? 5 : 11));
        b.ailes[0].rotation.x = bat; b.ailes[1].rotation.x = -bat;
      } else if (b.marche) {
        const p = b.ph * 0.5; b.pos.set(b.origine.x + Math.sin(p) * b.marche, b.origine.y + saut - 0.05 * Math.abs(Math.sin(p)), b.origine.z + Math.cos(p) * b.marche * 0.5);
        b.modele.rotation.y = -p + Math.PI; b.modele.rotation.z = Math.sin(temps * 9) * 0.03 * bouge;
      } else if (b.rampe) {
        b.pos.x = b.origine.x + Math.sin(b.ph * 0.05) * 3; b.pos.y = b.origine.y + saut; b.modele.rotation.y = Math.cos(b.ph * 0.05) > 0 ? 0 : Math.PI;
        b.modele.scale.x = b.modele.scale.z * (1 + 0.05 * Math.sin(temps * 2.2) * bouge);
      } else if (b.toile) { b.pos.y = b.origine.y + saut; b.modele.rotation.y = Math.sin(temps * 0.8) * 0.06; }
    }
    /* les autres butineuses */
    for (const n of pnj) {
      if (n.pause > 0) { n.pause -= dt; if (n.pause <= 0) {
        if (n.vers === 'fleur') { n.fleur = fleurs[Math.floor(Math.random() * fleurs.length)]; if (n.fleur.pousse < 1 || n.fleur === abeille.fleur) n.fleur = fleurs[0]; n.but.copy(n.fleur.coeur).y += 0.45; }
        else n.but.copy(monde.entree).add(_v.set((Math.random() - 0.5) * 1.6, 0.35, 0.1));
      } }
      else {
        _v.copy(n.but).sub(n.pos); const d = _v.length(), dh = Math.hypot(_v.x, _v.z);
        _v.y += lisse(2, 8, dh) * 2.5; _v.normalize();
        n.pos.addScaledVector(_v, Math.min(d, 7.5 * dt));
        if (dh > 0.3) n.cap = Math.atan2(-_v.z, _v.x);
        if (d < 0.15) { n.pause = n.vers === 'fleur' ? 2 + Math.random() * 2 : 1.5 + Math.random() * 3; n.vers = n.vers === 'fleur' ? 'ruche' : 'fleur'; }
      }
      n.g.position.copy(n.pos); n.g.position.y += n.pause > 0 ? 0 : Math.sin(temps * 3 + n.ph) * 0.1; n.g.rotation.y = n.cap;
      n.g.visible = !(n.pause > 0 && n.vers === 'fleur' && n.pos.distanceTo(monde.entree) < 2.5);      // rentrée dans la ruche
      const bat = n.pause > 0 ? 0.5 : 0.25 + 0.85 * Math.sin(temps * 58 + n.ph); n.ailes[0].rotation.x = bat; n.ailes[1].rotation.x = -bat;
    }
    if (!calme) { const fp = monde.flot.geometry.attributes.position; for (let i = 0; i < fp.count; i++) { let x = fp.getX(i) + dt * (0.5 + (i % 5) * 0.12); if (x > 35) x = -35; fp.setX(i, x); fp.setY(i, fp.getY(i) + Math.sin(temps * 0.7 + i) * dt * 0.12); } fp.needsUpdate = true; }
    etincellesPre.maj(dt);
    /* la caméra suit l'abeille, un peu en retrait et au-dessus ; elle s'approche quand l'abeille butine */
    const a = abeille;
    cam.zoom = mel(cam.zoom, cam.zoomVoulu, amorti(calme ? 20 : 2.6, dt));
    cam.foyer.x = mel(cam.foyer.x, borne(a.pos.x, -24, 24), amorti(3.2, dt)); cam.foyer.z = mel(cam.foyer.z, borne(a.pos.z, -4, 22), amorti(3.2, dt));
    cam.foyer.y = mel(cam.foyer.y, a.pos.y, amorti(2.5, dt));
    const etroit = camera.aspect < 1 ? Math.min(1.55, Math.pow(1.2 / camera.aspect, 0.55)) : camera.aspect < 1.3 ? 1.08 : 1;
    const z = cam.zoom, dy = mel(6.8 * etroit, 2.3, z), dz = mel(15 * etroit, 5.6, z);
    camera.position.set(mel(cam.foyer.x * 0.93, a.pos.x - 1.6, z), mel(Math.max(2.6, cam.foyer.y * 0.35 + 1.4), a.pos.y, z) + dy, mel(cam.foyer.z, a.pos.z, z) + dz);
    _v.set(mel(cam.foyer.x, a.pos.x, z), mel(Math.max(2.4, cam.foyer.y * 0.5 + 1.2), a.pos.y + 0.1, z), mel(cam.foyer.z - 2.5, a.pos.z, z));
    camera.lookAt(_v);
    /* le soleil et son ombre suivent l'endroit qu'on regarde */
    soleil.target.position.set(cam.foyer.x, 0, cam.foyer.z - 6); soleil.position.copy(soleil.target.position).addScaledVector(DIR_SOLEIL, 60);
  }

  /* ---- ce que le jeu peut demander au pré ---- */
  function fleurButinee(f, couleurPollen = 0xffd21a) {
    f.saut = 1; f.butinee = 45;
    etincellesPre.jet(f.coeur.x, f.coeur.y + 0.3, f.coeur.z, couleurPollen, calme ? 5 : 16, {force: 1.7, taille: 0.26, poids: 2.4});
  }
  function fleurPollinisee(f) {
    f.pollinisee = true; f.saut = 1;
    const g = new T.Mesh(new T.SphereGeometry(0.34, 12, 10), new T.MeshStandardMaterial({color: f.espece === 'coquelicot' ? 0x8fae4a : 0x9ac04a, roughness: 0.5, emissive: 0x3a5a10, emissiveIntensity: 0.4}));
    g.scale.setScalar(0.05); g.position.copy(f.coeur); g.position.y += 0.05; g.castShadow = true; pre.add(g); f.graine = g;
    etincellesPre.jet(f.coeur.x, f.coeur.y + 0.4, f.coeur.z, 0xffffff, calme ? 6 : 22, {force: 2.4, taille: 0.3, poids: 1.2, duree: 1.5});
  }
  function semer(trou, espece) {
    if (trou.plante) return null;
    const p = copie('pousse'); p.position.copy(trou.pos); p.scale.setScalar(0.01); pre.add(p); trou.pousse = p; trou.age = 0;
    const f = ajouterFleur(espece, trou.pos.x, trou.pos.z, 1.45, trou.i * 1.3, true); trou.plante = f; f.objet.scale.setScalar(0.01);
    etincellesPre.jet(trou.pos.x, trou.pos.y + 0.3, trou.pos.z, 0x8d5b34, calme ? 4 : 12, {force: 1.6, taille: 0.2});
    etincellesPre.jet(trou.pos.x, trou.pos.y + 1.2, trou.pos.z, 0xb6f07a, calme ? 4 : 12, {force: 1.2, taille: 0.24, poids: -0.6, duree: 1.6});
    // une butineuse vient voir la nouvelle fleur
    const n = pnj[trou.i % pnj.length]; n.vers = 'ruche'; n.pause = 0; n.fleur = f; n.but.copy(f.coeur).y += 0.45; n.g.visible = true;
    return f;
  }
  /* remettre le pré à neuf pour une mission : fleurs semées arrachées, nectar revenu, graines enlevées */
  function rafraichirPre() {
    for (const t of trous) if (t.plante) { const f = t.plante; pre.remove(f.objet); fleurs.splice(fleurs.indexOf(f), 1); cibles.splice(cibles.indexOf(f.cible), 1); t.plante = null; }
    for (const t of trous) if (t.pousse) { pre.remove(t.pousse); t.pousse = null; }
    for (const f of fleurs) { f.butinee = 0; f.pollinisee = false; if (f.graine) { pre.remove(f.graine); f.graine = null; } f.cible.inactif = false; }
    for (const b of betes) { b.cible.inactif = false; b.joie = 0; }
    chargerPollen(0);
  }

  /* ================================================================================================
   *  DANS LA RUCHE
   * ================================================================================================ */
  const dedans = new T.Scene();
  dedans.background = new T.Color(0x2a1606);
  dedans.add(new T.HemisphereLight(0xffe9bd, 0x6a3208, 1.5));
  const lampe = new T.DirectionalLight(0xffdfa6, 2.5); lampe.position.set(-9, 12, 16); lampe.castShadow = true;
  lampe.shadow.mapSize.set(2048, 2048); lampe.shadow.bias = -0.0006; lampe.shadow.normalBias = 0.04; lampe.shadow.radius = 5;
  { const c = lampe.shadow.camera; c.left = -22; c.right = 22; c.top = 16; c.bottom = -16; c.near = 1; c.far = 60; }
  dedans.add(lampe, lampe.target);
  const lueurMiel = new T.PointLight(0xffa020, 60, 40, 1.6); lueurMiel.position.set(6, -3, 7); dedans.add(lueurMiel);
  const R = 1, COLS = 25, RANGS = 15, PAS = Math.sqrt(3) * R, PROF = 0.95;
  const C0 = 12, R0 = 7;        // l'alvéole du milieu
  const cellules = [], habitants = [];
  const etincellesRuche = nappe(dedans, 260), signauxRuche = signaux(dedans, 8);
  const rucheCam = {x: 0, y: 0, w: 20, h: 12, cx: 0, cy: 0, d: 20, px: 0, py: 0};
  let rims = null, cotes = null, fleche = null, soleilRayon = null, danse = null, zoneLibre = null;
  const geo = {}, matR = {}, lots = {};
  const ZERO = new T.Matrix4().makeScale(0, 0, 0);
  const COUL_POLLEN = [0xf2a200, 0xffd23a, 0xe86a1a, 0xc9d43a, 0xb07ad0];

  function construireRuche() {
    const alea = hasard(77);
    /* le rayon : des centaines d'alvéoles de cire, toutes pareilles */
    const forme = new T.Shape(), trou = new T.Path();
    for (let k = 0; k < 6; k++) { const a = Math.PI / 2 + k * TAU / 6; forme[k ? 'lineTo' : 'moveTo'](Math.cos(a) * R * 1.004, Math.sin(a) * R * 1.004); trou[k ? 'lineTo' : 'moveTo'](Math.cos(-a + Math.PI) * R * 0.84, Math.sin(-a + Math.PI) * R * 0.84); }
    forme.closePath(); trou.closePath(); forme.holes.push(trou);
    const gRim = new T.ExtrudeGeometry(forme, {depth: PROF, bevelEnabled: true, bevelThickness: 0.05, bevelSize: 0.035, bevelSegments: 2, curveSegments: 1}); gRim.translate(0, 0, -PROF);
    rims = new T.InstancedMesh(gRim, new T.MeshStandardMaterial({color: 0xffffff, roughness: 0.5}), COLS * RANGS);
    rims.receiveShadow = true; rims.castShadow = true;
    let i = 0;
    const cire = new T.Color(0xf7b733), vieille = new T.Color(0xd98a1c);
    for (let r = 0; r < RANGS; r++) for (let c = 0; c < COLS; c++) {
      const x = (c - C0 + (r % 2 ? 0.5 : 0)) * PAS, y = (R0 - r) * 1.5 * R;
      _m.makeTranslation(x, y, 0); rims.setMatrixAt(i, _m); rims.setColorAt(i, _c.copy(cire).lerp(vieille, alea() * 0.55));
      cellules.push({c, r, x, y, etat: 'vide', groupe: null, niveau: 0, niveauVoulu: 0, anim: 0, objet: null, i: i++});
    }
    dedans.add(rims);
    const fond = new T.Mesh(new T.PlaneGeometry(COLS * PAS + 4, RANGS * 1.5 + 4), new T.MeshStandardMaterial({color: 0x9a5a12, roughness: 0.7})); fond.position.z = -PROF; fond.receiveShadow = true; dedans.add(fond);
    /* le cadre de bois qui porte le rayon */
    const bois = new T.MeshStandardMaterial({color: 0xc79a5e, roughness: 0.9});
    const L = COLS * PAS + 1, H = RANGS * 1.5 + 0.6;
    for (const [x, y, w, h] of [[0, H / 2 + 0.9, L + 4, 2.2], [0, -H / 2 - 0.5, L + 4, 1.4], [-L / 2 - 1, 0, 2, H + 3], [L / 2 + 1, 0, 2, H + 3]]) {
      const b = new T.Mesh(new T.BoxGeometry(w, h, 2.2), bois); b.position.set(x - PAS * 0.25, y + 0.2, -0.3); b.receiveShadow = true; b.castShadow = true; dedans.add(b);
    }
    /* les pièces qu'on met dans les alvéoles */
    geo.disque = new T.CylinderGeometry(R * 0.86, R * 0.86, 0.12, 6); geo.disque.rotateX(Math.PI / 2);      // une pointe en haut, comme l'alvéole
    geo.bouchon = new T.SphereGeometry(R * 0.93, 6, 5, 0, TAU, 0, Math.PI / 2); geo.bouchon.rotateX(Math.PI / 2); geo.bouchon.rotateZ(Math.PI / 6); geo.bouchon.scale(1, 1, 0.16);
    geo.boule = new T.IcosahedronGeometry(1, 2);
    geo.oeuf = new T.CapsuleGeometry(0.075, 0.42, 4, 10);
    matR.miel = new T.MeshStandardMaterial({color: 0xf79a08, roughness: 0.08, emissive: 0xc05a00, emissiveIntensity: 0.55});
    matR.nectar = new T.MeshStandardMaterial({color: 0xffe37a, roughness: 0.05, emissive: 0xa98a10, emissiveIntensity: 0.5, transparent: true, opacity: 0.8});
    matR.cire = new T.MeshStandardMaterial({color: 0xfbe6a2, roughness: 0.75});
    matR.couvain = new T.MeshStandardMaterial({color: 0xd9a55c, roughness: 0.85});
    matR.voile = new T.MeshStandardMaterial({color: 0xfbe6a2, roughness: 0.6, transparent: true, opacity: 0.32, depthWrite: false});
    matR.oeuf = new T.MeshStandardMaterial({color: 0xffffff, roughness: 0.35, emissive: 0x777777, emissiveIntensity: 0.4});
    matR.pollen = COUL_POLLEN.map(c => new T.MeshStandardMaterial({color: c, roughness: 0.9}));
    matR.fondSombre = new T.MeshStandardMaterial({color: 0x5a3008, roughness: 0.8});
    /* le décor du rayon (tout ce qu'on ne touche pas) est dessiné par lots : une seule commande de dessin par sorte de pièce */
    const N = COLS * RANGS, lot = (nom, g, m, n = N) => { const im = new T.InstancedMesh(g, m, n); im.count = 0; im.receiveShadow = true; im.frustumCulled = false; dedans.add(im); lots[nom] = im; return im; };
    lot('miel', geo.disque, matR.miel); lot('nectar', geo.disque, matR.nectar); lot('fond', geo.disque, matR.fondSombre);
    lot('cire', geo.bouchon, matR.cire); lot('couvain', geo.bouchon, matR.couvain); lot('oeuf', geo.oeuf, matR.oeuf).castShadow = true;
    matR.pollen.forEach((m, k) => lot('pollen' + k, geo.boule, m, N * 2));
    { const l = gab.larve.clone(true); l.rotation.x = Math.PI / 2; l.scale.setScalar(1.28); l.position.z = -PROF + 0.34; l.updateMatrixWorld(true);
      let me = null; l.traverse(o => { if (!me && o.isMesh) me = o; });
      lot('larve', me.geometry, mats[me.material.name] || mats.peau).castShadow = true; lots.larve.userData.base = me.matrixWorld.clone(); }
    /* les six côtés d'une alvéole, qu'on peut allumer un par un */
    cotes = new T.Group(); cotes.visible = false; cotes.userData.barres = [];
    // chaque côté est un petit trapèze : les six se rejoignent bien dans les coins
    const cote = new T.Shape(), t30 = Math.tan(Math.PI / 6); [[0.77, -1], [0.97, -1], [0.97, 1], [0.77, 1]].forEach(([r, s], i) => cote[i ? 'lineTo' : 'moveTo'](r - 0.87, s * (r * t30 - 0.018)));
    const geoCote = new T.ExtrudeGeometry(cote, {depth: 0.12, bevelEnabled: true, bevelThickness: 0.03, bevelSize: 0.012, bevelSegments: 2}); geoCote.translate(0, 0, -0.06);
    for (let k = 0; k < 6; k++) {
      const a = k * TAU / 6, b = new T.Mesh(geoCote, new T.MeshStandardMaterial({color: 0xffffff, emissive: 0xffffff, emissiveIntensity: 0.2, roughness: 0.4}));
      b.position.set(Math.cos(a) * R * 0.87, Math.sin(a) * R * 0.87, 0.06); b.rotation.z = a; cotes.add(b); cotes.userData.barres.push(b);
    }
    dedans.add(cotes);
    /* la flèche de la danse, et le petit soleil qui rappelle que « le haut, c'est le soleil » */
    const fl = new T.Shape(); fl.moveTo(-0.22, -2); fl.lineTo(0.22, -2); fl.lineTo(0.22, 1.2); fl.lineTo(0.7, 1.2); fl.lineTo(0, 2.3); fl.lineTo(-0.7, 1.2); fl.lineTo(-0.22, 1.2); fl.closePath();
    fleche = new T.Mesh(new T.ShapeGeometry(fl), new T.MeshBasicMaterial({color: 0xffffff, transparent: true, opacity: 0.85, depthTest: false})); fleche.position.z = 0.14; fleche.visible = false; fleche.renderOrder = 5; dedans.add(fleche);
    soleilRayon = new T.Group(); soleilRayon.visible = false;
    const sp = new T.Sprite(new T.SpriteMaterial({map: texL, color: 0xfff0a0, depthTest: false, transparent: true})); sp.scale.setScalar(3.4); sp.renderOrder = 7;
    const disque = new T.Mesh(new T.CircleGeometry(0.62, 24), new T.MeshBasicMaterial({color: 0xffd21a, depthTest: false})); disque.renderOrder = 8;
    soleilRayon.add(sp, disque);
    for (let k = 0; k < 8; k++) { const a = k * TAU / 8, t = new T.Mesh(new T.PlaneGeometry(0.14, 0.4), disque.material); t.position.set(Math.cos(a) * 0.95, Math.sin(a) * 0.95, 0); t.rotation.z = a + Math.PI / 2; t.renderOrder = 8; soleilRayon.add(t); }
    soleilRayon.position.z = 0.6; dedans.add(soleilRayon);
    /* de la poussière dorée dans la lumière */
    const nP = 90, gp = new T.BufferGeometry(), pp = new Float32Array(nP * 3);
    for (let k = 0; k < nP; k++) { pp[k * 3] = (alea() - 0.5) * 34; pp[k * 3 + 1] = (alea() - 0.5) * 20; pp[k * 3 + 2] = 0.6 + alea() * 6; }
    gp.setAttribute('position', new T.BufferAttribute(pp, 3));
    const pous = new T.Points(gp, new T.PointsMaterial({map: texL, color: 0xffd98a, size: 0.16, transparent: true, opacity: 0.6, depthWrite: false})); pous.frustumCulled = false; dedans.add(pous); monde.poussiere = pous;
  }
  const cellule = (c, r) => (c >= 0 && c < COLS && r >= 0 && r < RANGS) ? cellules[r * COLS + c] : null;

  /* remplir une alvéole : vide, nectar, miel, ferme (miel bouché), pollen, oeuf, larve, nymphe, couvain (bouché), naissance */
  function poser(cel, etat, o = {}) {
    if (cel.groupe) { dedans.remove(cel.groupe); cel.groupe = null; }
    if (cel.lot) { for (const [nom, k] of cel.lot) { lots[nom].setMatrixAt(k, ZERO); lots[nom].instanceMatrix.needsUpdate = true; } cel.lot = null; }
    cel.etat = etat; cel.objet = null; cel.anim = o.anime ? 0.0001 : 1;
    cel.nourrie = false; cel.joie = 0; cel.murit = undefined; cel.lance = false; cel.pret = false;      // une alvéole remise à neuf oublie la partie d'avant
    if (etat === 'vide') return;
    const g = new T.Group(); g.position.set(cel.x, cel.y, 0); cel.groupe = g; dedans.add(g);
    const ajoute = (geoX, mat, z, ech = 1) => { const m = new T.Mesh(geoX, mat); m.position.z = z; m.scale.setScalar(ech); m.receiveShadow = true; g.add(m); return m; };
    if (etat === 'miel' || etat === 'nectar') {
      cel.niveau = o.niveau === undefined ? (etat === 'miel' ? 0.85 : 0.5) : o.niveau; cel.niveauVoulu = o.vers === undefined ? cel.niveau : o.vers;
      cel.objet = ajoute(geo.disque, etat === 'miel' ? matR.miel : matR.nectar.clone(), -PROF + 0.1 + cel.niveau * 0.78);
    } else if (etat === 'ferme') { ajoute(geo.disque, matR.miel, -0.22); cel.objet = ajoute(geo.bouchon, matR.cire, -0.03); }
    else if (etat === 'couvain') cel.objet = ajoute(geo.bouchon, matR.couvain, -0.03);
    else if (etat === 'pollen') {
      ajoute(geo.disque, matR.fondSombre, -PROF + 0.2);
      for (let k = 0; k < 7; k++) { const a = k * 2.4 + cel.i, d = k ? 0.45 : 0, m = ajoute(geo.boule, matR.pollen[(cel.i + (k > 3 ? 1 : 0)) % 5], -PROF + 0.5 + (k % 3) * 0.1, 0.3); m.position.x = Math.cos(a) * d; m.position.y = Math.sin(a) * d; }
    } else if (etat === 'oeuf') { cel.objet = ajoute(geo.oeuf, matR.oeuf, -PROF + 0.3, 1.25); cel.objet.rotation.set(0.9, 0, 0.5); cel.objet.castShadow = true; }
    else if (etat === 'larve') {
      const l = copie('larve'); l.rotation.x = Math.PI / 2; l.scale.setScalar(1.28); l.position.z = -PROF + 0.34; g.add(l); cel.objet = l;
    } else if (etat === 'nymphe') {
      const n = gab.abeille.clone(true);
      n.traverse(m => { if (m.isMesh) { m.material = m.material.name === 'luisant' ? mats.nympheOeil : mats.nymphe; m.castShadow = true; } });
      ['aile_g', 'aile_d', 'pelote_g', 'pelote_d', 'langue'].forEach(nom => { piece(n, nom).visible = false; });
      const piv = new T.Group(); piv.add(n); n.rotation.x = Math.PI / 2; piv.rotation.z = 0.9; piv.position.set(0.08, 0.02, -PROF + 0.42); piv.scale.setScalar(1.05); g.add(piv); cel.objet = piv;
      ajoute(geo.bouchon, matR.voile, -0.03);
    } else if (etat === 'naissance') {
      const n = copie('abeille'); ['pelote_g', 'pelote_d', 'langue'].forEach(nom => { piece(n, nom).visible = false; });
      n.rotation.y = -Math.PI / 2; n.scale.setScalar(1.45); n.position.z = -0.55; g.add(n); cel.objet = n;
      const a0 = piece(n, 'aile_g'), a1 = piece(n, 'aile_d'); a0.rotation.y = 0.6; a1.rotation.y = -0.6;
      const tor = new T.Mesh(new T.TorusGeometry(R * 0.72, 0.13, 6, 6), matR.couvain); tor.rotation.z = Math.PI / 6; tor.position.z = -0.02; g.add(tor);
    }
    if (o.anime && cel.objet && etat !== 'miel' && etat !== 'nectar') cel.objet.scale.multiplyScalar(0.01);
    cel.echFinale = cel.objet ? (etat === 'larve' ? 1.28 : etat === 'oeuf' ? 1.25 : etat === 'nymphe' ? 1.05 : etat === 'naissance' ? 1.45 : 1) : 1;
  }
  /* le décor ordinaire d'un rayon : le miel en haut, le pollen autour, les petits au milieu */
  function garnir() {
    const alea = hasard(4242);
    for (const nom in lots) lots[nom].count = 0;
    for (const cel of cellules) cel.lot = null;
    for (const cel of cellules) {
      const dx = (cel.x + 1) / 13, dy = (cel.y + 1.5) / 6.4, d = Math.hypot(dx, dy), h = alea();
      let e = 'vide';
      if (cel.r <= 1) e = h < 0.92 ? 'ferme' : 'miel';
      else if (d < 0.6) e = h < 0.7 ? 'couvain' : h < 0.85 ? 'larve' : 'vide';
      else if (d < 0.8) e = h < 0.4 ? 'larve' : h < 0.7 ? 'oeuf' : h < 0.85 ? 'couvain' : 'vide';
      else if (d < 0.98) e = h < 0.55 ? 'pollen' : h < 0.75 ? 'vide' : 'miel';
      else if (cel.y > -3) e = h < 0.5 ? 'ferme' : h < 0.8 ? 'miel' : h < 0.9 ? 'nectar' : 'vide';
      else e = h < 0.3 ? 'miel' : 'vide';
      figer(cel, e);
    }
    for (const nom in lots) { lots[nom].instanceMatrix.needsUpdate = true; }
  }
  /* un rayon sur mesure, sans personne (les grandes enquêtes) : etat(cellule) dit ce qu'il y a dans chaque alvéole */
  function garnirAvec(etat) {
    for (const h of habitants) dedans.remove(h.g);
    habitants.length = 0; danse = null; fleche.visible = false; soleilRayon.visible = false; cotes.visible = false; zoneLibre = null; signauxRuche.forEach(s => { s.visible = false; });
    for (const nom in lots) lots[nom].count = 0;
    for (const cel of cellules) cel.lot = null;
    for (const cel of cellules) figer(cel, etat(cel));
    for (const nom in lots) lots[nom].instanceMatrix.needsUpdate = true;
  }
  /* la même chose que poser(), mais pour le décor : la pièce va dans un lot, rien ne bouge ensuite */
  function figer(cel, etat) {
    poser(cel, 'vide'); cel.etat = etat; cel.lot = [];
    const met = (nom, z, ech = 1, dx = 0, dy = 0, rot = null) => {
      const im = lots[nom], k = im.count++;
      if (rot) _q.setFromEuler(_e.set(rot[0], rot[1], rot[2])); else _q.identity();
      im.setMatrixAt(k, _m.compose(_v.set(cel.x + dx, cel.y + dy, z), _q, _s.set(ech, ech, ech))); cel.lot.push([nom, k]);
    };
    if (etat === 'miel') { cel.niveau = cel.niveauVoulu = 0.85; met('miel', -PROF + 0.1 + 0.85 * 0.78); }
    else if (etat === 'nectar') { cel.niveau = cel.niveauVoulu = 0.5; met('nectar', -PROF + 0.1 + 0.5 * 0.78); }
    else if (etat === 'ferme') { met('miel', -0.22); met('cire', -0.03); }
    else if (etat === 'couvain') met('couvain', -0.03);
    else if (etat === 'pollen') { met('fond', -PROF + 0.2); for (let k = 0; k < 7; k++) { const a = k * 2.4 + cel.i, d = k ? 0.45 : 0; met('pollen' + (cel.i + (k > 3 ? 1 : 0)) % 5, -PROF + 0.5 + (k % 3) * 0.1, 0.3, Math.cos(a) * d, Math.sin(a) * d); } }
    else if (etat === 'oeuf') met('oeuf', -PROF + 0.3, 1.25, 0, 0, [0.9, 0, 0.5]);
    else if (etat === 'larve') { const im = lots.larve, k = im.count++; im.setMatrixAt(k, _m.makeTranslation(cel.x, cel.y, 0).multiply(im.userData.base)); cel.lot.push(['larve', k]); }
  }

  function habitant(role, x, y, o = {}) {
    const nom = role === 'reine' ? 'reine' : role === 'male' ? 'faux_bourdon' : 'abeille';
    const m = copie(nom), g = new T.Group(), piv = new T.Group();
    m.scale.setScalar(role === 'reine' ? 1.75 : role === 'male' ? 1.6 : 1.5);
    m.rotation.x = Math.PI / 2; piv.add(m); g.add(piv); g.position.set(x, y, 0.42); dedans.add(g);
    const ailes = [piece(m, 'aile_g'), piece(m, 'aile_d')];
    if (role === 'ouvriere') { piece(m, 'pelote_g').visible = piece(m, 'pelote_d').visible = false; piece(m, 'langue').visible = false; }
    const h = Object.assign({role, g, piv, m, ailes, x, y, cap: Math.random() * TAU, bx: x, by: y, pause: Math.random() * 2, mode: 'marche', vitesse: role === 'reine' ? 0.7 : role === 'male' ? 0.9 : 1.3, ph: Math.random() * 9, joie: 0, rayon: role === 'reine' ? 1.5 : 1.15}, o);
    habitants.push(h); return h;
  }
  function horsZone(x, y) { return !zoneLibre || Math.abs(x - zoneLibre.x) > zoneLibre.w / 2 + 1.2 || Math.abs(y - zoneLibre.y) > zoneLibre.h / 2 + 1.2; }
  function endroit(alea, portee = 1) {
    // on reste dans le cadre, et pas tout en haut : la carte de mission y cache le rayon
    // et, parmi quelques essais, on garde l'endroit le plus loin des autres abeilles : elles ne s'entassent pas
    let mieux = null, loin = -1;
    for (let k = 0, bons = 0; k < 40 && bons < 6; k++) {
      const x = (alea() - 0.5) * rucheCam.w * 0.86 * portee + rucheCam.x, y = (alea() * 0.74 - 0.44) * rucheCam.h * portee + rucheCam.y; if (!horsZone(x, y)) continue;
      let d = 99; for (const h of habitants) d = Math.min(d, Math.hypot(h.bx - x, h.by - y), Math.hypot(h.x - x, h.y - y));
      bons++; if (d > loin) { loin = d; mieux = [x, y]; }
    }
    return mieux || [rucheCam.x + rucheCam.w * 0.4, rucheCam.y - rucheCam.h * 0.38];
  }
  /* préparer l'intérieur pour une mission : qui est là, ce qu'on regarde, la zone à laisser dégagée */
  function installer(o = {}) {
    for (const h of habitants) dedans.remove(h.g);
    habitants.length = 0; danse = null; fleche.visible = false; soleilRayon.visible = false; cotes.visible = false;
    garnir();
    const cd = o.cadre || {x: 0, y: 0, w: 20, h: 12};
    Object.assign(rucheCam, cd); rucheCam.cx = cd.x; rucheCam.cy = cd.y; cadrer(true);
    zoneLibre = o.libre || null;
    const alea = hasard(o.graine || 5);
    const nb = Object.assign({ouvriere: 12, male: 0, reine: false}, o.abeilles || {});
    if (nb.reine) {
      const [qx, qy] = o.reineEn || [3.2, -1.4];
      const reine = habitant('reine', qx, qy, {cap: 2.6, x0: qx, y0: qy});
      for (let k = 0; k < 6; k++) { const a = k * TAU / 6 + 0.4; habitant('ouvriere', qx + Math.cos(a) * 2.5, qy + Math.sin(a) * 2.5, {mode: 'cour', reine, angle: a}); }
    }
    for (let k = 0; k < nb.male; k++) { const [x, y] = endroit(alea, 0.8); habitant('male', x, y); }
    for (let k = 0; k < nb.ouvriere; k++) { const [x, y] = endroit(alea); habitant('ouvriere', x, y); }
  }
  function cadrer(tout) {
    const t = Math.tan(camera.fov * Math.PI / 360) * 2;
    rucheCam.d = Math.max(rucheCam.h / t, rucheCam.w / (t * camera.aspect)) * 1.04;
    if (tout) { rucheCam.px = rucheCam.x; rucheCam.py = rucheCam.y; rucheCam.pd = rucheCam.d; }
  }
  function viserRuche(o, d) {
    const t = (0.42 - o.z) / d.z, x = o.x + d.x * t, y = o.y + d.y * t;
    let mieux = null, dm = Infinity;
    for (const h of habitants) { const e = Math.hypot(h.x - x, h.y - y); if (e < h.rayon * (opt.large ? 1.6 : 1.25) && e < dm) { dm = e; mieux = h; } }
    const t0 = (0 - o.z) / d.z, x0 = o.x + d.x * t0, y0 = o.y + d.y * t0;
    let cel = null, dc = Infinity;
    const r = Math.round(R0 - y0 / 1.5);
    for (let rr = r - 1; rr <= r + 1; rr++) { const c = Math.round(x0 / PAS + C0 - (rr % 2 ? 0.5 : 0)); for (let cc = c - 1; cc <= c + 1; cc++) { const q = cellule(cc, rr); if (q) { const e = Math.hypot(q.x - x0, q.y - y0); if (e < dc) { dc = e; cel = q; } } } }
    return {type: 'ruche-dedans', habitant: mieux, cellule: cel, x: x0, y: y0};
  }
  function allumerCotes(cel) { cotes.visible = !!cel; if (cel) { cotes.position.set(cel.x, cel.y, 0); cotes.userData.barres.forEach(b => { b.userData.allume = false; b.material.color.set(0xfff4c4); b.material.emissive.set(0xffe9a0); b.material.emissiveIntensity = 0.25; b.scale.set(1, 1, 1); }); } }
  function coteTouche(cel, x, y) {     // quel côté de l'alvéole est sous le doigt ? (-1 si on est trop loin du bord)
    const dx = x - cel.x, dy = y - cel.y, d = Math.hypot(dx, dy);
    if (d < R * 0.38 || d > R * 1.5) return -1;
    return ((Math.round(Math.atan2(dy, dx) / (TAU / 6)) % 6) + 6) % 6;
  }
  function allumerCote(k) { const b = cotes.userData.barres[k]; if (b.userData.allume) return false; b.userData.allume = true; b.userData.t = 0.5; b.material.color.set(0xff5a1a); b.material.emissive.set(0xff4a00); b.material.emissiveIntensity = 0.9; return true; }
  /* la danse frétillante : tout droit en frétillant, retour en demi-cercle, une fois à droite, une fois à gauche */
  function danser(angle, x = 0, y = 0) {
    if (angle === null) { danse = null; fleche.visible = false; soleilRayon.visible = false; return; }
    let d = habitants.find(h => h.mode === 'danse');
    if (!d) {
      d = habitant('ouvriere', x, y, {mode: 'danse'});
      for (let k = 0; k < 5; k++) { const a = k * TAU / 5 + 0.3; habitant('ouvriere', x + Math.cos(a) * 4.3, y + Math.sin(a) * 3.6, {mode: 'regarde', centre: d}); }
    }
    danse = {abeille: d, angle: angle * Math.PI / 180, t: 0, x, y, cote: 1, montre: false};
    fleche.position.set(x, y, 0.14); fleche.rotation.z = -danse.angle; fleche.visible = false;
    soleilRayon.position.set(x, y + 5.2, 0.6); soleilRayon.visible = true;
  }
  function majRuche(dt) {
    /* le contenu des alvéoles : le miel monte, les bouchons se posent, les larves gigotent */
    for (const cel of cellules) {
      if (!cel.objet) continue;
      if (cel.etat === 'miel' || cel.etat === 'nectar') {
        if (cel.niveau !== cel.niveauVoulu) { cel.niveau = mel(cel.niveau, cel.niveauVoulu, amorti(3, dt)); if (Math.abs(cel.niveau - cel.niveauVoulu) < 0.004) cel.niveau = cel.niveauVoulu; cel.objet.position.z = -PROF + 0.1 + cel.niveau * 0.78; }
        if (cel.murit !== undefined && cel.murit < 1) {     // le nectar ventilé s'épaissit : il fonce et devient du miel
          cel.murit = Math.min(1, cel.murit + dt / cel.muritEn); const m = cel.objet.material;
          m.color.set(0xffe37a).lerp(_c.set(0xf79a08), cel.murit); m.emissive.set(0xa98a10).lerp(_c.set(0xc05a00), cel.murit); m.opacity = mel(0.8, 1, cel.murit);
        }
      } else if (cel.anim < 1) { cel.anim = Math.min(1, cel.anim + dt * 2.4); const k = cel.anim, e = 1 + 0.35 * Math.sin(k * Math.PI) - Math.pow(1 - k, 2); cel.objet.scale.setScalar(Math.max(0.01, cel.echFinale * e)); }
      else if (cel.etat === 'larve') { cel.objet.rotation.y = Math.sin(temps * 1.6 + cel.i) * 0.14; if (cel.joie > 0) { cel.joie -= dt; cel.objet.scale.setScalar(cel.echFinale * (1 + 0.16 * Math.abs(Math.sin(cel.joie * 10)))); } }
      else if (cel.etat === 'naissance') { cel.objet.position.z = -0.55 + 0.14 * Math.sin(temps * 2.4); cel.objet.rotation.z = Math.sin(temps * 3.1) * 0.12; }
    }
    for (const b of cotes.userData.barres) if (b.userData.t > 0) { b.userData.t -= dt; const k = 1 + Math.max(0, b.userData.t) * 1.2; b.scale.set(k, 1, k); }
    /* les habitants */
    for (const h of habitants) {
      let frotte = 0, bat = null;
      if (h.joie > 0) h.joie = Math.max(0, h.joie - dt);
      if (h.mode === 'marche' || h.mode === 'va') {
        if (h.pause > 0) { h.pause -= dt; if (h.pause <= 0 && h.mode === 'marche') { const [x, y] = endroit(Math.random); h.bx = borne(x, h.x - 6, h.x + 6); h.by = borne(y, h.y - 5, h.y + 5); if (!horsZone(h.bx, h.by)) { h.bx = x; h.by = y; }
          if (h.role === 'reine') { h.bx = h.x0 + (Math.random() - 0.5) * 3; h.by = h.y0 + (Math.random() - 0.5) * 2.4; } } }      // la reine ne s'éloigne pas
        else {
          const dx = h.bx - h.x, dy = h.by - h.y, d = Math.hypot(dx, dy);
          if (d < 0.12) { h.pause = h.mode === 'va' ? 2.2 : 0.8 + Math.random() * 3; if (h.mode === 'va') { h.mode = 'marche'; h.vitesse = 1.3; } }
          else { const cap = Math.atan2(dy, dx); let dc = cap - h.cap; dc = Math.atan2(Math.sin(dc), Math.cos(dc)); h.cap += dc * amorti(6, dt); const v = Math.min(d * 3, h.vitesse) * (calme && h.mode !== 'va' ? 0.4 : 1); h.x += Math.cos(h.cap) * v * dt; h.y += Math.sin(h.cap) * v * dt; frotte = 1; }
        }
      } else if (h.mode === 'cour') {     // les ouvrières qui entourent la reine, tournées vers elle
        const q = h.reine, tx = q.x + Math.cos(h.angle) * 2.5, ty = q.y + Math.sin(h.angle) * 2.5;
        h.x = mel(h.x, tx, amorti(2, dt)); h.y = mel(h.y, ty, amorti(2, dt)); h.cap = Math.atan2(q.y - h.y, q.x - h.x); frotte = 0.3;
      } else if (h.mode === 'regarde') { const q = h.centre; h.cap = Math.atan2(q.y - h.y, q.x - h.x); frotte = 0.2; }
      else if (h.mode === 'vente') { bat = 0.3 + 0.8 * Math.sin(temps * (calme ? 26 : 60) + h.ph); }
      else if (h.mode === 'danse' && danse) {
        const L = 1.9, T1 = calme ? 2.6 : 1.7, T2 = calme ? 2.4 : 1.5, ux = Math.sin(danse.angle), uy = Math.cos(danse.angle);
        danse.t += dt; if (danse.t > T1 + T2) { danse.t = 0; danse.cote = -danse.cote; }
        if (danse.t < T1) {
          const k = danse.t / T1, s = -L + 2 * L * k, w = Math.sin(temps * (calme ? 14 : 34));
          h.x = danse.x + ux * s + uy * w * 0.13; h.y = danse.y + uy * s - ux * w * 0.13; h.cap = Math.atan2(uy, ux) + w * 0.3; bat = 0.5 + 0.3 * w;
        } else {
          const k = (danse.t - T1) / T2, a = k * Math.PI, c = Math.cos(a) * L, sgn = danse.cote, s2 = Math.sin(a) * L * 0.95 * sgn;
          h.x = danse.x + ux * c + uy * s2; h.y = danse.y + uy * c - ux * s2;
          h.cap = Math.atan2(-uy * Math.sin(a) - ux * Math.cos(a) * sgn, -ux * Math.sin(a) + uy * Math.cos(a) * sgn);
        }
        fleche.visible = danse.montre; if (danse.montre) fleche.material.opacity = danse.t < T1 ? 0.9 : 0.35;
      }
      if (h.mode === 'marche') {      // deux abeilles ne restent pas l'une sur l'autre : on doit pouvoir les reconnaître et les toucher
        for (const o of habitants) {
          if (o === h) continue;
          const ex = h.x - o.x, ey = h.y - o.y, e = Math.hypot(ex, ey), mini = (h.rayon + o.rayon) * 0.8;
          if (e < mini) { const k = Math.min(1, dt * 2.5) * (mini - e) / (e || 1), nx = h.x + (e ? ex : 1) * k, ny = h.y + (e ? ey : 0) * k; if (horsZone(nx, ny)) { h.x = nx; h.y = ny; } }
        }
      }
      h.g.position.set(h.x, h.y, 0.42 + Math.abs(Math.sin(h.joie * 10)) * h.joie * 0.5);
      h.g.rotation.z = h.cap;
      h.piv.rotation.x = Math.sin(temps * 13 + h.ph) * 0.05 * frotte; h.piv.position.y = Math.sin(temps * 17 + h.ph) * 0.03 * frotte;
      if (bat === null) { h.ailes[0].rotation.x = 0.12; h.ailes[1].rotation.x = -0.12; h.ailes[0].rotation.y = 0.62; h.ailes[1].rotation.y = -0.62; }
      else { h.ailes[0].rotation.x = bat; h.ailes[1].rotation.x = -bat; h.ailes[0].rotation.y = 0.15; h.ailes[1].rotation.y = -0.15; }
    }
    if (soleilRayon.visible) soleilRayon.children[0].scale.setScalar(3.4 + 0.3 * Math.sin(temps * 2));
    if (!calme) { const fp = monde.poussiere.geometry.attributes.position; for (let i = 0; i < fp.count; i++) { let y = fp.getY(i) + dt * 0.12; if (y > 11) y = -11; fp.setY(i, y); fp.setX(i, fp.getX(i) + Math.sin(temps * 0.5 + i) * dt * 0.08); } fp.needsUpdate = true; }
    etincellesRuche.maj(dt);
    /* la caméra, face au rayon ; elle glisse d'un cadre à l'autre et respire un peu */
    cadrer(false);
    const k = amorti(calme ? 30 : 2.4, dt);
    rucheCam.px = mel(rucheCam.px, rucheCam.x, k); rucheCam.py = mel(rucheCam.py, rucheCam.y, k); rucheCam.pd = mel(rucheCam.pd, rucheCam.d, k);
    const bx = calme ? 0 : Math.sin(temps * 0.23) * 0.5, by = calme ? 0 : Math.cos(temps * 0.19) * 0.3;
    camera.position.set(rucheCam.px + bx * rucheCam.pd * 0.04, rucheCam.py + by * rucheCam.pd * 0.04 - rucheCam.pd * 0.05, rucheCam.pd);
    camera.lookAt(rucheCam.px, rucheCam.py, 0);
    lampe.target.position.set(rucheCam.px, rucheCam.py, 0); lampe.position.set(rucheCam.px - 9, rucheCam.py + 12, 16);
  }
  /* une ouvrière libre vient s'occuper d'une alvéole ; `vente` : elle y reste et bat des ailes */
  function appeler(cel, vente) {
    let mieux = null, dm = Infinity;
    for (const h of habitants) { if (h.mode !== 'marche' || h.role !== 'ouvriere') continue; const d = Math.hypot(h.x - cel.x, h.y - cel.y); if (d < dm) { dm = d; mieux = h; } }
    if (!mieux) return null;
    if (vente) { mieux.mode = 'vente'; mieux.x = cel.x + 0.15; mieux.y = cel.y - 1.75; mieux.cap = Math.PI / 2; }
    else { mieux.mode = 'va'; mieux.bx = cel.x + 0.9; mieux.by = cel.y - 1.0; mieux.pause = 0; mieux.vitesse = 4.5; }
    return mieux;
  }

  /* ================================================================================================
   *  COMMUN : chargement, rendu, qualité
   * ================================================================================================ */
  async function charger(progres) {
    const g = await new T.GLTFLoader().parseAsync(await cherche('modeles/ruche.entree.glb.gz', k => progres && progres(0.75 * k)), '');
    for (const o of g.scene.children.slice()) gab[o.name] = o;
    progres && progres(0.8);
    construirePre(); construireRuche(); garnir(); taille();
    progres && progres(1);
  }
  function taille() {
    largeur = toile.clientWidth || innerWidth; haut = toile.clientHeight || innerHeight;
    rendu.setPixelRatio(ratio); rendu.setSize(largeur, haut, false);
    camera.aspect = largeur / haut; camera.fov = camera.aspect < 1 ? 50 : 40; camera.updateProjectionMatrix();
    const px = haut * ratio / (2 * Math.tan(camera.fov * Math.PI / 360));
    etincellesPre.mat.uniforms.px.value = px; etincellesRuche.mat.uniforms.px.value = px;
  }
  function allerA(l) { lieu = l; if (l === 'pre') { camera.near = 0.3; camera.far = 420; } else { camera.near = 0.5; camera.far = 120; } camera.updateProjectionMatrix(); }
  function maj(dt) {
    temps += dt;
    if (monde.releve) { if (!monde.releve.scene) majRuche(dt); monde.releve.maj(dt); return; }      // les grandes enquêtes ont leur propre appareil (releves.js)
    if (lieu === 'pre') majPre(dt); else majRuche(dt);
    const sig = lieu === 'pre' ? signauxPre : signauxRuche;
    for (const s of sig) if (s.visible) { const k = s.userData.taille * (1 + 0.14 * Math.sin(temps * 5)); s.scale.set(k, k, 1); s.material.rotation = temps * 0.6; }
  }
  let nOmbre = 0, lieuOmbre = '';
  soleil.shadow.autoUpdate = lampe.shadow.autoUpdate = false;      // les ombres sont refaites une image sur deux : personne ne le voit, la tablette respire
  function rendre() { if (lieuOmbre !== lieu || (nOmbre++ & 1) === 0) { lieuOmbre = lieu; soleil.shadow.needsUpdate = lampe.shadow.needsUpdate = true; } rendu.render(monde.releve && monde.releve.scene || (lieu === 'pre' ? pre : dedans), camera); }
  /* des ronds de lumière sur ce qu'il faut toucher : [{pos, taille}] ; liste vide pour les éteindre */
  function signaler(liste) {
    const sig = lieu === 'pre' ? signauxPre : signauxRuche;
    sig.forEach((s, i) => { const q = liste[i]; s.visible = !!q; if (q) { s.position.copy(q.pos); s.userData.taille = q.taille || 3; } });
  }
  function ecran(pos) {
    _v2.copy(pos).project(camera);
    return {x: (_v2.x + 1) / 2 * largeur, y: (1 - _v2.y) / 2 * haut, dedans: _v2.z < 1 && Math.abs(_v2.x) < 0.96 && Math.abs(_v2.y) < 0.9};
  }
  /* si l'appareil peine, on allège par paliers : moins de points, des ombres plus simples, moins d'herbe, puis plus d'ombres */
  let debutMesure = 0, images = 0, ips = 60, lent = 0;
  function mesure(pause) {
    if (pause) { debutMesure = 0; return; }
    images++;
    const n = performance.now();
    if (!debutMesure) { debutMesure = n; images = 0; return; }
    if (n - debutMesure < 1500) return;
    ips = images * 1000 / (n - debutMesure); debutMesure = n; images = 0;
    if (ips < 30 && opt.adapte !== false) { if (++lent >= 2 || ips < 18) { lent = 0; alleger(); } } else lent = 0;
  }
  function alleger() {
    if (niveau >= 4) return;
    niveau++;
    if (niveau === 1) ratio = Math.max(0.75, ratio * 0.75);
    else if (niveau === 2) { for (const l of [soleil, lampe]) { l.shadow.mapSize.set(1024, 1024); if (l.shadow.map) { l.shadow.map.dispose(); l.shadow.map = null; } } herbe.count = Math.floor(herbeTotal * 0.6); for (const m of Object.values(mats)) m.needsUpdate = true; }
    else if (niveau === 3) { rendu.shadowMap.enabled = false; soleil.castShadow = false; lampe.castShadow = false; herbe.count = Math.floor(herbeTotal * 0.4); pre.traverse(o => { if (o.material) o.material.needsUpdate = true; }); dedans.traverse(o => { if (o.material) o.material.needsUpdate = true; }); }
    else if (niveau === 4) { ratio = Math.max(0.6, ratio * 0.8); herbe.count = Math.floor(herbeTotal * 0.25); }
    taille();
  }
  /* un petit portrait d'un modèle, pour les cartes de mission et les boutons */
  function portraits(noms) {
    const sc = new T.Scene(), res = {};
    sc.add(new T.HemisphereLight(0xffffff, 0x9ab86a, 2.3)); const l = new T.DirectionalLight(0xfff2d8, 2.6); l.position.set(-3, 6, 5); sc.add(l);
    const cm = new T.PerspectiveCamera(30, 4 / 3, 0.05, 200), boite = new T.Box3(), ctr = new T.Vector3(), tl = new T.Vector3();
    rendu.setPixelRatio(1); rendu.setSize(280, 210, false);
    const om = rendu.shadowMap.enabled; rendu.shadowMap.enabled = false;
    for (const nom of noms) {
      let o, dansRuche = false, vue = [0.9, 0.5, 1];
      if (nom === 'miel') {
        o = new T.Group(); dansRuche = true; vue = [0.25, 0.2, 1];
        for (const [x, y, plein] of [[0, 0, 1], [PAS, 0, 1], [-PAS, 0, 0], [PAS / 2, 1.5, 1], [-PAS / 2, 1.5, 1], [PAS / 2, -1.5, 0], [-PAS / 2, -1.5, 1]]) {
          const rim = new T.Mesh(rims.geometry, new T.MeshStandardMaterial({color: 0xf7b733, roughness: 0.5})); rim.position.set(x, y, 0); o.add(rim);
          const d = new T.Mesh(geo.disque, plein ? matR.miel : matR.fondSombre); d.position.set(x, y, plein ? -0.2 : -0.85); o.add(d);
        }
      } else {
        o = copie(nom, false);
        if (nom === 'larve') { o.rotation.x = Math.PI / 2; dansRuche = true; vue = [0.2, 0.25, 1]; }
        if (nom === 'reine') { dansRuche = true; vue = [0.5, 1, 0.7]; }
        if (nom === 'abeille') { ['pelote_g', 'pelote_d', 'langue'].forEach(q => { piece(o, q).visible = false; }); vue = [1, 0.45, 0.8]; }
        if (nom === 'ruche') vue = [0.5, 0.3, 1];
        if (nom === 'papillon') vue = [0.3, 1, 0.5];
        if (nom === 'coccinelle') vue = [0.8, 0.8, 0.8];
        const cr = piece(o, 'corolle'); if (cr && nom !== 'lavande') { vue = [0.2, 0.95, 0.75]; }
      }
      sc.add(o); o.updateMatrixWorld(true);
      const cr = o.isGroup && nom !== 'miel' ? piece(o, 'corolle') : null;
      boite.setFromObject(cr && nom !== 'lavande' ? cr : o); boite.getCenter(ctr); const r = boite.getSize(tl).length() / 2;
      cm.position.copy(ctr).add(tl.set(vue[0], vue[1], vue[2]).normalize().multiplyScalar(r * (nom === 'miel' ? 3 : 3.5))); cm.lookAt(ctr);
      sc.background = _c.set(dansRuche ? 0xb9650f : nom === 'pousse' ? 0x9a6a40 : 0x8fd0f4).clone();
      rendu.render(sc, cm); res[nom] = toile.toDataURL('image/jpeg', 0.85);
      sc.remove(o);
    }
    rendu.shadowMap.enabled = om; taille();
    return res;
  }

  const monde = {
    charger, taille, maj, rendre, mesure, viser, ecran, signaler, portraits, allerA, sur,
    // le pré
    abeille, fleurs, betes, trous, cibles, volerVers, allerSur, arreter, placer, agir, decoller, chargerPollen, fleurButinee, fleurPollinisee, semer, rafraichirPre,
    jetPre: (...a) => etincellesPre.jet(...a),
    // la ruche
    cellules, habitants, cellule, poser, installer, appeler, allumerCotes, coteTouche, allumerCote, danser, rucheCam, R, PAS, C0, R0,
    montrerFleche(oui) { if (danse) danse.montre = oui; },
    jetRuche: (...a) => etincellesRuche.jet(...a),
    // les grandes enquêtes
    T, releve: null, dedans, copie, piece, garnirAvec, PROF, texOmbre, texLueur: texL, get largeur() { return largeur; }, get haut() { return haut; },
    get lieu() { return lieu; }, get ips() { return ips; }, get ratio() { return ratio; }, get niveau() { return niveau; }, get temps() { return temps; }, get info() { return rendu.info.render; }, camera, entree: null
  };
  return monde;
}
