// Le volcan et le cœur de la Terre — le monde en 3D.
// Quatre décors modélisés dans Blender (outils/*.py -> modeles/*.glb) : l'île volcanique et sa coupe, la Terre
// ouverte, la table des roches, les deux plaques. three.js (lib/, copié du paquet npm) les dessine ; ce fichier
// ajoute la lave animée, les particules (lave, fumée, cendres, vapeur), la caméra qu'on tourne du doigt et le
// toucher (quel objet y a-t-il sous le doigt ?). Le jeu (jeu.js) pilote tout par l'objet M.
import * as THREE from '../jeu-3d-chateau/lib/three-gltf.min.js';
import { cherche as telecharge, repos } from './chargeur.js';

const V3 = THREE.Vector3, Coul = THREE.Color;
export const calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
const Q = new URLSearchParams(location.search);
const borne = (x, a, b) => Math.max(a, Math.min(b, x));
const doux = t => { t = borne(t, 0, 1); return t * t * (3 - 2 * t); };
const hasard = (a, b) => a + Math.random() * (b - a);

const toile = document.getElementById('toile');
let rendu, scene, cam, ciel, etoiles, hemi, soleil, appoint, lueur;
const plan = new THREE.Plane(new V3(0, 0, -1), 30);       // garde z <= constante : 30 = île entière, 0 = coupée en deux
const plan2 = new THREE.Plane(new V3(0, 0, 1), 0);        // la moitié de devant, qui glisse quand on coupe
const tU = { value: 0 };                                   // le temps, partagé par toutes les laves
const G = {};                                              // les groupes : ile, interieur, terre, roches, plaques
const O = {};                                              // les objets nommés
const touchables = [];
const anims = [];                                          // les mouvements en cours
const E = {                                                // l'état du monde
  vue: '', coupe: false, eruption: null, cendre: 0, niveau: 1, secousse: 0, ouvert: false,
  flux: [null, null, null, null], sauves: [], plonges: {}, plq: { mode: 'repos', t: 0, k: 0 }, repere: null, qp: 1
};
// La caméra : deux angles, le point visé, et la boîte (largeur l, hauteur h) qui doit tenir à l'écran dans la place que
// l'interface laisse libre (marges haut et bas, en pixels). dz : le zoom à deux doigts.
const C = { az: .35, el: .3, l: 16, h: 9.4, cible: new V3(0, 1.7, 0), dz: 1, haut: 0, bas: 0, mh: 0, mb: 0, d: 20, etroit: 0 };
const VUES = {
  ile: { az: .35, el: .3, l: 19.4, h: 11, c: [0, 1.05, 0] }, coupe: { az: .12, el: .15, l: 10.4, h: 10.6, c: [0, -.75, 0] },
  coulee: { az: .69, el: .4, l: 11, h: 7.4, c: [1.4, 1.4, 1.7] }, delta: { az: .69, el: .46, l: 8.6, h: 5.6, c: [3.4, .5, 4.1] },
  rivage: { az: .69, el: .46, l: 15, h: 9, c: [1.6, .9, 1.9] }, loin: { az: .35, el: .16, l: 34, h: 18, c: [0, 3, 0] },      // série difficile : la coulée entière, et le volcan vu de loin
  animaux: { az: .35, el: .36, l: 19.6, h: 11.6, c: [0, 1.1, 1.2] },      // l'île et le bateau qui attend devant
  cone: { az: -.25, el: .3, l: 13, h: 8, c: [0, 1.2, 0] },
  terre: { az: -.52, el: .16, l: 9.8, h: 9.8, c: [0, 0, 0] }, roches: { az: 0, el: .3, l: 9.4, h: 5.2, c: [0, 1.25, -.3] },
  plaques: { az: .45, el: .42, l: 12.2, h: 5.6, c: [0, -.3, 0] }
};
const CIELS = {
  ile: ['#2f7fd8', '#bfe2ff'], terre: ['#050818', '#18224a'], roches: ['#4f9fd6', '#e9f3fb'], plaques: ['#3f8fe0', '#d3ebff'],
  cendre: ['#4a4652', '#c9b7ab']
};
const SOLEIL = new V3(9, 15, 8).normalize();
const R_TERRE = 4.2;
// une texture dessinée ici même (bois de la table, nuages de la Terre…)
function dessin(w, h, f, rep = false) {
  const c = document.createElement('canvas'); c.width = w; c.height = h; f(c.getContext('2d'), w, h);
  const t = new THREE.CanvasTexture(c); t.colorSpace = THREE.SRGBColorSpace; t.anisotropy = 4;
  if (rep) t.wrapS = t.wrapT = THREE.RepeatWrapping;
  return t;
}
const bruit2 = (x, y, g = 0) => { const s = Math.sin(x * 127.1 + y * 311.7 + g * 74.7) * 43758.5453; return s - Math.floor(s); };
function bruitLisse(x, y, g = 0) { const i = Math.floor(x), j = Math.floor(y), u = x - i, v = y - j, a = u * u * (3 - 2 * u), b = v * v * (3 - 2 * v); return (bruit2(i, j, g) * (1 - a) + bruit2(i + 1, j, g) * a) * (1 - b) + (bruit2(i, j + 1, g) * (1 - a) + bruit2(i + 1, j + 1, g) * a) * b; }

// ------------------------------------------------------------------ matières
const mat = {};
function matieres() {
  mat.sol = new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .92, side: THREE.DoubleSide, clippingPlanes: [plan] });
  mat.eau = eau(true); mat.large = eau(false);
  mat.eauBord = new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .4, transparent: true, opacity: .8, clippingPlanes: [plan], side: THREE.DoubleSide });
  mat.eauCoupe = new THREE.MeshBasicMaterial({ vertexColors: true, transparent: true, opacity: .62, side: THREE.DoubleSide });
  mat.objet = new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .75, side: THREE.DoubleSide });
  mat.face = new THREE.MeshBasicMaterial({ vertexColors: true, side: THREE.DoubleSide, toneMapped: false });
  mat.invisible = new THREE.MeshBasicMaterial({ colorWrite: false, depthWrite: false, depthTest: false });
}
// La mer : des vaguelettes qui glissent, le ciel et le soleil qui s'y reflètent, l'écume qui va et vient au rivage
// (la 4e valeur de la couleur des sommets donne la profondeur), et au loin la brume de l'horizon.
const BRUIT = `float h(vec2 p){ return fract(sin(dot(p, vec2(127.1, 311.7))) * 43758.5453); }
float n(vec2 p){ vec2 i = floor(p), f = fract(p); f = f * f * (3. - 2. * f);
  return mix(mix(h(i), h(i + vec2(1., 0.)), f.x), mix(h(i + vec2(0., 1.)), h(i + vec2(1., 1.)), f.x), f.y); }
float fbm(vec2 p){ return (.5 * n(p) + .25 * n(p * 2.1 + 3.) + .125 * n(p * 4.3 + 7.)) / .875; }`;
const EAU_V = `varying vec3 vW; varying vec4 vC;
#include <clipping_planes_pars_vertex>
void main(){ vC = color; vec4 w = modelMatrix * vec4(position, 1.); vW = w.xyz; vec4 mvPosition = viewMatrix * w; gl_Position = projectionMatrix * mvPosition;
#include <clipping_planes_vertex>
}`;
const EAU_F = `uniform float t, cendre, opacite; uniform vec3 soleil, cielHaut, cielBas; varying vec3 vW; varying vec4 vC;
#include <clipping_planes_pars_fragment>
${BRUIT}
float vague(vec2 p){ return n(p * 1.15 + vec2(t * .32, t * .2)) + .5 * n(p * 2.9 - vec2(t * .28, -t * .36)); }
void main(){
#include <clipping_planes_fragment>
  vec2 p = vW.xz; vec3 versOeil = cameraPosition - vW; float dist = length(versOeil); vec3 V = versOeil / dist;
  float force = .55 / (1. + dist * .035);
#ifdef LEGER
  // appareil lent : deux ondes simples à la place du bruit
  float ox = p.x * 2.3 + p.y * 1.1 + t * .9, oz = p.y * 2.9 - p.x * 1.7 - t * .7, oy = (p.x - p.y) * 5.3 + t * 1.3, loin = 1. / (1. + dist * dist * .0012), a = .75 + (.16 * (sin(ox) + sin(oz)) + .1 * sin(oy)) * loin;
  vec3 N = normalize(vec3(-(cos(ox) * .4 + cos(oy) * .25) * force * loin, 1., -(cos(oz) * .45 - cos(oy) * .25) * force * loin));
  float trouble = 2.5 + 2.5 * sin(p.x * 1.1 + p.y * .8);
#else
  float e = .1, a = vague(p);
  vec3 N = normalize(vec3(-(vague(p + vec2(e, 0.)) - a) / e * force, 1., -(vague(p + vec2(0., e)) - a) / e * force));
  float trouble = n(p * 1.4) * 5.;
#endif
  float fres = pow(1. - max(dot(N, V), 0.), 4.);
  vec3 R = reflect(-V, N); R.y = abs(R.y);
  vec3 ciel = mix(cielBas, cielHaut, smoothstep(-.05, .65, R.y));
  float prof = vC.a;
  vec3 c = vC.rgb * (.9 + .14 * a) * (1. - .45 * cendre);
  c = mix(c, ciel, .1 + .6 * fres);
  c += vec3(1., .94, .78) * pow(max(dot(R, soleil), 0.), 120.) * 1.4 * (1. - cendre);
  float va = sin(prof * 34. - t * 1.5 + trouble);
  float ecume = smoothstep(.45, .95, va) * (1. - smoothstep(.03, .2, prof)) * .7 + (1. - smoothstep(.0, .03, prof)) * .9;
  ecume = clamp(ecume * step(prof, .5), 0., 1.);
  c = mix(c, vec3(.96, .99, 1.), ecume);
  c = mix(c, cielBas, smoothstep(26., 240., dist) * .96);
  float alpha = max(mix(mix(.5, .94, smoothstep(0., .45, prof)), 1., smoothstep(.5, .85, prof)), ecume);
  gl_FragColor = vec4(c, mix(alpha, 1., fres) * opacite);
#include <tonemapping_fragment>
#include <colorspace_fragment>
}`;
const uCiel = { haut: { value: new Coul() }, bas: { value: new Coul() }, cendre: { value: 0 }, nuages: { value: 1 } };   // partagé par le ciel et par la mer
function eau(coupee) {
  return new THREE.ShaderMaterial({
    uniforms: { t: tU, cendre: uCiel.cendre, opacite: { value: 1 }, soleil: { value: SOLEIL }, cielHaut: uCiel.haut, cielBas: uCiel.bas },
    vertexShader: EAU_V, fragmentShader: EAU_F, vertexColors: true, transparent: true, side: THREE.DoubleSide, clipping: coupee, clippingPlanes: coupee ? [plan] : null
  });
}
const LAVE_V = `varying vec2 vUv; varying vec3 vP;
#include <clipping_planes_pars_vertex>
void main(){ vUv = vec2(uv.x, 1. - uv.y);      // dans le modèle, v va de la mer au cratère : on le retourne, la lave descend (et monte dans la cheminée)
  vP = position; vec4 mvPosition = modelViewMatrix * vec4(position, 1.); gl_Position = projectionMatrix * mvPosition;
#include <clipping_planes_vertex>
}`;
const LAVE_F = `uniform float t, niveau, froid, vit, force, parPos, uni; uniform vec2 ech; varying vec2 vUv; varying vec3 vP;
#include <clipping_planes_pars_fragment>
${BRUIT}
void main(){
#include <clipping_planes_fragment>
  if (vUv.y > niveau) discard;
  vec2 p = mix(vUv, vP.xy, parPos) * ech; p.y -= t * vit;
  float w = fbm(p * 1.3 + vec2(t * .04, t * .07));
  float f = fbm(p * 2. + w * 1.7);
  vec3 c = mix(vec3(.36, .015, .0), vec3(1., .22, .01), smoothstep(.28, .5, f));
  c = mix(c, vec3(1., .78, .22), smoothstep(.5, .7, f));
  c += vec3(.9, .6, .2) * smoothstep(niveau - .05, niveau, vUv.y) * step(niveau, .995) * .7;
  float k = froid * 1.15;
  c = mix(c, vec3(.018, .015, .017) + .02 * w, (1. - smoothstep(k - .16, k, f)) * step(.001, froid));
  c = mix(c, vec3(1., .56, .1) * (.8 + .4 * f), uni);
  gl_FragColor = vec4(c * force, 1.);
#include <colorspace_fragment>
}`;
function lave(ex, ey, vit, opt = {}) {
  return new THREE.ShaderMaterial({
    uniforms: { t: tU, niveau: { value: 1 }, froid: { value: 0 }, vit: { value: vit }, force: { value: 1 }, parPos: { value: opt.parPos ? 1 : 0 }, uni: { value: opt.uni || 0 }, ech: { value: new THREE.Vector2(ex, ey) } },
    vertexShader: LAVE_V, fragmentShader: LAVE_F, side: THREE.DoubleSide, clipping: !!opt.clip, clippingPlanes: opt.clip ? [plan] : null
  });
}

// ------------------------------------------------------------------ particules
class Nuage {
  constructor(n, net) {
    this.n = n; this.i = 0;
    this.pos = new Float32Array(n * 3).fill(-999); this.col = new Float32Array(n * 4); this.tai = new Float32Array(n);
    this.v = new Float32Array(n * 3); this.age = new Float32Array(n); this.vie = new Float32Array(n);
    this.p = new Float32Array(n * 12);   // t0, t1, g, frein, c0(4), c1(4)
    const g = new THREE.BufferGeometry();
    g.setAttribute('position', new THREE.BufferAttribute(this.pos, 3));
    g.setAttribute('coul', new THREE.BufferAttribute(this.col, 4));
    g.setAttribute('taille', new THREE.BufferAttribute(this.tai, 1));
    this.ech = { value: 800 };
    this.pts = new THREE.Points(g, new THREE.ShaderMaterial({
      uniforms: { ech: this.ech, dur: { value: net ? .9 : 2.6 } }, transparent: true, depthWrite: false,
      vertexShader: 'attribute vec4 coul; attribute float taille; uniform float ech; varying vec4 vC; void main(){ vC = coul; vec4 mv = modelViewMatrix * vec4(position, 1.); gl_PointSize = min(taille * ech / -mv.z, 300.); gl_Position = projectionMatrix * mv; }',
      fragmentShader: 'uniform float dur; varying vec4 vC; void main(){ vec2 d = gl_PointCoord - .5; float r = dot(d, d) * 4.; if (r > 1.) discard; float a = 1. - r; float jour = dur > 1.5 ? mix(.66, 1.14, smoothstep(.2, .85, 1. - gl_PointCoord.y + .25 * d.x)) : 1.; gl_FragColor = vec4(vC.rgb * jour, vC.a * pow(a, dur));\n#include <colorspace_fragment>\n}'
    }));
    this.pts.frustumCulled = false; this.pts.renderOrder = 5;
  }
  emet(x, y, z, vx, vy, vz, vie, t0, t1, g, frein, c0, c1) {
    const i = this.i; this.i = (i + 1) % this.n;
    this.pos.set([x, y, z], i * 3); this.v.set([vx, vy, vz], i * 3); this.age[i] = 0; this.vie[i] = vie;
    this.p.set([t0, t1, g, frein, ...c0, ...c1], i * 12);
  }
  avance(dt) {
    const { pos, v, age, vie, p, col, tai } = this; this.vivants = 0;
    for (let i = 0; i < this.n; i++) {
      if (vie[i] <= 0) continue;
      this.vivants++;
      age[i] += dt;
      const k = age[i] / vie[i], a = i * 3, b = i * 12, c = i * 4;
      if (k >= 1) { vie[i] = 0; tai[i] = 0; pos[a + 1] = -999; continue; }
      const fr = Math.exp(-p[b + 3] * dt);
      v[a] *= fr; v[a + 1] = v[a + 1] * fr - p[b + 2] * dt; v[a + 2] *= fr;
      pos[a] += v[a] * dt; pos[a + 1] += v[a + 1] * dt; pos[a + 2] += v[a + 2] * dt;
      tai[i] = p[b] + (p[b + 1] - p[b]) * k;
      const ap = Math.min(1, k * 8);
      for (let j = 0; j < 4; j++) col[c + j] = p[b + 4 + j] + (p[b + 8 + j] - p[b + 4 + j]) * k;
      col[c + 3] *= ap;
    }
    const g = this.pts.geometry.attributes; g.position.needsUpdate = g.coul.needsUpdate = g.taille.needsUpdate = true;
  }
  vide() { this.vie.fill(0); this.tai.fill(0); this.pos.fill(-999); this.avance(0); }
}
let feu, fumee;
const SOMMET = new V3(0, 3.1, 0);
const jets = {
  lave(o, f = 1) { feu.emet(o.x + hasard(-.25, .25), o.y + .3, o.z + hasard(-.25, .25), hasard(-1.3, 1.3) * f, hasard(3.4, 6.2) * f, hasard(-1.3, 1.3) * f, hasard(1.3, 2.3), .46, .2, 5.5, .1, [1, .5, .05, 1], [.9, .12, 0, .35]); },
  bombe(o) { feu.emet(o.x, o.y, o.z, hasard(-2.6, 2.6), hasard(5, 9), hasard(-2.6, 2.6), hasard(1.8, 3), .5, .22, 6, .05, [1, .5, .08, 1], [.45, .06, .02, .3]); },
  fumee(o, f = 1) { fumee.emet(o.x + hasard(-.3, .3), o.y + .2, o.z + hasard(-.3, .3), hasard(-.25, .45), hasard(.9, 1.6) * f, hasard(-.3, .3), hasard(3.5, 5.5), .7, 2.6 * f, 0, .12, [.6, .6, .64, .4], [.5, .5, .54, 0]); },
  cendre(o) { fumee.emet(o.x + hasard(-.3, .3), o.y + .2, o.z + hasard(-.3, .3), hasard(-1.6, 1.9), hasard(3.5, 7), hasard(-1.6, 1.6), hasard(4.5, 7), 1.1, 5.4, -.3, .5, [.2, .18, .19, .62], [.45, .43, .45, 0]); },
  vapeur(o, t = 1) { fumee.emet(o.x + hasard(-.5, .5), o.y + .1, o.z + hasard(-.5, .5), hasard(-.3, .3), hasard(.8, 1.7), hasard(-.3, .3), hasard(1.6, 2.8), .4 * t, 1.7 * t, 0, .3, [1, 1, 1, .55], [1, 1, 1, 0]); },
  bulle(o) { fumee.emet(o.x + hasard(-.3, .3), o.y, o.z + hasard(-.2, .2), 0, hasard(.8, 1.4), 0, hasard(.5, .9), .12, .16, 0, 0, [1, 1, 1, .7], [1, 1, 1, 0]); }
};

// ------------------------------------------------------------------ mouvements
function bouge(duree, f, aise = doux) {
  if (calme) duree = Math.min(duree, .25);
  return new Promise(ok => { anims.push({ t: 0, d: Math.max(duree, .001), f, aise, ok }); });
}
const attends = s => bouge(s, () => {}, x => x);
function camVers(nom, duree = 1.1, plus = {}) {
  const v = { ...VUES[nom] || {}, ...plus }, a0 = C.az, e0 = C.el, h0 = C.h, l0 = C.l, c0 = C.cible.clone(), c1 = v.c ? new V3(...v.c) : c0.clone();
  let az = v.az === undefined ? a0 : v.az;
  az = a0 + ((az - a0 + Math.PI * 3) % (Math.PI * 2) - Math.PI);
  E.camNom = nom;
  return bouge(duree, k => { C.az = a0 + (az - a0) * k; C.el = e0 + ((v.el ?? e0) - e0) * k; C.h = h0 + ((v.h ?? h0) - h0) * k; C.l = l0 + ((v.l ?? l0) - l0) * k; C.cible.lerpVectors(c0, c1, k); });
}

// ------------------------------------------------------------------ chargement et montage
const charge = async (nom, partie, avance) => (await new THREE.GLTFLoader().parseAsync(await telecharge('modeles/' + nom + '.' + partie + '.glb.gz', avance), '')).scene;
function touchable(o, nom, clip = false, proxy = false) { o.userData.nom = nom; o.userData.clip = clip; o.userData.proxy = proxy; touchables.push(o); return o; }
function ombres(o, jette, recoit) { o.traverse(m => { if (m.isMesh) { m.castShadow = jette; m.receiveShadow = recoit; } }); }
// une grosse cible invisible ; rayon : sa demi-largeur dans le monde (elle grossit si elle fait moins de 60 px à l'écran)
function proxy(geo, nom, parent, pos, rayon, large = false) { const m = new THREE.Mesh(geo, mat.invisible); m.position.copy(pos); m.renderOrder = -5; m.userData.rayon = rayon; m.userData.large = large; parent.add(m); return touchable(m, nom, false, true); }

function monteIle(g) {
  const o = n => g.getObjectByName(n);
  G.ile = new THREE.Group(); G.interieur = new THREE.Group(); G.ile.add(g, G.interieur);
  const carte = o('coupe').material.map;
  for (const n of ['terrain', 'vegetation']) { O[n] = o(n); O[n].material = mat.sol; touchable(O[n], n, true); }
  ombres(O.terrain, true, true); ombres(O.vegetation, true, false);
  O.socle = touchable(o('socle'), 'socle', true); O.socle.material = new THREE.MeshLambertMaterial({ map: carte, clippingPlanes: [plan], side: THREE.DoubleSide });
  for (const n of ['mer', 'mer_bord']) { O[n] = touchable(o(n), 'mer', true); O[n].material = n === 'mer' ? mat.eau : mat.eauBord; O[n].renderOrder = 2; }
  // le large : la mer continue jusqu'à l'horizon tant que l'île n'est pas coupée (ensuite, on la sort de l'eau comme une maquette)
  const gl = new THREE.RingGeometry(9.99, 420, 96, 1); gl.rotateX(-Math.PI / 2);
  const cl = new Float32Array(gl.attributes.position.count * 4), bleu = new Coul('#1f7fd0');
  for (let i = 0; i < cl.length; i += 4) cl.set([bleu.r, bleu.g, bleu.b, 1], i);
  gl.setAttribute('color', new THREE.BufferAttribute(cl, 4));
  O.large = touchable(new THREE.Mesh(gl, mat.large), 'mer'); O.large.renderOrder = 1; G.ile.add(O.large);
  O.coupe = touchable(o('coupe'), 'coupe'); O.coupe.material = new THREE.MeshBasicMaterial({ map: carte, side: THREE.DoubleSide });
  O.merCoupe = touchable(o('mer_coupe'), 'mer'); O.merCoupe.material = mat.eauCoupe; O.merCoupe.renderOrder = 2;
  O.chambre = touchable(o('chambre'), 'chambre'); O.chambre.material = lave(5, 2.2, .0);
  O.cheminee = touchable(o('cheminee'), 'cheminee'); O.cheminee.material = lave(.6, 7, .55);
  for (const m of [O.coupe, O.merCoupe, O.chambre, O.cheminee]) G.interieur.attach(m);
  // la moitié de devant : les mêmes maillages, coupés dans l'autre sens, qu'on fait glisser vers l'avant
  G.devant = new THREE.Group(); G.devant.visible = false; G.ile.add(G.devant); O.jumeaux = [];
  const jm = new Map();
  for (const src of [O.terrain, O.vegetation, O.socle, O.mer, O.mer_bord]) {
    let m = jm.get(src.material);
    if (!m) {
      m = src.material.clone(); m.clippingPlanes = [plan2]; m.userData.base = m.opacity; m.transparent = true; jm.set(src.material, m); O.jumeaux.push(m);
      if (m.uniforms) { m.uniforms = { ...src.material.uniforms, opacite: { value: 1 } }; m.userData.base = 1; }       // la mer : mêmes réglages, sa propre opacité
    }
    const c = new THREE.Mesh(src.geometry, m); c.renderOrder = src.renderOrder + 1; G.devant.add(c);
  }
  O.lac = touchable(o('lac'), 'lac', true); O.lac.material = lave(1.6, 1.6, .05, { clip: true });
  O.coulees = []; O.deltas = [];
  for (let k = 1; k <= 4; k++) {
    const c = touchable(o('coulee' + k), 'coulee', true); c.material = lave(.7, 9, .9, { clip: true }); c.userData.k = k - 1; c.visible = false;
    const p = c.geometry.attributes.position; c.userData.milieu = new V3(p.getX(72), p.getY(72) + .1, p.getZ(72));
    const d = touchable(o('delta' + k), 'delta', true); d.material = mat.sol; d.userData.k = k - 1; d.visible = false; d.receiveShadow = true;
    O.coulees.push(c); O.deltas.push(d);
  }
  O.cratere = o('p_cratere').position.clone();
  proxy(new THREE.SphereGeometry(.95, 10, 8), 'cratere', G.ile, new V3(0, 3.25, 0), .95);
  proxy(new THREE.PlaneGeometry(1.1, 4.9), 'cheminee', G.interieur, new V3(.05, .05, .08), .55, true);
  O.panache = proxy(new THREE.SphereGeometry(1.9, 10, 8), 'fumee', G.ile, new V3(.3, 6, 0), 1.9);
  lueur = new THREE.PointLight(0xff6a20, 0, 16, 1.6); lueur.position.set(0, 3.9, 0); G.ile.add(lueur);
  G.animaux = new THREE.Group(); G.ile.add(G.animaux); O.animaux = {};
  O.quais = o;
  scene.add(G.ile);
}

// les animaux et le bateau, posés aux repères de l'île
function monteAnimaux(an) {
  const o = O.quais;
  const bateau = an.getObjectByName('bateau'); bateau.material = mat.objet; ombres(bateau, true, false);
  const pb = o('p_bateau'); O.bateau = new THREE.Group(); O.bateau.add(bateau); bateau.position.set(0, 0, 0);
  O.bateau.position.copy(pb.position); O.bateau.rotation.y = pb.rotation.y; O.bateau.scale.setScalar(1.35); G.animaux.add(O.bateau);
  touchable(bateau, 'bateau');
  ['tortue', 'crabe', 'oiseau', 'chevre', 'lezard'].forEach((n, i) => {
    const m = an.getObjectByName(n), p = o('p_' + n), a = new THREE.Group();
    m.material = mat.objet; m.position.set(0, 0, 0); ombres(m, true, false); a.add(m);
    a.userData = { depart: p.position.clone(), angle: p.rotation.y, i };
    proxy(new THREE.SphereGeometry(.6, 8, 6), n, a, new V3(0, .35, 0), .6 * 1.9);
    G.animaux.add(a); O.animaux[n] = a;
  });
}

/* le bruit des nuages : ses valeurs aux nœuds de la grille se répètent, on les garde */
function bruitGarde(g) {
  const t = new Map(), n = (i, j) => { const k = (i + 512) * 1024 + j; let v = t.get(k); if (v === undefined) t.set(k, v = bruit2(i, j, g)); return v; };
  return (x, y) => { const i = Math.floor(x), j = Math.floor(y), u = x - i, v = y - j, a = u * u * (3 - 2 * u), b = v * v * (3 - 2 * v); return (n(i, j) * (1 - a) + n(i + 1, j) * a) * (1 - b) + (n(i, j + 1) * (1 - a) + n(i + 1, j + 1) * a) * b; };
}
/** Les nuages de la Terre, dessinés bande par bande : le doigt reste servi. */
async function dessineNuages() {
  const w = 512, h = 256, im = new ImageData(w, h), B = [0, 1, 2, 3].map(bruitGarde);
  for (let y = 0; y < h; y++) {
    if (y % 32 === 0) await repos();
    for (let x = 0; x < w; x++) {
      const lat = (y / h - .5) * Math.PI, u = x / w * 12, v = y / h * 6;
      let f = 0, amp = .5, fr = 1;
      for (let o = 0; o < 4; o++) { const per = 12 * fr, xx = u * fr; f += amp * (B[o](xx % per, v * fr * 1.6) * (1 - x / w) + B[o]((xx % per) - per, v * fr * 1.6) * (x / w)); amp *= .5; fr *= 2; }   // se referme d'un bord à l'autre
      const bandes = .1 * Math.cos(lat * 6) + .08;
      const a = Math.max(0, Math.min(1, (f + bandes - .6) * 6)) * Math.cos(lat) ** .5;
      im.data.set([255, 255, 255, a * 225], (y * w + x) * 4);
    }
  }
  return im;
}
function monteTerre(g, nuages) {
  const o = n => g.getObjectByName(n);
  G.terre = new THREE.Group(); G.globe = new THREE.Group(); G.quartier = new THREE.Group();
  G.globe.scale.setScalar(R_TERRE); G.terre.add(G.globe); G.globe.add(g, G.quartier);
  const carte = o('croute').material.map;
  const mCarte = () => new THREE.MeshStandardMaterial({ map: carte, roughness: .85 });
  touchable(o('croute'), 'croute').material = mCarte();
  touchable(o('croute_bord'), 'croute').material = mat.face;
  touchable(o('manteau'), 'manteau').material = mat.face;
  touchable(o('noyau_externe'), 'noyau_externe').material = lave(6, 6, .1, { parPos: true, uni: .6 });
  const ni = touchable(o('noyau_interne'), 'noyau_interne');
  ni.material = new THREE.MeshStandardMaterial({ color: 0xfff0a0, emissive: 0xffc840, emissiveIntensity: .75, roughness: .6 });
  O.quartierMats = [];
  for (const n of ['quartier', 'quartier_croute', 'quartier_manteau', 'quartier_noyau']) {
    const m = touchable(o(n), 'croute');
    m.material = n === 'quartier' ? mCarte() : n === 'quartier_noyau' ? new THREE.MeshBasicMaterial({ vertexColors: true, side: THREE.DoubleSide, toneMapped: false }) : mat.face.clone();
    m.material.transparent = true; O.quartierMats.push(m.material); G.quartier.attach(m);
  }
  // l'atmosphère : un halo bleu qui s'éteint vers l'espace
  const halo = new THREE.Mesh(new THREE.SphereGeometry(1.085, 48, 24), new THREE.ShaderMaterial({
    side: THREE.BackSide, transparent: true, depthWrite: false, blending: THREE.AdditiveBlending,
    vertexShader: 'varying vec3 vN, vV; void main(){ vec4 mv = modelViewMatrix * vec4(position, 1.); vN = normalize(normalMatrix * normal); vV = normalize(-mv.xyz); gl_Position = projectionMatrix * mv; }',
    fragmentShader: 'varying vec3 vN, vV; void main(){ float k = smoothstep(0., .39, abs(dot(normalize(vN), normalize(vV)))); gl_FragColor = vec4(vec3(.25, .52, 1.) * k * k * k * .85, 1.);\n#include <colorspace_fragment>\n}'
  }));
  G.terre.add(halo); halo.scale.setScalar(R_TERRE);
  // les nuages : une fine couche blanche ; le quart qu'on retire emporte les siens
  const carteNuages = dessin(512, 256, c => c.putImageData(nuages, 0, 0), true);
  const mNuages = () => new THREE.MeshStandardMaterial({ map: carteNuages, transparent: true, depthWrite: false, roughness: 1 });
  O.nuages = new THREE.Mesh(new THREE.SphereGeometry(1.013, 48, 28, Math.PI * .75, Math.PI * 1.5), mNuages()); O.nuages.renderOrder = 3;
  const nq = new THREE.Mesh(new THREE.SphereGeometry(1.013, 16, 28, Math.PI * .25, Math.PI * .5), mNuages()); nq.renderOrder = 3;
  O.nuagesTout = new THREE.Mesh(new THREE.SphereGeometry(1.013, 48, 28), mNuages()); O.nuagesTout.renderOrder = 3;       // Terre fermée : une couche entière, qui dérive
  G.globe.add(O.nuages, O.nuagesTout); G.quartier.add(nq); O.quartierMats.push(nq.material);
  const n = 900, p = new Float32Array(n * 3), ce = new Float32Array(n * 3);
  for (let i = 0; i < n; i++) { const v = new V3().randomDirection().multiplyScalar(150); p.set([v.x, v.y, v.z], i * 3); const k = .35 + .65 * Math.random() ** 2, teinte = Math.random(); ce.set([k * (teinte > .8 ? 1 : .86), k * .9, k * (teinte < .25 ? 1 : .85)], i * 3); }
  const ge = new THREE.BufferGeometry(); ge.setAttribute('position', new THREE.BufferAttribute(p, 3)); ge.setAttribute('color', new THREE.BufferAttribute(ce, 3));
  etoiles = new THREE.Points(ge, new THREE.PointsMaterial({ vertexColors: true, size: 2.4, sizeAttenuation: false, transparent: true, opacity: .95 }));
  G.terre.add(etoiles);
  scene.add(G.terre);
}

function monteRoches(g) {
  G.roches = new THREE.Group();
  // une grande table en planches, contre un mur clair
  const planches = dessin(512, 512, (c, w, h) => {
    for (let i = 0; i < 4; i++) {
      const y0 = i * h / 4, t = 26 + bruit2(i, 3) * 8;
      c.fillStyle = `hsl(${t}, 46%, ${52 + bruit2(i, 7) * 7}%)`; c.fillRect(0, y0, w, h / 4);
      for (let k = 0; k < 26; k++) { c.strokeStyle = `hsla(${t - 4}, 50%, ${30 + bruit2(i, k) * 22}%, ${.1 + bruit2(k, i) * .16})`; c.lineWidth = 1 + bruit2(k, i + 9) * 2.5; c.beginPath(); const y = y0 + 6 + bruit2(i + 2, k) * (h / 4 - 12), a = (bruit2(k, i + 4) - .5) * 9; c.moveTo(0, y); c.bezierCurveTo(w / 3, y + a, w * 2 / 3, y - a, w, y); c.stroke(); }
      c.fillStyle = 'rgba(60, 30, 10, .55)'; c.fillRect(0, y0, w, 3);
    }
  }, true);
  planches.repeat.set(4, 7);
  const table = new THREE.Mesh(new THREE.BoxGeometry(60, .6, 40), new THREE.MeshStandardMaterial({ map: planches, roughness: .72 })); table.position.set(0, -.3, 12.5); table.receiveShadow = true; G.roches.add(table);
  const mur = new THREE.Mesh(new THREE.PlaneGeometry(90, 40), new THREE.MeshBasicMaterial({ color: 0xe9f2f4 })); mur.position.set(0, 12, -7.5); G.roches.add(mur);
  const L = 7, H = 2.7, P = 2.2, Z = -1.3, NIV = 2;
  const eau = new THREE.Mesh(new THREE.BoxGeometry(L - .1, NIV, P - .1), new THREE.MeshStandardMaterial({ color: 0x4fb4ee, transparent: true, opacity: .3, roughness: .1, depthWrite: false }));
  eau.position.set(0, NIV / 2 + .03, Z); eau.renderOrder = 3; G.roches.add(eau);
  const bac = new THREE.Mesh(new THREE.BoxGeometry(L, H, P), new THREE.MeshStandardMaterial({ color: 0xe8f6ff, transparent: true, opacity: .14, roughness: .05, depthWrite: false, side: THREE.DoubleSide }));
  bac.position.set(0, H / 2, Z); bac.renderOrder = 4; G.roches.add(bac);
  const fil = new THREE.LineSegments(new THREE.EdgesGeometry(bac.geometry), new THREE.LineBasicMaterial({ color: 0xffffff, transparent: true, opacity: .75 }));
  fil.position.copy(bac.position); G.roches.add(fil);
  O.roches = {}; O.bac = { Z, NIV };
  const ms = {
    basalte: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: .95, color: 0xd8dce6 }),
    ponce: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: 1 }),
    obsidienne: new THREE.MeshStandardMaterial({ color: 0x1a1820, roughness: .06, metalness: .55, flatShading: true })
  };
  ['basalte', 'ponce', 'obsidienne'].forEach((n, i) => {
    const m = g.getObjectByName(n); m.material = ms[n]; m.geometry.computeBoundingSphere();
    m.scale.setScalar(1.75); m.rotation.y = i * 1.3; ombres(m, true, false);
    m.userData.depart = new V3((i - 1) * 2.7, .62, 1.7); m.userData.fond = n === 'ponce' ? NIV - .1 : .66; m.userData.x = (i - 1) * 2.25;
    G.roches.add(m); touchable(m, n); O.roches[n] = m;
  });
  scene.add(G.roches);
}

function montePlaques(g) {
  G.plaques = new THREE.Group();
  const o = n => g.getObjectByName(n);
  O.pg = new THREE.Group(); O.pd = new THREE.Group(); G.plaques.add(O.pg, O.pd);
  for (const [n, grp] of [['plaque_g', O.pg], ['plaque_d', O.pd]]) { const m = o(n); m.material = mat.objet; ombres(m, true, true); grp.add(m); }
  O.decor = [];
  const pose = (n, grp, x, z, s, ry = 0) => { const m = o(n).clone(); m.material = mat.objet; m.position.set(x, .02, z); m.scale.setScalar(s); m.rotation.y = ry; ombres(m, true, false); grp.add(m); O.decor.push(m); };
  pose('maison', O.pg, -2.1, .5, 1.25, .3); pose('arbre', O.pg, -1.3, -.9, 1.1); pose('arbre', O.pg, -3.1, -.6, 1.3); pose('arbre', O.pg, -2.9, 1.1, 1);
  pose('maison', O.pd, 2.3, -.5, 1.15, -.4); pose('arbre', O.pd, 1.4, .9, 1.2); pose('arbre', O.pd, 3.2, .7, 1); pose('arbre', O.pd, 2.9, -1.2, 1.25);
  o('maison').visible = false; o('arbre').visible = false;
  O.montagne = o('montagne'); O.montagne.material = mat.objet; O.montagne.position.y = -.02; O.montagne.visible = false; ombres(O.montagne, true, false); G.plaques.add(O.montagne);
  O.asth = new THREE.Mesh(new THREE.BoxGeometry(10.4, 1, 3.9), new THREE.MeshStandardMaterial({ color: 0xd65a2c, emissive: 0x8a2a08, emissiveIntensity: .75, roughness: .9 })); O.asth.position.y = -1.82; G.plaques.add(O.asth);
  O.rift = new THREE.Mesh(new THREE.BoxGeometry(1, 1.28, 3.38), lave(2.4, 2.4, .25, { parPos: true })); O.rift.position.y = -.68; O.rift.visible = false; G.plaques.add(O.rift);
  // les flèches qui montrent le mouvement
  const f = new THREE.Shape(); f.moveTo(-.55, -.16); f.lineTo(.1, -.16); f.lineTo(.1, -.4); f.lineTo(.62, 0); f.lineTo(.1, .4); f.lineTo(.1, .16); f.lineTo(-.55, .16);
  const gf = new THREE.ShapeGeometry(f); gf.rotateX(-Math.PI / 2);
  O.fleches = [O.pg, O.pd].map((grp, i) => { const m = new THREE.Mesh(gf, new THREE.MeshBasicMaterial({ color: 0xfff2a8, side: THREE.DoubleSide, toneMapped: false })); m.position.set(i ? 2.2 : -2.2, .5, i ? .9 : -.3); m.scale.setScalar(1.5); m.visible = false; grp.add(m); return m; });
  scene.add(G.plaques);
}

// ------------------------------------------------------------------ régler le décor
function vue(nom) {
  if (E.vue === nom) return;
  E.vue = nom;
  for (const n of ['ile', 'terre', 'roches', 'plaques']) if (G[n]) G[n].visible = n === nom;
  feu.vide(); fumee.vide(); E.secousse = 0;
  for (const a of anims.splice(0)) a.ok();          // les mouvements de l'ancien décor s'arrêtent là
  const [h, b] = CIELS[nom]; uCiel.haut.value.set(h); uCiel.bas.value.set(b); uCiel.cendre.value = 0; uCiel.nuages.value = nom === 'terre' ? 0 : 1; E.cendre = 0;
  soleil.intensity = nom === 'terre' ? 2.2 : 2.6; hemi.intensity = nom === 'terre' ? 1.15 : 1.05;
  camVers(nom === 'ile' && E.coupe ? 'coupe' : nom, 0);
  C.dz = 1; E.sale = 3;
}
function coupe(oui, anime = true) {
  E.coupe = oui;
  C.az = ((C.az + Math.PI * 3) % (Math.PI * 2) + Math.PI * 2) % (Math.PI * 2) - Math.PI;
  if (oui) C.az = borne(C.az, -1.2, 1.2);
  const fin = () => { plan.constant = oui ? 0 : 30; G.interieur.visible = oui; G.devant.visible = false; large(oui ? 0 : 1); };
  if (!anime) { fin(); return Promise.resolve(); }
  plan.constant = 0; G.interieur.visible = true; G.devant.visible = true;
  return bouge(1.5, x => {
    const k = oui ? x : 1 - x, dz = 8 * k;
    G.devant.position.set(0, -2.2 * k * k, dz); plan2.constant = -dz;
    for (const m of O.jumeaux) { const op = m.userData.base * (1 - doux((k - .5) / .5)); if (m.uniforms) m.uniforms.opacite.value = op; else m.opacity = op; }
    large(1 - doux(k / .35));
  }).then(fin);
}
function large(k) { O.large.visible = k > .01; mat.large.uniforms.opacite.value = k; }
function niveau(v) { E.niveau = v; O.cheminee.material.uniforms.niveau.value = v; O.lac.visible = v >= .99; }
function eruption(mode) {
  E.eruption = mode;
  if (mode === 'explosive') { for (let i = 0; i < 60 * E.qp; i++) { jets.cendre(SOMMET); if (i % 2) jets.bombe(SOMMET); } E.secousse = 1; }
  if (mode === 'effusive') { for (let i = 0; i < 30 * E.qp; i++) jets.lave(SOMMET); E.secousse = Math.max(E.secousse, .5); }
}
const ordreFlux = () => (E.coupe ? [2, 3, 0, 1] : [0, 1, 2, 3]);
function flux(k, etat) {       // etat : null (rien), 'chaud', 'froid'
  E.flux[k] = etat; const c = O.coulees[k]; c.visible = !!etat;
  c.material.uniforms.niveau.value = 1; c.material.uniforms.froid.value = etat === 'froid' ? 1 : 0;
}
function delta(k, t) { const d = O.deltas[k]; d.visible = t > 0; d.scale.set(t, Math.max(t, .01), t); }
async function couler(k, duree = 3.2) {
  const c = O.coulees[k], u = c.material.uniforms; E.flux[k] = 'chaud'; c.visible = true; u.froid.value = 0; u.niveau.value = 0;
  await bouge(duree, x => { u.niveau.value = x; }, x => x);
}
async function grandir(k, taille = 1) {
  const d = O.deltas[k], p = d.position, t0 = d.visible ? d.scale.x : 0;
  E.vapeur = { p: new V3(p.x, .1, p.z), t: 2.6 };
  await bouge(2.2, x => delta(k, t0 + (taille - t0) * x));
}
function refroidir(k, duree = 2.5) { const u = O.coulees[k].material.uniforms; return bouge(duree, x => { u.froid.value = x; }).then(() => { E.flux[k] = 'froid'; }); }

function placeAnimaux(oui) {
  G.animaux.visible = oui; E.sauves = [];
  for (const a of Object.values(O.animaux)) { a.position.copy(a.userData.depart); a.rotation.set(0, a.userData.angle, 0); a.scale.setScalar(1.9); a.userData.abord = false; }
}
const PLACES = [[.75, 0], [.15, .22], [.2, -.24], [-.45, .2], [-.4, -.22]];
async function sauve(nom) {
  const a = O.animaux[nom]; if (!a || a.userData.abord) return;
  a.userData.abord = true; const i = E.sauves.length; E.sauves.push(nom);
  const p0 = a.position.clone(), s0 = a.scale.x;
  const loc = new V3(PLACES[i][0], .2, PLACES[i][1]), p1 = O.bateau.localToWorld(loc.clone());
  await bouge(1.5, k => { a.position.lerpVectors(p0, p1, k); a.position.y += Math.sin(k * Math.PI) * 4.2; a.scale.setScalar(s0 + (.85 - s0) * k); a.rotation.y += .12; }, x => x);
  a.rotation.set(0, O.bateau.rotation.y, 0); a.userData.loc = loc;
}
function placeRoches() {
  E.plonges = {};
  for (const m of Object.values(O.roches)) { m.position.copy(m.userData.depart); m.userData.flotte = false; }
}
async function plonge(nom) {
  const m = O.roches[nom]; if (!m || E.plonges[nom]) return false;
  E.plonges[nom] = 1;
  const p0 = m.position.clone(), { Z, NIV } = O.bac, x1 = m.userData.x, haut = new V3(x1, NIV + 1.6, Z);
  await bouge(.8, k => { m.position.lerpVectors(p0, haut, k); m.position.y += Math.sin(k * Math.PI) * .6; });
  await bouge(.28, k => { m.position.y = haut.y - (haut.y - NIV) * k * k; }, x => x);
  for (let i = 0; i < 14; i++) jets.vapeur(new V3(x1, NIV, Z), .45);
  const fond = m.userData.fond;
  if (nom === 'ponce') { await bouge(.9, k => { m.position.y = NIV - .5 * Math.sin(k * Math.PI) + (fond - NIV) * k; }, x => x); m.userData.flotte = true; }
  else { E.bulles = { p: m.position, t: 1.3 }; await bouge(1.25, k => { m.position.y = NIV + (fond - NIV) * k; m.rotation.z = k * .5; }, x => 1 - (1 - x) * (1 - x)); }
  E.plonges[nom] = 2; return true;
}
function ouvert(oui, anime = false) {
  E.ouvert = oui;
  const q = G.quartier;
  const nuages = entier => { O.nuagesTout.visible = entier; O.nuages.visible = !entier; q.children.forEach(c => { if (c.renderOrder === 3) c.visible = !entier; }); };
  if (!anime) { q.visible = !oui; q.position.set(0, 0, 0); O.quartierMats.forEach(m => { m.opacity = 1; }); G.globe.rotation.y = oui ? 0 : 2.5; nuages(!oui); return Promise.resolve(); }
  O.nuages.rotation.y = 0; nuages(false);
  const r0 = ((G.globe.rotation.y + Math.PI) % (Math.PI * 2)) - Math.PI;
  return bouge(.9, k => { G.globe.rotation.y = r0 * (1 - k); })
    .then(() => bouge(1.5, k => { q.position.set(0, .12 * k, .85 * k); O.quartierMats.forEach(m => { m.opacity = 1 - doux((k - .45) / .55); }); }))
    .then(() => { q.visible = false; });
}
function plaques(mode) {
  E.plq = { mode, t: 0, k: 0, cran: 0 };
  O.pg.position.set(0, 0, 0); O.pd.position.set(0, 0, 0); O.montagne.visible = false; O.rift.visible = false;
  for (const m of O.decor) m.rotation.z = 0;
  const rot = { ecart: [Math.PI, 0], rapproche: [0, Math.PI], coulisse: [Math.PI / 2, -Math.PI / 2], tension: [Math.PI / 2, -Math.PI / 2] }[mode];
  O.fleches.forEach((f, i) => { f.visible = !!rot; if (rot) f.rotation.y = rot[i]; });
}
function lache() {
  const z0 = O.pg.position.z; E.plq.mode = 'lache'; E.secousse = 1.6; E.plq.t = 0;
  return bouge(.22, k => { const z = z0 + (.85 - z0) * k; O.pg.position.z = z; O.pd.position.z = -z; }, x => x).then(() => attends(1.6));
}

// Règle tout le décor d'un coup (les clés absentes ne changent pas). Rend une promesse : le décor est prêt.
async function regle(s) {
  if (s.vue) vue(s.vue);
  if (E.vue === 'ile') {
    if (s.coupe !== undefined && s.coupe !== E.coupe) await coupe(s.coupe, false);
    if (s.niveau !== undefined) niveau(s.niveau);
    if (s.eruption !== undefined) eruption(s.eruption);
    if (s.coulees !== undefined) {
      const liste = Array.isArray(s.coulees) ? s.coulees : ordreFlux().reduce((l, k, i) => { l[k] = i < s.coulees ? (s.froid ? 'froid' : 'chaud') : null; return l; }, []);
      for (let k = 0; k < 4; k++) flux(k, liste[k] || null);
    }
    if (s.deltas !== undefined) {
      const liste = Array.isArray(s.deltas) ? s.deltas : ordreFlux().reduce((l, k, i) => { l[k] = i < s.deltas ? 1 : 0; return l; }, []);
      for (let k = 0; k < 4; k++) delta(k, liste[k] || 0);
    }
    if (s.animaux !== undefined) placeAnimaux(s.animaux);
    if (s.cam) camVers(s.cam, 1.2); else if (s.vue || s.coupe !== undefined) camVers(E.coupe ? 'coupe' : G.animaux.visible ? 'animaux' : 'ile', .8);
  }
  if (E.vue === 'terre' && s.ouvert !== undefined) ouvert(s.ouvert);
  if (E.vue === 'roches' && s.vue) placeRoches();
  if (E.vue === 'plaques' && s.plaques) plaques(s.plaques);
}

// ------------------------------------------------------------------ où sont les choses (pour le repère et les essais)
function ancre(nom) {
  const f = E.coupe ? .08 : 0;
  switch (nom) {
    case 'chambre': return new V3(0, -3.7, .1);
    case 'cheminee': return new V3(.1, -.4, .1);
    case 'cratere': return new V3(0, 3.0, f);
    case 'cone': return new V3(-1.7, 1.25, .1);
    case 'fumee': return new V3(.3, 5.8, 0);
    case 'coulee': case 'lave': { const k = E.flux.findIndex((e, i) => e === 'chaud' && (!E.coupe || i > 1)); return k < 0 ? O.cratere.clone() : O.coulees[k].userData.milieu.clone(); }
    case 'delta': case 'roche': { const d = O.deltas.find((x, i) => x.visible && (!E.coupe || i > 1)); return d ? d.position.clone().setY(.25) : new V3(); }
    case 'croute': case 'manteau': case 'noyau_externe': case 'noyau_interne': {
      const r = { croute: .988, manteau: .76, noyau_externe: .37, noyau_interne: 0 }[nom] * R_TERRE, a = .22;
      return nom === 'noyau_interne' ? new V3(0, 0, .19 * R_TERRE) : new V3(r * Math.cos(a) * Math.SQRT1_2, r * Math.sin(a), r * Math.cos(a) * Math.SQRT1_2);
    }
  }
  if (O.animaux[nom]) return O.animaux[nom].position.clone().add(new V3(0, .5, 0));
  if (O.roches[nom]) return O.roches[nom].position.clone();
  return null;
}
function ecran(v) {
  const p = v.clone().project(cam), r = toile.getBoundingClientRect();
  return { x: r.left + (p.x + 1) / 2 * r.width, y: r.top + (1 - p.y) / 2 * r.height, devant: p.z < 1 };
}

// ------------------------------------------------------------------ le toucher
const rayon = new THREE.Raycaster(), souris = new THREE.Vector2();
function visible(o) { for (; o; o = o.parent) if (!o.visible) return false; return true; }
function nomsDe(h) {
  const o = h.object, p = h.point;
  switch (o.userData.nom) {
    case 'terrain': { const r = Math.hypot(p.x, p.z); return p.y > .95 && r < 4.4 ? (r < 1.05 ? ['volcan', 'cratere'] : ['volcan', 'cone']) : p.y < .3 ? ['plage'] : ['verdure']; }
    case 'vegetation': return ['verdure'];
    case 'socle': case 'coupe': return h.point.y > .1 && Math.abs(h.point.x) < 4.2 ? ['cone', 'volcan', 'sousterre'] : ['sousterre'];
    case 'lac': return ['lave', 'cratere', 'volcan'];
    case 'coulee': return E.flux[o.userData.k] === 'froid' ? ['roche'] : ['lave', 'coulee'];
    case 'delta': return ['roche', 'delta'];
    case 'cratere': return ['cratere', 'volcan'];
    case 'bateau': return ['bateau'];
    default: return [o.userData.nom];
  }
}
// combien de pixels fait une unité du monde, au point visé
const pxParUnite = () => (toile.clientHeight || innerHeight) / (2 * Math.tan(cam.fov * Math.PI / 360) * C.d);
// Ce qu'il y a exactement sous le point (x, y) de l'écran : une liste de noms (vide si rien).
function sousPoint(x, y) {
  const r = toile.getBoundingClientRect();
  souris.set((x - r.left) / r.width * 2 - 1, -((y - r.top) / r.height) * 2 + 1);
  rayon.setFromCamera(souris, cam);
  const voulu = M.voulu || [];
  const cibles = touchables.filter(o => visible(o) && (!o.userData.proxy || voulu.includes(o.userData.nom)));
  let premier = null;
  for (const h of rayon.intersectObjects(cibles, false)) {
    const o = h.object;
    if (o.userData.clip && plan.constant < 20 && h.point.z > plan.constant + .02) continue;
    if (o.userData.nom === 'coulee' && h.uv && 1 - h.uv.y > o.material.uniforms.niveau.value) continue;
    if (o.userData.nom === 'cheminee' && !o.userData.proxy && h.uv && h.uv.y > E.niveau) continue;
    if (o.userData.proxy) { if (premier && premier.h.distance < h.distance - 1.3) continue; return { noms: nomsDe(h), h }; }   // une grosse cible voulue passe devant, sauf si elle est cachée
    if (!premier) premier = { noms: nomsDe(h), h };
  }
  return premier || { noms: [], h: null };
}
// Ce que touche un doigt posé en (x, y). Un doigt est large : si la chose demandée (M.voulu) est à moins de 22 px, c'est
// elle qu'on a touchée. Les grosses cibles invisibles (cratère, animaux…) grossissent quand la scène est petite à l'écran.
function sous(x, y) {
  const voulu = M.voulu || [], u = pxParUnite();
  for (const o of touchables) if (o.userData.proxy) { const k = Math.max(1, 30 / (u * o.userData.rayon)); if (o.userData.k !== k) { o.userData.k = k; if (o.userData.large) o.scale.set(k, 1, 1); else o.scale.setScalar(k); o.updateMatrixWorld(); } }
  const s = sousPoint(x, y);
  if (!voulu.length || s.noms.some(n => voulu.includes(n))) return s;
  for (const r of [11, 22]) for (let i = 0; i < 8; i++) {
    const t = sousPoint(x + r * Math.cos(i * Math.PI / 4), y + r * Math.sin(i * Math.PI / 4));
    if (t.noms.some(n => voulu.includes(n))) return t;
  }
  return s;
}
function cherche(nom, pas = 26) {       // pour les essais : un point de l'écran où l'on touche « nom »
  const r = toile.getBoundingClientRect(), pts = [];
  for (let y = r.top + 70; y < r.bottom - 60; y += pas) for (let x = r.left + 12; x < r.right - 12; x += pas) if (sous(x, y).noms[0] === nom || (nom !== 'volcan' && sous(x, y).noms.includes(nom))) pts.push([x, y]);
  if (!pts.length) return null;
  const cx = pts.reduce((s, p) => s + p[0], 0) / pts.length, cy = pts.reduce((s, p) => s + p[1], 0) / pts.length;
  pts.sort((a, b) => Math.hypot(a[0] - cx, a[1] - cy) - Math.hypot(b[0] - cx, b[1] - cy));
  return { x: pts[0][0], y: pts[0][1], n: pts.length };
}
const doigts = new Map();
function gestes() {
  let depart = null, ecart0 = 0, d0 = 1;
  toile.addEventListener('pointerdown', e => {
    if (doigts.size >= 2) return;                                  // un troisième doigt (une paume posée) ne compte pas
    doigts.set(e.pointerId, { x: e.clientX, y: e.clientY });
    try { toile.setPointerCapture(e.pointerId); } catch (x) {}
    if (doigts.size === 1) depart = { x: e.clientX, y: e.clientY, t: performance.now(), bouge: 0 };
    else { depart = null; const [a, b] = [...doigts.values()]; ecart0 = Math.hypot(a.x - b.x, a.y - b.y); d0 = C.dz; }
  });
  toile.addEventListener('pointermove', e => {
    const p = doigts.get(e.pointerId); if (!p) return;
    const dx = e.clientX - p.x, dy = e.clientY - p.y; p.x = e.clientX; p.y = e.clientY;
    if (doigts.size === 1) {
      if (depart) depart.bouge += Math.abs(dx) + Math.abs(dy);
      if (!depart || depart.bouge > 8) {
        C.az -= dx * .0075; C.el = borne(C.el + dy * .005, .08, 1.15); M.tour += Math.abs(dx) * .0075;
        if (E.vue === 'ile' && E.coupe) C.az = borne(C.az, -1.3, 1.3);
        E.auto = 0;
      }
    } else if (doigts.size === 2) { const [a, b] = [...doigts.values()]; C.dz = borne(d0 * Math.max(30, ecart0) / Math.max(30, Math.hypot(a.x - b.x, a.y - b.y)), .6, 1.3); }
  });
  const fin = e => {
    if (!doigts.has(e.pointerId)) return; doigts.delete(e.pointerId);
    if (e.type === 'pointerup' && depart && depart.bouge <= 8 && performance.now() - depart.t < 700 && M.surTouche) { const s = sous(e.clientX, e.clientY); M.surTouche(s.noms, e.clientX, e.clientY); }
    depart = null;
  };
  toile.addEventListener('pointerup', fin); toile.addEventListener('pointercancel', fin);
  toile.addEventListener('lostpointercapture', e => { doigts.delete(e.pointerId); });
  toile.addEventListener('wheel', e => { C.dz = borne(C.dz * (1 + Math.sign(e.deltaY) * .08), .6, 1.3); e.preventDefault(); }, { passive: false });
  toile.addEventListener('contextmenu', e => e.preventDefault());
}

// ------------------------------------------------------------------ la boucle
let dernier = 0, enMarche = false, raf = 0, lentes = 0, mesures = [], pair = 0, vuCam = '';
const tmp = new V3();
function taille() {
  const w = toile.clientWidth || innerWidth, h = toile.clientHeight || innerHeight;
  rendu.setSize(w, h, false); cam.aspect = w / h; cam.updateProjectionMatrix();
  const e = rendu.getDrawingBufferSize(new THREE.Vector2()).y / (2 * Math.tan(cam.fov * Math.PI / 360));
  feu.ech.value = fumee.ech.value = e; E.sale = 3; vuCam = '';
}
// Trois qualités : « haut » (ombres, image fine), « bas » (sans ombres, un pixel par point, moins de particules),
// « mini » (image calculée plus petite puis agrandie). Le jeu descend tout seul si l'appareil peine.
const QUALITES = ['haut', 'bas', 'mini'];
function qualite(q) {
  M.qualite = q; const bas = q !== 'haut';
  rendu.setPixelRatio(q === 'mini' ? .7 : bas ? 1 : Math.min(devicePixelRatio || 1, 1.75));
  rendu.shadowMap.enabled = !bas; soleil.castShadow = !bas; E.qp = (q === 'mini' ? .35 : bas ? .55 : 1) * (calme ? .7 : 1);
  scene.traverse(o => { if (o.material) [].concat(o.material).forEach(m => { if (m.isShaderMaterial) { m.defines = m.defines || {}; if (bas) m.defines.LEGER = 1; else delete m.defines.LEGER; } m.needsUpdate = true; }); });
  taille();
}
function avance(dt) {
  tU.value += dt; const t = tU.value;
  for (let i = anims.length - 1; i >= 0; i--) { const a = anims[i]; a.t += dt; const k = Math.min(1, a.t / a.d); a.f(a.aise(k)); if (k >= 1) { anims.splice(anims.indexOf(a), 1); a.ok(); } }
  let vif = anims.length > 0 || doigts.size > 0 || E.secousse > 0 || !!E.auto, ambiance = false;    // vif : à dessiner à chaque image ; ambiance : une image sur deux suffit
  if (E.vue === 'ile') {
    const m = E.eruption, q = E.qp * dt;
    const n = r => { const x = r * q; return Math.floor(x) + (Math.random() < x % 1 ? 1 : 0); };
    if (m === 'repos') for (let i = n(5); i-- > 0;) jets.fumee(SOMMET, .8);
    if (m === 'gronde') for (let i = n(12); i-- > 0;) jets.fumee(SOMMET, 1.15);
    if (m === 'effusive') { for (let i = n(75); i-- > 0;) jets.lave(SOMMET); for (let i = n(10); i-- > 0;) jets.fumee(SOMMET, 1.2); }
    if (m === 'explosive') { for (let i = n(46); i-- > 0;) jets.cendre(SOMMET); for (let i = n(26); i-- > 0;) jets.bombe(SOMMET); }
    const but = m === 'explosive' ? 1 : m === 'effusive' ? .14 : 0; E.cendre += (but - E.cendre) * Math.min(1, dt * 1.5);
    uCiel.haut.value.set(CIELS.ile[0]).lerp(tmpC.set(CIELS.cendre[0]), E.cendre); uCiel.bas.value.set(CIELS.ile[1]).lerp(tmpC.set(CIELS.cendre[1]), E.cendre); uCiel.cendre.value = E.cendre;
    lueur.intensity = (m === 'effusive' ? 22 : m === 'explosive' ? 16 : E.niveau >= .99 ? 5 : 0) * (.85 + .15 * Math.sin(t * 9));
    hemi.intensity = 1.05 - .35 * E.cendre; soleil.intensity = 2.6 - 1.1 * E.cendre;
    if (E.vapeur && E.vapeur.t > 0) { E.vapeur.t -= dt; for (let i = n(26); i-- > 0;) jets.vapeur(E.vapeur.p); vif = true; }
    if (G.animaux.visible) {
      for (const a of Object.values(O.animaux)) {
        const s = Math.abs(Math.sin(t * 3.2 + a.userData.i * 1.7));
        if (!a.userData.abord) { a.position.y = a.userData.depart.y + (calme ? 0 : .2 * s); a.rotation.z = calme ? 0 : .07 * Math.sin(t * 3.2 + a.userData.i * 1.7); }
        else if (a.userData.loc) { O.bateau.localToWorld(a.position.copy(a.userData.loc)); a.position.y += calme ? 0 : .1 * s; }
      }
      O.bateau.position.y = .05 * Math.sin(t * 1.3); O.bateau.rotation.z = .035 * Math.sin(t * 1.1); O.bateau.rotation.x = .02 * Math.sin(t * .9);
    }
    if (m === 'effusive' || m === 'explosive' || m === 'gronde' || E.cendre > .02 || E.flux.includes('chaud')) vif = true;
    ambiance = true;                                         // la mer, la fumée, la lave bougent toujours un peu
  } else if (E.vue === 'terre') {
    if (!E.ouvert && !calme && !anims.length) G.globe.rotation.y += dt * .22;
    if (!E.ouvert && !calme) O.nuagesTout.rotation.y += dt * .04;
    ambiance = true;                                         // le noyau liquide remue, la Terre tourne
  } else if (E.vue === 'roches') {
    for (const m of Object.values(O.roches)) if (m.userData.flotte) { m.position.y = m.userData.fond + .05 * Math.sin(t * 2.1); m.rotation.z = .08 * Math.sin(t * 1.4); ambiance = !calme; }
    if (E.bulles && E.bulles.t > 0) { E.bulles.t -= dt; if (Math.random() < dt * 22) jets.bulle(E.bulles.p); vif = true; }
  } else if (E.vue === 'plaques') {
    const p = E.plq; p.t += dt;
    if (p.mode === 'ecart') { const s = doux(p.t / 3.2) * .8; O.pg.position.x = -s; O.pd.position.x = s; O.rift.visible = s > .02; O.rift.scale.x = Math.max(.02, s * 2); if (Math.random() < dt * 5 * s) jets.vapeur(tmp.set(hasard(-.2, .2), .1, hasard(-1.4, 1.4)), .5); ambiance = true; if (p.t < 3.4) vif = true; }
    if (p.mode === 'rapproche') { const s = doux(p.t / 3.4); O.pg.position.x = .32 * s; O.pd.position.x = -.32 * s; O.montagne.visible = s > .01; O.montagne.scale.set(1, Math.max(.01, s * 1.25), 1); if (p.t < 3.6) vif = true; }
    if (p.mode === 'coulisse') { const cran = Math.min(3, Math.floor(p.t / 2.2)); if (cran > p.cran) { p.cran = cran; E.secousse = .9; M.surSecousse && M.surSecousse(); } p.k += (p.cran * .3 - p.k) * Math.min(1, dt * 14); O.pg.position.z = p.k; O.pd.position.z = -p.k; if (p.t < 8) vif = true; }
    if (p.mode === 'tension') { O.pg.position.z = .1 * p.k; O.pd.position.z = -.1 * p.k; for (const m of O.decor) m.rotation.z = .05 * p.k * Math.sin(t * 30) * (calme ? 0 : 1); vif = true; }
    if (p.mode === 'lache') { for (const m of O.decor) m.rotation.z = (calme ? 0 : .16) * Math.sin(t * 26 + m.position.x) * Math.max(0, 1 - p.t / 1.7); if (p.t < 2) vif = true; }
  }
  feu.avance(dt); fumee.avance(dt);
  if ((feu.vivants || fumee.vivants) && E.vue !== 'ile') vif = true;
  // la caméra : la boîte (l, h) doit tenir dans la place que l'interface laisse libre, entre les marges haut et bas
  if (E.auto && !calme) C.az += dt * E.auto;
  const k = Math.min(1, dt * 6); C.haut += (C.mh - C.haut) * k; C.bas += (C.mb - C.bas) * k;
  if (Math.abs(C.mh - C.haut) < .5) C.haut = C.mh; if (Math.abs(C.mb - C.bas) < .5) C.bas = C.mb;
  const H = toile.clientHeight || innerHeight, W = toile.clientWidth || innerWidth, tg = 2 * Math.tan(cam.fov * Math.PI / 360);
  const libre = Math.max(.3, (H - C.haut - C.bas) / H);
  // écran en hauteur : on regarde l'île d'un peu plus haut et d'un peu plus près, pour qu'elle remplisse mieux l'écran
  const etroit = E.vue === 'ile' && !E.coupe ? borne((1.2 - W / (H - C.haut - C.bas)) / .6, 0, 1) * (1 - doux(plan.constant < 20 ? 1 : 0)) : 0;
  C.etroit += (etroit - C.etroit) * Math.min(1, dt * 4);
  const el = Math.min(1.25, C.el + .24 * C.etroit);
  const d = Math.max(C.h / (tg * libre), C.l * (1 - .2 * C.etroit) / (tg * cam.aspect)) * C.dz, ce = Math.cos(el); C.d = d;
  const decale = Math.round((C.haut - C.bas) / 2);            // la scène se centre dans la place libre
  if (cam.userData.decale !== decale || cam.userData.w !== W || cam.userData.h !== H) { cam.userData.decale = decale; cam.userData.w = W; cam.userData.h = H; if (decale) cam.setViewOffset(W, H, 0, -decale, W, H); else cam.clearViewOffset(); }
  cam.position.set(C.cible.x + d * Math.sin(C.az) * ce, C.cible.y + d * Math.sin(el), C.cible.z + d * Math.cos(C.az) * ce);
  cam.lookAt(C.cible);
  if (E.secousse > 0) { E.secousse = Math.max(0, E.secousse - dt * .7); if (!calme) { const a = E.secousse * .16 * d / 30; cam.position.x += hasard(-a, a); cam.position.y += hasard(-a, a); } }
  ciel.position.copy(cam.position); if (etoiles) etoiles.position.copy(cam.position);
  const cle = C.az.toFixed(4) + el.toFixed(4) + d.toFixed(3) + C.cible.x.toFixed(3) + C.cible.y.toFixed(3) + C.cible.z.toFixed(3) + decale;
  if (cle !== vuCam) { vuCam = cle; vif = true; }
  return vif ? 2 : ambiance ? 1 : 0;
}
const tmpC = new Coul();
function image(t) {
  raf = requestAnimationFrame(image);
  const dt = Math.max(0, Math.min(.1, (t - dernier) / 1000 || .016)), brut = t - dernier; dernier = t;
  const besoin = avance(dt); pair ^= 1;
  // on ne redessine que si quelque chose bouge : à chaque image si ça bouge vraiment, une sur deux pour la seule ambiance
  // (la mer, un filet de fumée), pas du tout si tout est immobile
  if (besoin === 2 || (besoin === 1 && pair) || E.sale > 0) { rendu.render(scene, cam); if (E.sale > 0) E.sale--; }
  if (M.apresImage) M.apresImage();
  // un appareil lent ? on allège tout seul, d'un cran à la fois
  if (brut > 0 && brut < 500) {
    mesures.push(brut);
    if (mesures.length >= 30) {
      const moy = mesures.reduce((a, b) => a + b, 0) / mesures.length; M.ips = Math.round(1000 / moy); mesures = []; lentes = moy > 36 ? lentes + 1 : 0;
      const i = QUALITES.indexOf(M.qualite);
      if (lentes >= 2 && i < QUALITES.length - 1 && !Q.get('q')) { qualite(QUALITES[i + 1]); lentes = 0; }
    }
  }
}
function marche(oui) {
  oui = oui && !E.perdu;
  if (oui === enMarche) return; enMarche = oui;
  if (oui) { dernier = performance.now(); mesures = []; E.sale = 3; raf = requestAnimationFrame(image); } else cancelAnimationFrame(raf);
}

async function prepare(progres) {
  rendu = new THREE.WebGLRenderer({ canvas: toile, antialias: true, powerPreference: 'high-performance' });
  rendu.localClippingEnabled = true; rendu.toneMapping = THREE.ACESFilmicToneMapping; rendu.toneMappingExposure = 1.12;
  rendu.shadowMap.type = THREE.PCFShadowMap;
  // Si le système reprend la carte graphique (onglet resté longtemps de côté, mémoire pleine), on le dit, on attend qu'il la
  // rende, et three.js redonne alors tous les modèles à la carte.
  toile.addEventListener('webglcontextlost', e => { e.preventDefault(); M.perdu++; E.perdu = true; marche(false); if (M.surPerte) M.surPerte(true); });
  toile.addEventListener('webglcontextrestored', () => { E.perdu = false; qualite(M.qualite); marche(!document.hidden); if (M.surPerte) M.surPerte(false); });
  scene = new THREE.Scene(); cam = new THREE.PerspectiveCamera(36, 1, .3, 900);
  ciel = new THREE.Mesh(new THREE.SphereGeometry(190, 24, 12), new THREE.ShaderMaterial({
    side: THREE.BackSide, depthWrite: false, depthTest: false, uniforms: { haut: uCiel.haut, bas: uCiel.bas, cendre: uCiel.cendre, nuages: uCiel.nuages, t: tU, soleil: { value: SOLEIL } },
    vertexShader: 'varying vec3 v; void main(){ v = position; gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.); }',
    fragmentShader: `uniform vec3 haut, bas, soleil; uniform float t, nuages, cendre; varying vec3 v;
${BRUIT}
void main(){
  vec3 d = normalize(v);
  vec3 c = mix(bas, haut, smoothstep(-.05, .65, d.y));
  float s = max(dot(d, soleil), 0.);
  c += vec3(1., .9, .7) * (smoothstep(.9992, .9996, s) * 1.2 + pow(s, 14.) * .2) * nuages * (1. - cendre);
  if (nuages > 0. && d.y > .015) {                       // des nuages : du bruit étalé sur un plafond, qui dérive doucement
    vec2 p = d.xz / (d.y + .22) * 1.5 + vec2(t * .006, t * .002);
#ifdef LEGER
    float f = fbm(p), ombre = 1.;
#else
    float f = fbm(p) * .7 + fbm(p * 2.6 + 5.) * .3, ombre = .86 + .14 * smoothstep(.5, .8, fbm(p + .15));
#endif
    float k = smoothstep(.5 - .14 * cendre, .72, f) * smoothstep(.015, .16, d.y) * nuages;
    vec3 blanc = mix(vec3(1.), vec3(.5, .47, .5), cendre) * ombre;
    c = mix(c, blanc, k * .92);
  }
  gl_FragColor = vec4(c, 1.);
#include <colorspace_fragment>
}`
  }));
  ciel.renderOrder = -10; ciel.frustumCulled = false; scene.add(ciel);
  hemi = new THREE.HemisphereLight(0xe6f1ff, 0x5a5048, 1.05); scene.add(hemi);
  soleil = new THREE.DirectionalLight(0xfff1d6, 2.6); soleil.position.set(9, 15, 8);
  soleil.shadow.mapSize.set(1024, 1024); soleil.shadow.bias = -.0008; soleil.shadow.normalBias = .05;
  Object.assign(soleil.shadow.camera, { left: -12, right: 12, top: 12, bottom: -12, near: 1, far: 45 });
  soleil.shadow.camera.updateProjectionMatrix();
  scene.add(soleil, soleil.target);
  appoint = new THREE.DirectionalLight(0x9ec6ff, .5); appoint.position.set(-8, 5, -6); scene.add(appoint);
  matieres();
  feu = new Nuage(420, true); fumee = new Nuage(520, false); scene.add(fumee.pts, feu.pts);
  monteIle(await charge('ile', 'entree', progres));
  G.interieur.visible = false; G.animaux.visible = false;
  gestes(); addEventListener('resize', taille);
  qualite(QUALITES.includes(Q.get('q')) ? Q.get('q') : 'haut');
  vue('ile'); niveau(1); eruption('repos');
  marche(true); progres(0);
  // l'île suffit à l'entrée ; les autres décors arrivent pendant que l'enfant choisit son âge
  const noms = ['animaux', 'terre', 'roches', 'plaques']; let n = 0;
  M.reste = Promise.all(noms.map(x => charge(x, 'suite').then(s => { progres(++n / noms.length); return s; }))).then(async m => {
    const nuages = await dessineNuages();
    // un décor à la fois, pour ne pas retarder le doigt ; chacun reste caché jusqu'à ce qu'on le demande
    for (const [i, f, nom] of [[0, monteAnimaux], [1, monteTerre, 'terre'], [2, monteRoches, 'roches'], [3, montePlaques, 'plaques']]) { await repos(); f(m[i], nuages); if (nom) G[nom].visible = false; }
    if (M.qualite !== 'haut') qualite(M.qualite);          // les matières neuves suivent l'allègement déjà fait
    M.complet = true; E.sale = 3;
  });
  M.reste.catch(() => {});
}

export const M = {
  prepare, regle, vue, camVers, coupe, niveau, eruption, flux, couler, grandir, refroidir, sauve, plonge, ouvert, plaques, lache, ancre, ecran, sous, cherche,
  marche, attends, bouge, jets, E, C, O, VUES,
  sousPoint,
  reste: null, complet: false, voulu: null, surTouche: null, surSecousse: null, surPerte: null, apresImage: null, tour: 0, ips: 60, qualite: 'haut', perdu: 0,
  marges(haut, bas) { C.mh = Math.max(0, haut); C.mb = Math.max(0, bas); },      // la place prise par l'interface, en pixels
  cam() { return { x: cam.position.x, y: cam.position.y, z: cam.position.z, d: C.d, el: C.el, az: C.az }; },
  secousse(f) { E.secousse = Math.max(E.secousse, f); },
  auto(v) { E.auto = v; },
  tension(k) { E.plq.k = k; },
  faceA(k) { const p = O.deltas[k].position; return Math.atan2(p.x, p.z); },
  infos() { const i = rendu.info; return { appels: i.render.calls, triangles: i.render.triangles, points: i.render.points, images: i.render.frame, geometries: i.memory.geometries, textures: i.memory.textures }; }
};
