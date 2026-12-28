// Le musée des dinosaures — la rotonde : la salle et sa verrière, la poussière dans la lumière, le sol qui brille, les vitrines, les visiteurs.
// Tout est fabriqué ici, en code : aucun fichier à télécharger. Les faits des vitrines ont leur source dans outils-jeux/sources.md.
//   const M = creeMusee(THREE, N, { calme });   M.salle : la rotonde (le jeu l'agrandit quand la caméra recule)
//   M.objets : vitrines, cordon et visiteurs, toujours à leur vraie taille (seulement à l'entrée, sur le plan et pendant la visite)
//   M.fond(m) : 0 la salle est là, 1 elle a disparu ;  M.detail(x) : 0 = ni poussière, ni reflets, ni rais de lumière ;  M.anime(dt, cam) : une image, rend faux si rien ne bouge
import { graine } from '../joueurs/nature3d.js';

const TAU = Math.PI * 2, { sin, cos, max, min, abs, PI, hypot, floor } = Math;
const doux = t => { t = max(0, min(1, t)); return t * t * (3 - 2 * t); };

/** Les six vitrines. `dit` est affiché et lu à voix haute. Le Sinosauroptéryx est le seul animal du musée dont on connaît un peu la couleur. */
export const VITRINES = [
  { id: 'ammonite', nom: 'L’ammonite', dit: 'Cousine des pieuvres et des calmars, elle vivait dans la mer. Sa coquille était divisée en petites chambres : du gaz dedans l’aidait à flotter.' },
  { id: 'trilobite', nom: 'Le trilobite', dit: 'Son nom veut dire « trois lobes » : regarde les trois bandes de son dos. Il vivait dans la mer, bien avant les dinosaures.' },
  { id: 'plumes', nom: 'Le sinosauroptéryx', dit: 'Un petit dinosaure à plumes, gros comme une dinde. Ses fossiles gardent la trace du duvet, et sa queue était sans doute rayée de brun-roux et de blanc. Ses autres couleurs sont imaginées.' },
  { id: 'oeuf', nom: 'Les œufs', dit: 'Même les géants sortaient d’un œuf ! Ceux-ci mesurent 30 centimètres : on pense que l’animal adulte mesurait 12 mètres.' },
  { id: 'dent', nom: 'La dent de tyrannosaure', dit: 'Elle mesure 30 centimètres avec sa racine. Ses bords sont dentelés, comme un couteau à viande.' },
  { id: 'peau', nom: 'La peau du tyrannosaure', dit: 'Ces empreintes montrent de petites écailles, au cou et à la queue. Avait-il aussi des plumes ailleurs ? Les savants en discutent encore.' }
];
export const RAYON = 13;                       // les vitrines, en cercle autour du squelette (mètres)
export const angleDe = i => PI / 2 + .52 + i * TAU / VITRINES.length;

export function creeMusee(THREE, N, { calme = false } = {}) {
  const V3 = THREE.Vector3, C = c => new THREE.Color(c), mel = (a, b, t) => C(a).lerp(C(b), t);

  // ---------------------------------------------------------------- de quoi construire : des formes cousues dans un seul maillage
  class Forme {
    constructor() { this.p = []; this.c = []; this.i = []; this.plus = []; this.g = [0, 0, 0]; this.mat = null; }
    som(x, y, z, c) { const v = this.mat ? new V3(x, y, z).applyMatrix4(this.mat) : { x, y, z }; this.p.push(v.x, v.y, v.z); c = c.isColor ? c : C(c); this.c.push(c.r, c.g, c.b); this.plus.push(...this.g); return this.p.length / 3 - 1; }
    quad(a, b, c, d, k, k2 = k) { const [A, B, D, E] = [[a, k], [b, k], [c, k2], [d, k2]].map(([v, q]) => this.som(...v, q)); this.i.push(A, B, D, A, D, E); }
    boite(x, y, z, l, h, p, c, haut = c) {      // y : le bas
      const X = [x - l / 2, x + l / 2], Y = [y, y + h], Z = [z - p / 2, z + p / 2], s = (a, b, d) => [X[a], Y[b], Z[d]];
      this.quad(s(0, 0, 1), s(1, 0, 1), s(1, 1, 1), s(0, 1, 1), c); this.quad(s(1, 0, 0), s(0, 0, 0), s(0, 1, 0), s(1, 1, 0), c);
      this.quad(s(1, 0, 1), s(1, 0, 0), s(1, 1, 0), s(1, 1, 1), c); this.quad(s(0, 0, 0), s(0, 0, 1), s(0, 1, 1), s(0, 1, 0), c); this.quad(s(0, 1, 1), s(1, 1, 1), s(1, 1, 0), s(0, 1, 0), haut);
    }
    /** Un tube le long de `pts`, de rayon r[i] (nombre ou [largeur, hauteur]) ; c(i, a) donne la couleur. */
    tube(pts, r, n, c, bouts = true) {
      const L = pts.map(p => new V3(...p)), deb = this.p.length / 3, t = new V3(), u = new V3(), w = new V3(), f = typeof c === 'function' ? c : () => c;
      t.subVectors(L[1], L[0]).normalize(); u.set(0, 1, 0); if (abs(t.y) > .9) u.set(0, 0, 1); u.addScaledVector(t, -u.dot(t)).normalize();
      L.forEach((p, i) => { t.subVectors(L[min(i + 1, L.length - 1)], L[max(i - 1, 0)]).normalize(); u.addScaledVector(t, -u.dot(t)).normalize(); w.crossVectors(t, u); const [a, b] = Array.isArray(r[i]) ? r[i] : [r[i], r[i]];
        for (let k = 0; k < n; k++) { const q = TAU * k / n; this.som(p.x + w.x * cos(q) * a + u.x * sin(q) * b, p.y + w.y * cos(q) * a + u.y * sin(q) * b, p.z + w.z * cos(q) * a + u.z * sin(q) * b, f(i, q)); } });
      for (let i = 0; i < L.length - 1; i++) for (let k = 0; k < n; k++) { const a = deb + i * n + k, b = deb + i * n + (k + 1) % n; this.i.push(a, b, b + n, a, b + n, a + n); }
      if (bouts) for (const e of [0, L.length - 1]) { const o = this.som(L[e].x, L[e].y, L[e].z, f(e, 0)); for (let k = 0; k < n; k++) this.i.push(o, deb + e * n + k, deb + e * n + (k + 1) % n); }
    }
    boule(x, y, z, a, b, d, c, n = 8, m = 6) {
      const deb = this.p.length / 3, f = typeof c === 'function' ? c : () => c;
      for (let j = 0; j <= m; j++) for (let k = 0; k < n; k++) { const h = PI * j / m, q = TAU * k / n; this.som(x + a * sin(h) * cos(q), y + b * cos(h), z + d * sin(h) * sin(q), f(cos(h), q)); }
      for (let j = 0; j < m; j++) for (let k = 0; k < n; k++) { const A = deb + j * n + k, B = deb + j * n + (k + 1) % n; this.i.push(A, B, B + n, A, B + n, A + n); }
    }
    /** Une nappe : f(u, v) rend [x, y, z, couleur], u et v de 0 à 1. */
    nappe(nu, nv, f) { const deb = this.p.length / 3; for (let j = 0; j <= nv; j++) for (let i = 0; i <= nu; i++) this.som(...f(i / nu, j / nv)); for (let j = 0; j < nv; j++) for (let i = 0; i < nu; i++) { const a = deb + j * (nu + 1) + i; this.i.push(a, a + nu + 1, a + nu + 2, a, a + nu + 2, a + 1); } }
    geo(plus) { const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(this.p, 3)); g.setAttribute('color', new THREE.Float32BufferAttribute(this.c, 3)); if (plus) g.setAttribute(plus, new THREE.Float32BufferAttribute(this.plus, 3)); g.setIndex(this.i); g.computeVertexNormals(); return g; }
  }

  const salle = new THREE.Group(), objets = new THREE.Group();
  const lambert = () => new THREE.MeshLambertMaterial({ vertexColors: true, side: THREE.DoubleSide }), clair = () => new THREE.MeshBasicMaterial({ vertexColors: true, side: THREE.DoubleSide, toneMapped: false });
  const mur = lambert(), vitre = clair(), bois = lambert();
  const rais = new THREE.MeshBasicMaterial({ vertexColors: true, side: THREE.DoubleSide, transparent: true, depthWrite: false, blending: THREE.AdditiveBlending, toneMapped: false });
  const uSol = { reflet: { value: 1 } };

  // ---------------------------------------------------------------- la salle : pierre chaude, colonnes, balcon, coupole et verrière
  const R = 34, H = 13, NB = 24, pol = (r, a, y) => [r * cos(a), y, r * sin(a)];
  {
    const F = new Forme(), V = new Forme(), Ry = new Forme(), S = new Forme();
    const pierre = '#d9c19a', pierre2 = '#a98c66', basMur = '#4a3325', mi = '#7d5f45', haut = '#a5835f';
    // le sol : des dalles en rosace, plus sombres loin du centre
    const ray = [0, 4.5, 9, 13, 17.5, 22, 26, 30, 34];
    for (let i = 0; i < 8; i++) for (let k = 0; k < 48; k++) { const a0 = TAU * k / 48, a1 = TAU * (k + 1) / 48, f = 1 - .5 * doux(ray[i + 1] / 34), c = C(i === 3 || i === 6 ? '#5e3626' : (i + (k >> 1)) % 2 ? '#a3835c' : '#7f6042').multiplyScalar(f); S.quad(pol(ray[i], a0, 0), pol(ray[i], a1, 0), pol(ray[i + 1], a1, 0), pol(ray[i + 1], a0, 0), c); }
    for (let k = 0; k < NB; k++) {
      const a0 = TAU * k / NB, a1 = TAU * (k + 1) / NB, am = (a0 + a1) / 2;
      F.quad(pol(R, a0, 0), pol(R, a1, 0), pol(R, a1, 1.7), pol(R, a0, 1.7), basMur, '#5c4230');
      F.quad(pol(R, a0, 1.7), pol(R, a1, 1.7), pol(R, a1, H), pol(R, a0, H), mi, haut);
      if (k % 2 === 0) {                       // une haute fenêtre en arc
        const da = (a1 - a0) * .3, r = R - .5, l = r * da, c = V.som(...pol(r, am, 8.8), '#ffe6b0'), arc = [];
        V.quad(pol(r, am - da, 2.6), pol(r, am + da, 2.6), pol(r, am + da, 8.8), pol(r, am - da, 8.8), '#ffc977', '#ffe6b0');
        for (let j = 0; j <= 8; j++) { const t = PI * j / 8; arc.push(V.som(...pol(r, am + da * cos(t), 8.8 + l * sin(t)), '#fff3d2')); } for (let j = 0; j < 8; j++) V.i.push(c, arc[j], arc[j + 1]);
        for (const s of [-1, 0, 1]) F.quad(pol(r - .12, am + s * da - .008, 2.4), pol(r - .12, am + s * da + .008, 2.4), pol(r - .12, am + s * da + .008, 8.8 + (s ? 0 : l)), pol(r - .12, am + s * da - .008, 8.8 + (s ? 0 : l)), pierre);
        for (const y of [2.4, 4.6, 6.7, 8.8]) F.quad(pol(r - .12, am - da, y), pol(r - .12, am + da, y), pol(r - .12, am + da, y + .18), pol(r - .12, am - da, y + .18), pierre);
        for (const s of [-1, 1]) { const o = [Ry.som(...pol(r - .3, am, 9.6), '#4a3414'), Ry.som(...pol(r - .3, am + s * da, 9.2), '#000000'), Ry.som(...pol(r - 13, am + s * da * 1.9, .05), '#000000'), Ry.som(...pol(r - 13, am, .05), '#000000'), Ry.som(...pol(r - 6, am, 5.2), '#33230d')]; Ry.i.push(o[0], o[1], o[4], o[1], o[2], o[4], o[2], o[3], o[4]); }
      } else {                                 // une bannière aux couleurs des trois périodes du jeu
        const da = (a1 - a0) * .16, r = R - .5, c = ['#8a4f9a', '#2f8fb0', '#5f9a3a', '#b4552d'][(k >> 1) % 4], s = mel(c, '#000000', .35);
        F.quad(pol(r, am - da, 8.2), pol(r, am + da, 8.2), pol(r, am + da, 11.6), pol(r, am - da, 11.6), s, c); F.i.push(F.som(...pol(r, am - da, 8.2), s), F.som(...pol(r, am + da, 8.2), s), F.som(...pol(r, am, 7.4), s));
      }
      // la coupole de plâtre, à caissons, puis la verrière et ses nervures de fer
      F.quad(pol(R, a0, H), pol(R, a1, H), pol(R - 1.3, a1, H + .3), pol(R - 1.3, a0, H + .3), pierre); F.quad(pol(R - 1.3, a0, H + .3), pol(R - 1.3, a1, H + .3), pol(R - 1.3, a1, H + 1.3), pol(R - 1.3, a0, H + 1.3), pierre2, pierre);
      for (const [r0, y0, r1, y1, ca, cb] of [[R - 1.3, H + 1.3, 26, 19.2, '#8d6c4e', '#a3825f'], [26, 19.2, 19, 22.3, '#a3825f', '#c2a076']]) {
        F.quad(pol(r0, a0, y0), pol(r0, a1, y0), pol(r1, a1, y1), pol(r1, a0, y1), ca, cb); const m = (u, v) => { const r = r0 + (r1 - r0) * v, a = a0 + (a1 - a0) * u; return pol(r - .12, a, y0 + (y1 - y0) * v - .12); }; F.quad(m(.2, .18), m(.8, .18), m(.8, .82), m(.2, .82), mel(ca, '#3a2618', .45), mel(cb, '#3a2618', .3));
      }
      for (const [r0, y0, r1, y1, ca, cb] of [[19, 22.3, 11, 24.8, '#ffd998', '#ffeec4'], [11, 24.8, .01, 25.8, '#ffeec4', '#fffbe8']]) V.quad(pol(r0, a0, y0), pol(r0, a1, y0), pol(r1, a1, y1), pol(r1, a0, y1), ca, cb);
      for (const [r0, y0, r1, y1] of [[19, 22.2, 11, 24.7], [11, 24.7, 3, 25.5]]) F.quad(pol(r0, a0 - .1 / r0, y0), pol(r0, a0 + .1 / r0, y0), pol(r1, a0 + .1 / r1, y1), pol(r1, a0 - .1 / r1, y1), '#4a3a2c');
      for (const [r, y] of [[19, 22.2], [14.8, 23.5], [11, 24.7], [6.5, 25.1], [3, 25.4]]) F.quad(pol(r, a0, y), pol(r, a1, y), pol(r - .3, a1, y - .02), pol(r - .3, a0, y - .02), '#4a3a2c');
      // le balcon et sa balustrade, entre les colonnes et le mur
      F.quad(pol(R, a0, 7), pol(R, a1, 7), pol(30.6, a1, 7), pol(30.6, a0, 7), '#6a4d38'); F.quad(pol(30.6, a0, 6.5), pol(30.6, a1, 6.5), pol(30.6, a1, 7.1), pol(30.6, a0, 7.1), pierre2, pierre); F.quad(pol(30.7, a0, 8), pol(30.7, a1, 8), pol(30.7, a1, 8.16), pol(30.7, a0, 8.16), pierre);
      for (let j = 0; j < 7; j++) { const a = a0 + (a1 - a0) * (j + .5) / 7; F.quad(pol(30.7, a - .004, 7.1), pol(30.7, a + .004, 7.1), pol(30.7, a + .004, 8), pol(30.7, a - .004, 8), pierre2); }
    }
    for (let k = 0; k < 12; k++) { const [x, , z] = pol(29.6, TAU * (k + .5) / 12 + TAU / 24, 0), ys = [0, .7, .7, 1.1, 11.2, 11.6, 12.1, 13.3]; F.tube(ys.map(y => [x, y, z]), [1.4, 1.4, 1.1, .95, .8, 1.05, 1.4, 1.4], 10, i => i > 2 && i < 5 ? mel(pierre, '#7a5c40', i === 3 ? .35 : 0) : C(pierre2), false); }
    // la lumière qui tombe de la verrière, un peu penchée
    const pen = (r, a, y) => [r * cos(a) + (25 - y) * .16, y, r * sin(a) + (25 - y) * .1];
    for (const [r0, r1, c] of [[10, 13.5, '#2c2110'], [5.5, 7.5, '#2f2412']]) for (let k = 0; k < 16; k++) { const a0 = TAU * k / 16, a1 = TAU * (k + 1) / 16, q = C(c).multiplyScalar(.7 + .5 * abs(sin(k * 2.4))); Ry.quad(pen(r0, a0, 24.4), pen(r0, a1, 24.4), pen(r1, a1, .05), pen(r1, a0, .05), q, '#000000'); }

    const sol = lambert(); sol.customProgramCacheKey = () => 'solMusee';
    // le reflet : on suit le rayon qui rebondit sur le marbre et on regarde ce qu'il touche (fenêtre, colonne, verrière) ; aucun objet n'est dessiné deux fois
    sol.onBeforeCompile = s => {
      s.uniforms.uReflet = uSol.reflet;
      s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\nvarying vec3 vSolP, vSolD;').replace('#include <project_vertex>', '#include <project_vertex>\nvSolP = position; vSolD = (modelMatrix * vec4(position, 1.0)).xyz - cameraPosition;');
      s.fragmentShader = s.fragmentShader.replace('#include <common>', '#include <common>\nvarying vec3 vSolP, vSolD; uniform float uReflet;').replace('#include <opaque_fragment>', `
  { vec2 tache = (vSolP.xz - vec2(4.0, 2.5)) / 13.5; float l = length(tache), nerv = .85; if (uReflet > 0.0) nerv = smoothstep(.0, .05, abs(fract(atan(tache.y, tache.x) * 3.8197) - .5) * l); if (l < 1.0) outgoingLight += diffuseColor.rgb * vec3(1.0, .72, .38) * (1.0 - smoothstep(.72, 1.0, l)) * (.55 + .45 * nerv) * .75;
    if (uReflet > 0.0) { vec3 d = normalize(vSolD); d.y = abs(d.y); vec2 p = vSolP.xz; float a = dot(d.xz, d.xz) + 1e-5, b = dot(p, d.xz), t = (-b + sqrt(max(b * b - a * (dot(p, p) - 1150.0), 0.0))) / a, h = t * d.y, flou = .05 + t * .006;
      vec2 q = p + d.xz * t; float w = abs(fract(atan(q.y, q.x) * 1.909859 - .25 + .5) - .5), fen = (1.0 - smoothstep(.15 - flou * .5, .15 + flou * .5, w)) * smoothstep(1.6, 3.6, h) * (1.0 - smoothstep(9.0, 11.0, h)), col = 1.0 - smoothstep(.03, .06 + flou * .4, abs(w - .5));
      vec3 r = mix(vec3(.10, .055, .03), vec3(.2, .13, .075), smoothstep(0.0, 13.0, h)); r = mix(r, vec3(.36, .26, .16), col * (1.0 - smoothstep(11.0, 14.0, h)) * .7); r = mix(r, vec3(1.0, .68, .32), fen); r = mix(r, vec3(1.0, .82, .52), smoothstep(26.0, 44.0, h));
      float f = .1 + .62 * pow(1.0 - d.y, 4.0); outgoingLight = mix(outgoingLight, r, f * uReflet); } }
#include <opaque_fragment>`); };
    const mS = new THREE.Mesh(S.geo(), sol), mM = new THREE.Mesh(F.geo(), mur), mV = new THREE.Mesh(V.geo(), vitre), mR = new THREE.Mesh(Ry.geo(), rais); mS.receiveShadow = true; mS.renderOrder = 1; mM.renderOrder = mV.renderOrder = 2; mR.renderOrder = 3;      // le squelette et les vitrines d’abord : le mur caché derrière ne coûte rien
    salle.add(mS, mM, mV, mR); mS.name = 'sol-musee'; salle.userData = { sol, rais: mR };
  }

  // ---------------------------------------------------------------- la poussière qui danse dans la lumière
  const uP = { t: { value: 0 }, a: { value: 1 }, h: { value: 700 } }; let poussiere;
  {
    const n = 260, al = graine(5), p = new Float32Array(n * 3), s = new Float32Array(n); for (let i = 0; i < n; i++) { const a = al() * TAU, y = al(), r = Math.sqrt(al()) * (13 - 4 * y); p.set([r * cos(a) + (1 - y) * 3.6, y * 22, r * sin(a) + (1 - y) * 2.2], i * 3); s[i] = al(); }
    const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.BufferAttribute(p, 3)); g.setAttribute('s', new THREE.BufferAttribute(s, 1));
    poussiere = new THREE.Points(g, new THREE.ShaderMaterial({ transparent: true, depthWrite: false, blending: THREE.AdditiveBlending, uniforms: uP,
      vertexShader: 'attribute float s; uniform float t, h; varying float q; void main() { vec3 p = position; p.y = mod(p.y - t * (.12 + s * .16), 22.0); p.x += sin(t * .31 + s * 40.0) * .7; p.z += cos(t * .27 + s * 70.0) * .7; vec4 g = modelViewMatrix * vec4(p, 1.0); q = (.35 + .65 * abs(sin(t * .9 + s * 90.0))) * smoothstep(1.0, 4.0, -g.z) * smoothstep(0.0, 2.0, p.y); gl_Position = projectionMatrix * g; gl_PointSize = clamp((.05 + s * .05) * h / max(-g.z, .5), 1.0, 9.0); }',
      fragmentShader: 'uniform float a; varying float q; void main() { gl_FragColor = vec4(1.0, .86, .58, a * q * .8 * smoothstep(.5, .1, length(gl_PointCoord - .5))); }' }));
    poussiere.frustumCulled = false; poussiere.renderOrder = 4; poussiere.raycast = () => {}; poussiere.onBeforeRender = r => { uP.h.value = r.domElement.height * .9; }; salle.add(poussiere);
  }

  // ---------------------------------------------------------------- les fossiles : chacun est posé à l'origine, sur y = 0, vu de face depuis +z
  const FOSSILES = {
    ammonite(F) {                              // une spirale qui grandit, avec ses côtes
      const pts = [], r = [], n = 104, tours = 3.1; for (let i = 0; i <= n; i++) { const t = i / n, a = -t * tours * TAU + 2.2, k = Math.exp((t - 1) * 2.6), R0 = .2 * k; pts.push([R0 * cos(a), .29 + R0 * sin(a), .012 * k]); r.push([.082 * k * (1 + .09 * sin(i * 2.1)), .066 * k * (1 + .09 * sin(i * 2.1))]); }
      F.tube(pts, r, 9, i => mel('#6a4428', '#d8a868', .5 + .5 * sin(i * 2.1)).lerp(C('#e9d2a4'), i / n * .25)); F.boite(0, 0, -.02, .3, .05, .16, '#3a2a20');
    },
    trilobite(F) {                             // une plaque de pierre ; la tête, les anneaux et la queue, en trois lobes
      F.nappe(12, 9, (u, v) => { const x = (u - .5) * .74, y = v * .5; return [x + .015 * sin(v * 23), y, -.03 + .012 * sin(u * 17 + v * 11) - .16 * (.5 - v) * -.5 - .06, mel('#8d8272', '#b3a68f', .5 + .5 * sin(u * 31 + v * 27))]; });
      F.nappe(18, 34, (u, v) => { const x = u * 2 - 1, t = v, L = t < .3 ? .155 * Math.sqrt(max(0, 1 - ((.3 - t) / .3) ** 2)) : .15 * (1 - .62 * ((t - .3) / .7) ** 1.7) * (t > .97 ? .7 : 1), axe = abs(x) < .34, anneau = t > .3 && t < .8 ? .5 + .5 * sin((t - .3) / .5 * TAU * 10) : .6, bombe = axe ? .05 * Math.sqrt(max(0, 1 - (x / .36) ** 2)) + .022 : .03 * Math.sqrt(max(0, 1 - ((abs(x) - .66) / .36) ** 2)), oeil = t > .14 && t < .22 && abs(abs(x) - .5) < .13 ? .02 : 0; return [x * L, .44 - t * .38, -.035 + (bombe + oeil + .008 * anneau) * min(1, L * 14) + .07 * (.44 - t * .38 - .25) * -.5, oeil ? C('#1c1512') : mel('#2f2620', axe ? '#8a6b48' : '#6d5138', anneau)]; });
    },
    oeuf(F) {                                  // trois œufs de 30 cm dans le sable, l'un fendu
      F.nappe(14, 10, (u, v) => { const x = (u - .5) * 1, z = (v - .5) * .62, d = hypot(x / .5, z / .31); return [x, .07 * (1 - d * d * .7) + .008 * sin(u * 40 + v * 33), z, mel('#b98f5c', '#d9b780', .5 + .5 * sin(u * 57 + v * 71))]; });
      for (const [x, z, k, r] of [[-.24, -.02, 1, .4], [.05, -.07, .96, 1.2], [.27, .07, .9, 2.4]]) F.boule(x, .15, z, .15 * k, .118 * k, .118 * k, (h, q) => (abs(sin(q * 3 + h * 5 + r) - h * .6) < .1 && x > .2 ? C('#4a3526') : mel('#8f7258', '#cdb494', .5 + .5 * sin(q * 9 + h * 21 + r))), 16, 11);
    },
    dent(F) {                                  // 30 cm : la couronne courbe et dentelée, la racine plus longue ; dressée sur un support
      const pts = [], r = [], n = 18; for (let i = 0; i <= n; i++) { const t = i / n; pts.push([.11 * t * t - .04, .09 + t * .42, 0]); r.push(t < .55 ? [.04 + .02 * sin(t / .55 * PI * .6), .055 + .018 * sin(t / .55 * PI * .6)] : [.058 * (1 - (t - .55) / .45) ** .75 + .002, .072 * (1 - (t - .55) / .45) ** .75 + .002]); }
      F.tube(pts, r, 12, (i, q) => i / n < .53 ? mel('#6e5138', '#93724e', .5 + .5 * sin(q * 5 + i)) : mel('#4a3020', '#e6cf9e', doux((i / n - .53) * 5)).multiplyScalar(abs(sin(q)) > .97 && i % 2 ? .6 : 1)); F.boite(-.02, 0, 0, .24, .06, .2, '#2c2420'); F.boite(-.03, .05, 0, .06, .08, .06, '#b98a3a');
    },
    peau(F) {                                  // une empreinte de peau : de petites écailles rondes et serrées, de tailles inégales
      const al = graine(8), pente = (x, y, z) => [x, .03 + y, -.03 - y * .16 + z]; F.boite(0, 0, -.09, .5, .04, .12, '#3a2a20');
      F.nappe(10, 8, (u, v) => { const [x, y, z] = pente((u - .5) * .78, v * .48, 0); return [x + .012 * sin(v * 19), y, z - (min(u, 1 - u, v, 1 - v) < .05 ? .03 : 0), mel('#4a382a', '#5e4836', .5 + .5 * sin(u * 31 + v * 17))]; });
      for (let l = 0; l < 11; l++) for (let k = 0; k < 17; k++) {
        const cx = (k + (l % 2) * .5 - 8.2) * .0425 + (al() - .5) * .007, cy = .03 + l * .0415 + (al() - .5) * .007, r = .0225 * (.82 + al() * .3), c = mel('#7a5f45', '#c4a57c', al()), a = F.p.length / 3; if (abs(cx) > .365) continue;
        for (let q = 0; q < 6; q++) F.som(...pente(cx + r * cos(q * TAU / 6 + .5), cy + r * sin(q * TAU / 6 + .5), 0), '#4a382a'); for (let q = 0; q < 6; q++) F.som(...pente(cx + r * .62 * cos(q * TAU / 6 + .5), cy + r * .62 * sin(q * TAU / 6 + .5), .013), c); const h = F.som(...pente(cx, cy, .017), c);
        for (let q = 0; q < 6; q++) { const n = (q + 1) % 6; F.i.push(a + q, a + n, a + 6 + n, a + q, a + 6 + n, a + 6 + q, a + 6 + q, a + 6 + n, h); }
      }
    },
    /** Le petit théropode à plumes, un mètre avec la queue. Brun-roux et blanc : des grains de couleur retrouvés dans les plumes de la queue. Le dessin du reste du corps est imaginé. */
    plumes(F) {
      const roux = '#a85528', creme = '#f4e6cc', al = graine(12), sol = '#6f6a42';
      F.boule(0, 0, 0, .56, .035, .26, h => h > 0 ? sol : '#4a3a28', 16, 6);
      const L = [[-.58, .36, .012], [-.5, .35, .02], [-.42, .342, .026], [-.34, .336, .032], [-.26, .332, .038], [-.18, .33, .045], [-.1, .33, .058], [-.02, .33, .072], [.06, .338, .07], [.13, .36, .052], [.18, .4, .036], [.215, .445, .032], [.25, .476, .04], [.295, .474, .037], [.335, .462, .022], [.368, .455, .01]];
      const teinte = x => x < -.12 ? (floor((x + .6) / .062) % 2 ? C(creme) : C(roux)) : C(roux);
      F.tube(L.map(([x, y]) => [x, y, 0]), L.map(l => [l[2] * .85, l[2]]), 10, (i, q) => { const x = L[i][0], v = sin(q); return x > .33 ? C('#7a4a30') : teinte(x).lerp(C(creme), x > -.12 ? doux(-v * 1.6) : 0); });
      for (const s of [-1, 1]) {
        F.tube([[-.03, .32, s * .045], [.035, .22, s * .07], [-.035, .12, s * .07], [.005, .045, s * .07]], [.042, .034, .014, .01], 7, i => i < 1 ? C(roux) : i < 2 ? mel(roux, creme, .3) : C('#c08a52')); for (const d of [-.3, 0, .3]) F.tube([[.005, .045, s * .07], [.07, .036, s * .07 + d * .08]], [.009, .004], 5, '#b07a44');
        F.tube([[.1, .325, s * .045], [.075, .265, s * .066], [.135, .24, s * .06], [.16, .222, s * .06]], [.016, .012, .008, .003], 5, i => i < 2 ? C(roux) : C('#c08a52')); F.boule(.283, .485, s * .031, .0105, .0105, .006, '#17100c', 7, 5); F.boule(.287, .489, s * .036, .003, .003, .003, '#ffffff', 5, 3);
      }
      // le duvet : des mèches couchées vers l'arrière, plus longues sur le dos et la queue
      for (let i = 0; i < 620; i++) {
        const t = al() * (L.length - 3.2), j = floor(t), f = t - j, x = L[j][0] + (L[j + 1][0] - L[j][0]) * f, y = L[j][1] + (L[j + 1][1] - L[j][1]) * f, r = L[j][2] + (L[j + 1][2] - L[j][2]) * f, q = al() * TAU, ny = sin(q), nz = cos(q), l = (.022 + .022 * max(0, ny)) * (.7 + al() * .6), e = .006 + al() * .004;
        const px = x, py = y + ny * r * .95, pz = nz * r * .82, c = teinte(x).lerp(C(creme), x > -.12 ? doux(-ny * 1.6) : 0).multiplyScalar(.75 + al() * .5), a = F.som(px, py + nz * e, pz - ny * e, c), b = F.som(px, py - nz * e, pz + ny * e, c), d = F.som(px - l, py + ny * l * .6, pz + nz * l * .55, c.clone().multiplyScalar(1.2)); F.i.push(a, b, d);
      }
    }
  };

  // ---------------------------------------------------------------- les vitrines, les panneaux, le cordon
  const places = VITRINES.map((v, i) => { const a = angleDe(i), haut = v.id === 'plumes' ? .8 : .92; return { ...v, a, haut, x: cos(a) * RAYON, z: sin(a) * RAYON, tourne: PI / 2 - a, centre: new V3(cos(a) * RAYON, haut + .26, sin(a) * RAYON) }; });
  const taches = [];                           // les ombres douces au pied des choses : [x, z, rayon, visiteur ou -1]
  {
    const F = new Forme(), G = new Forme(), pose = p => new THREE.Matrix4().makeRotationY(p.tourne).setPosition(p.x, 0, p.z);
    for (const p of places) {
      F.mat = pose(p); const h = p.haut, l = p.id === 'plumes' ? 1.36 : 1.16, d = .74;
      F.boite(0, 0, 0, l * .92, .1, d * .9, '#2a1a12'); F.boite(0, .1, 0, l * .84, h - .2, d * .8, '#7a4a2c', '#8d5a36'); F.boite(0, h - .1, 0, l, .1, d, '#5c3520', '#3a4a44');
      for (const s of [-1, 1]) F.boite(s * l * .28, .2, d * .4, l * .4, h - .42, .02, '#8f5c38');
      const Hv = .66; for (const sx of [-1, 1]) for (const sz of [-1, 1]) F.boite(sx * (l / 2 - .012), h, sz * (d / 2 - .012), .018, Hv, .018, '#c79a4a'); for (const s of [-1, 1]) { F.boite(0, h + Hv, s * (d / 2 - .012), l, .02, .02, '#c79a4a'); F.boite(s * (l / 2 - .012), h + Hv, 0, .02, .02, d, '#c79a4a'); }
      { const f = new Forme(); FOSSILES[p.id](f); const o = new THREE.Mesh(f.geo(), bois); o.rotation.y = p.tourne; o.position.set(p.x, h, p.z); o.name = 'fossile-' + p.id; objets.add(o); }      // chacun à part : hors de vue, il n'est pas dessiné
      G.mat = pose(p); const y0 = h, y1 = h + Hv, X = l / 2 - .01, Z = d / 2 - .01, c = '#2c2c2a', c2 = '#383429'; G.quad([-X, y0, Z], [X, y0, Z], [X, y1, Z], [-X, y1, Z], '#141312', c); G.quad([-X, y1, Z], [X, y1, Z], [X, y1, -Z], [-X, y1, -Z], c); G.quad([-X * .55, y0, Z + .002], [-X * .3, y0, Z + .002], [X * .12, y1, Z + .002], [-X * .13, y1, Z + .002], '#000000', c2);
      taches.push([p.x, p.z, 1.05, -1]);
    }
    F.mat = null;
    // le cordon rouge autour du socle
    for (let k = 0; k < 16; k++) { const q = a => [cos(a) * 8.1, sin(a) * 4.4], a0 = TAU * k / 16, a1 = TAU * (k + 1) / 16, [x, z] = q(a0), pts = []; F.tube([[x, 0, z], [x, .03, z], [x, .05, z], [x, .95, z]], [.17, .16, .03, .025], 8, '#c79a4a'); F.boule(x, .98, z, .05, .05, .05, '#e6c06a', 6, 4); for (let j = 0; j <= 6; j++) { const t = j / 6, [u, w] = q(a0 + (a1 - a0) * t); pts.push([u, .9 - .28 * sin(PI * t), w]); } F.tube(pts, pts.map(() => .028), 5, '#9a2f28', false); }
    // des bancs, plus loin
    for (let k = 0; k < 6; k++) { const a = TAU * k / 6 + .02, x = cos(a) * 25, z = sin(a) * 25; F.mat = new THREE.Matrix4().makeRotationY(PI / 2 - a).setPosition(x, 0, z); F.boite(0, .4, 0, 2, .09, .55, '#8d5a36', '#a8703f'); for (const s of [-.8, .8]) F.boite(s, 0, 0, .12, .4, .46, '#4a3020'); taches.push([x, z, 1.1, -1]); }
    F.mat = null; const m = new THREE.Mesh(F.geo(), bois); m.name = 'vitrines'; objets.add(m);
    const v = new THREE.Mesh(G.geo(), new THREE.MeshBasicMaterial({ vertexColors: true, transparent: true, depthWrite: false, blending: THREE.AdditiveBlending, side: THREE.DoubleSide, toneMapped: false })); v.renderOrder = 5; objets.add(v);
  }
  {                                            // les étiquettes et quatre grands panneaux, sur une seule image
    const cv = document.createElement('canvas'); cv.width = 1024; cv.height = 512; const x = cv.getContext('2d'), P = [], I = [], U = [], police = '"Baloo 2", system-ui, sans-serif', PER = [['Trias', '#8a4f9a', '252'], ['Jurassique', '#2f8fb0', '201'], ['Crétacé', '#5f9a3a', '145']];
    const tex = new THREE.CanvasTexture(cv); tex.colorSpace = THREE.SRGBColorSpace; tex.anisotropy = 4;
    const plaque = (mat, l, h, [u, v, w, k]) => { const b = P.length / 3; for (const [i, j] of [[0, 0], [1, 0], [1, 1], [0, 1]]) { const q = new V3((i - .5) * l, j * h, 0).applyMatrix4(mat); P.push(q.x, q.y, q.z); U.push((u + i * w) / 1024, 1 - (v + (1 - j) * k) / 512); } I.push(b, b + 1, b + 2, b, b + 2, b + 3); };
    places.forEach((p, i) => plaque(new THREE.Matrix4().makeRotationY(p.tourne).setPosition(p.x, 0, p.z).multiply(new THREE.Matrix4().makeTranslation(0, p.haut - .35, .322)), .62, .155, [(i % 2) * 256, floor(i / 2) * 64, 256, 64]));
    for (let k = 0; k < 4; k++) { const a = angleDe(0) + TAU / 12 + k * PI / 2 + (k % 2 ? TAU / 12 : 0); plaque(new THREE.Matrix4().makeRotationY(-PI / 2 - a).setPosition(cos(a) * 27.4, .9, sin(a) * 27.4), 3.4, 2.55, [k % 2 ? 512 : 0, 192, 426, 320]); }
    const ecris = () => {
      x.fillStyle = '#f7ecd4'; x.fillRect(0, 0, 1024, 512); x.textAlign = 'center'; x.textBaseline = 'middle'; places.forEach((p, i) => { const X = (i % 2) * 256, Y = floor(i / 2) * 64; x.strokeStyle = '#b98a3a'; x.lineWidth = 4; x.strokeRect(X + 4, Y + 4, 248, 56); x.fillStyle = '#3a2618'; let t = 30; do x.font = `700 ${t--}px ${police}`; while (x.measureText(p.nom).width > 226); x.fillText(p.nom, X + 128, Y + 34); });
      for (const X of [0, 512]) { x.fillStyle = '#3f2c20'; x.fillRect(X, 192, 426, 320); x.fillStyle = '#f7ecd4'; x.fillRect(X + 10, 202, 406, 300); x.fillStyle = '#7a3f22'; x.font = `800 38px ${police}`; x.fillText(X ? 'Les couches' : 'Le temps des dinosaures', X + 213, 236, 390); }
      PER.forEach(([n, c, a], i) => { const X = 30 + i * 124; x.fillStyle = c; x.fillRect(X, 300, 118, 90); x.fillStyle = '#fff'; x.font = `800 25px ${police}`; x.fillText(n, X + 59, 345, 110); x.fillStyle = '#3a2618'; x.font = `700 24px ${police}`; x.fillText(a, X + 6, 412); }); x.fillText('66', 402, 412); x.font = `600 22px ${police}`; x.fillText('millions d’années avant nous', 213, 458);
      ['#e3c58c', '#c98f52', '#9c5a3a', '#6d6a72'].forEach((c, i) => { x.fillStyle = c; x.beginPath(); x.moveTo(542, 268 + i * 52); for (let j = 0; j <= 12; j++) x.lineTo(542 + j * 20, 268 + i * 52 + sin(j * .8 + i) * 6); x.lineTo(782, 490); x.lineTo(542, 490); x.fill(); }); x.fillStyle = '#3a2618'; x.font = `700 23px ${police}`; x.fillText('récent', 852, 288); x.fillText('ancien', 852, 466); x.fillRect(849, 312, 6, 120); x.beginPath(); x.moveTo(838, 428); x.lineTo(866, 428); x.lineTo(852, 448); x.fill();
      tex.needsUpdate = true;
    };
    ecris(); if (document.fonts) document.fonts.load('700 30px "Baloo 2"').then(ecris, () => {});
    const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); g.setAttribute('uv', new THREE.Float32BufferAttribute(U, 2)); g.setIndex(I); g.computeVertexNormals(); objets.add(new THREE.Mesh(g, new THREE.MeshLambertMaterial({ map: tex, side: THREE.DoubleSide })));
  }

  let foule = null, debut4 = 0, peu = false;      // au niveau le plus léger : les quatre visiteurs du premier rang seulement
  // ---------------------------------------------------------------- les visiteurs : de toutes sortes, tous dans un seul maillage que la carte graphique fait marcher
  const GENS = [                               // anneau (rayon, sens), place, taille, peau, cheveux, haut, bas, plus
    { r: 10, s: 1, a: .2, t: 1.72, peau: '#8d5a3a', chev: '#1c1614', haut: '#2f8f96', bas: '#33405e' }, { r: 10, s: 1, a: .36, t: 1.14, peau: '#9a6644', chev: '#1c1614', haut: '#f0b842', bas: '#7a3b52', sac: '#d8563c' },
    { r: 10, s: 1, a: 2.5, t: 1.36, peau: '#f0c6a0', chev: '#8a4a24', haut: '#5f9a3a', bas: '#3a3a4a', roues: 1 }, { r: 10, s: 1, a: 4.4, t: 1.6, peau: '#f3d0b0', chev: '#e6e2dc', haut: '#8a4f9a', bas: '#55504c', canne: '#6a4428' },
    { r: 17.5, s: -1, a: .9, t: 1.66, peau: '#c98f62', chev: '#b4472f', haut: '#c2573a', bas: '#c2573a', voile: 1 }, { r: 17.5, s: -1, a: 1.02, t: 1.05, peau: '#c98f62', chev: '#2a1a14', haut: '#3f9ae0', bas: '#e8d8b8' },
    { r: 17.5, s: -1, a: 3.1, t: 1.8, peau: '#f3caa4', chev: '#3a2a20', haut: '#3a4a6a', bas: '#2c2c34', canne: '#ffffff' }, { r: 17.5, s: -1, a: 5, t: 1.7, peau: '#e6b98c', chev: '#17140f', haut: '#e8e0d0', bas: '#4a6a4a', sac: '#e8863c' }
  ], nG = GENS.length;
  const uG = { ou: { value: GENS.map(() => new THREE.Vector4()) }, pas: { value: GENS.map(() => new THREE.Vector2()) } };
  {
    const F = new Forme();
    GENS.forEach((g, i) => {                   // dessiné à 1 de haut, tourné vers +x ; g = [visiteur, balancement, hauteur de l'articulation]
      const petit = g.t < 1.2, tete = petit ? .15 : .115, e = g.t, m = new THREE.Matrix4().makeScale(e, e, e), corps = [i, 0, 0], assis = g.roues; F.mat = m; F.g = corps;
      const hanche = assis ? .42 : .43, epaule = assis ? .72 : .76, yT = epaule + tete + .03;
      for (const s of [-1, 1]) {
        if (assis) { F.tube([[0, hanche, s * .055], [.2, hanche, s * .055], [.23, .16, s * .055]], [.055, .05, .035], 6, g.bas); F.boule(.27, .12, s * .055, .07, .035, .04, '#3a2c28', 6, 4); F.tube([[0, epaule - .04, s * .12], [.03, .55, s * .16], [.1, .5, s * .17]], [.038, .034, .028], 6, j => C(j < 2 ? g.haut : g.peau)); }
        else {
          F.g = [i, s * .5, hanche]; F.tube([[0, hanche + .02, s * .055], [0, .22, s * .055], [0, .05, s * .055]], [.06, .048, .036], 6, g.voile ? '#7a3524' : g.bas); F.boule(.025, .03, s * .055, .07, .034, .042, '#3a2c28', 6, 4);
          F.g = g.canne && s === 1 ? corps : [i, -s * .45, epaule]; F.tube(g.canne && s === 1 ? [[0, epaule - .02, .13], [.05, .58, .17], [.15, .5, .16]] : [[0, epaule - .02, s * .13], [0, .6, s * .165], [.02, .47, s * .165]], [.038, .034, .026], 6, j => C(j < 2 ? g.haut : g.peau)); F.boule(g.canne && s === 1 ? .16 : .025, g.canne && s === 1 ? .49 : .455, s * .163, .03, .03, .03, g.peau, 6, 4); F.g = corps;
        }
      }
      F.tube([[0, hanche - (g.voile ? .28 : .02), 0], [0, hanche + .1, 0], [0, epaule - .04, 0], [0, epaule + .03, 0]], [[g.voile ? .15 : .1, .1], [.12, .1], [.13, .085], [.05, .045]], 9, j => C(g.haut)); F.tube([[0, epaule, 0], [0, epaule + .06, 0]], [.04, .04], 6, g.peau, false);
      F.boule(0, yT, 0, tete * .95, tete, tete * .95, g.peau, 10, 8); F.boule(-.014, yT + tete * .17, 0, tete * 1.06, tete * .98, tete * 1.06, g.chev, 10, 6);
      if (g.voile) F.tube([[-.02, yT - tete * .2, 0], [-.02, epaule - .02, 0], [-.02, epaule - .1, 0]], [tete * .98, .13, .16], 9, g.chev); for (const s of [-1, 1]) F.boule(tete * .93, yT - tete * .02, s * tete * .36, .012, .017, .012, '#1a1210', 5, 4); F.boule(tete * .96, yT - tete * .2, 0, .014, .012, .014, mel(g.peau, '#a04a30', .25), 5, 4);
      if (g.sac) F.boule(-.13, .6, 0, .07, .11, .09, g.sac, 8, 6);
      if (g.canne) F.tube([[.16, .5, .163], [g.canne === '#ffffff' ? .42 : .17, .01, .163]], [.011, .009], 5, g.canne);
      if (assis) { for (const s of [-1, 1]) { const c = []; for (let k = 0; k <= 14; k++) c.push([-.02 + .24 * cos(TAU * k / 14), .245 + .24 * sin(TAU * k / 14), s * .19]); F.tube(c, c.map(() => .015), 5, '#2a2a30', false); for (let k = 0; k < 4; k++) F.tube([[-.02 + .23 * cos(PI * k / 4), .245 + .23 * sin(PI * k / 4), s * .19], [-.02 - .23 * cos(PI * k / 4), .245 - .23 * sin(PI * k / 4), s * .19]], [.005, .005], 3, '#b8bcc4', false); F.boule(.26, .06, s * .13, .055, .055, .02, '#2a2a30', 8, 5); } F.boite(-.01, .35, 0, .3, .035, .32, '#3a5a9a'); F.boite(-.15, .36, 0, .03, .34, .32, '#3a5a9a'); }
      taches.push([0, 0, .34 * (assis ? 1.4 : 1), i]);
    });
    const bouge = (m, cle) => { m.customProgramCacheKey = () => cle; m.onBeforeCompile = s => { s.uniforms.uOu = uG.ou; s.uniforms.uPas = uG.pas;
      s.vertexShader = s.vertexShader.replace('#include <common>', `#include <common>\nattribute vec3 gens; uniform vec4 uOu[${nG}]; uniform vec2 uPas[${nG}]; vec3 tourneG(vec3 p, float a) { float c = cos(a), s = sin(a); return vec3(c * p.x + s * p.z, p.y, -s * p.x + c * p.z); }`)
        .replace('#include <beginnormal_vertex>', '#include <beginnormal_vertex>\n if (gens.x > -.5) objectNormal = tourneG(objectNormal, uOu[int(gens.x + .5)].z);')
        .replace('#include <begin_vertex>', `#include <begin_vertex>\n if (gens.x > -.5) { int k = int(gens.x + .5); vec4 o = uOu[k]; vec2 q = uPas[k]; float a = sin(q.x) * q.y * gens.y;
  if (gens.y != 0.0) { float t = gens.z, dy = transformed.y - t; transformed.x += -sin(a) * dy; transformed.y = t + cos(a) * dy; } transformed.y += abs(cos(q.x)) * .025 * q.y; transformed = tourneG(transformed, o.z); transformed.xz += o.xy; }`); }; return m; };
    const g = F.geo('gens'), hauts = GENS.map(q => q.t);
    // l'articulation est donnée pour une personne de 1 m : on la remet à sa taille
    { const A = g.attributes.gens; for (let i = 0; i < A.count; i++) A.setZ(i, A.getZ(i) * hauts[A.getX(i)]); }
    const m = new THREE.Mesh(g, bouge(lambert(), 'gensMusee')); m.frustumCulled = false; m.raycast = () => {}; m.name = 'visiteurs'; objets.add(m); foule = m; debut4 = g.index.array.findIndex(k => g.attributes.gens.getX(k) > 3);
    const O = new Forme(); for (const [x, z, r, q] of taches) { O.g = [q, 0, 0]; const c = O.som(x, .02, z, '#ffffff'); for (let k = 0; k <= 12; k++) O.som(x + r * cos(TAU * k / 12), .02, z + r * sin(TAU * k / 12), '#000000'); for (let k = 1; k <= 12; k++) O.i.push(c, c + k + 1, c + k); }
    const om = new THREE.MeshBasicMaterial({ vertexColors: true, transparent: true, depthWrite: false, side: THREE.DoubleSide, toneMapped: false, blending: THREE.CustomBlending, blendEquation: THREE.AddEquation, blendSrc: THREE.ZeroFactor, blendDst: THREE.OneMinusSrcColorFactor, blendSrcAlpha: THREE.ZeroFactor, blendDstAlpha: THREE.OneFactor, color: 0x999999 });      // assombrit le sol : plus le sommet est clair, plus l'ombre est forte
    const mo = new THREE.Mesh(O.geo('gens'), bouge(om, 'ombresMusee')); mo.frustumCulled = false; mo.renderOrder = 2; mo.raycast = () => {}; objets.add(mo);
  }

  // ---------------------------------------------------------------- la vie de la salle
  let temps = 20; const w = new V3();
  /** Chacun marche un moment autour de la salle, puis s'arrête et regarde le squelette. Sur un même anneau tout le monde avance pareil : personne ne se rentre dedans. */
  function place(cam) {
    const CY = 17, MA = 10;
    GENS.forEach((g, i) => {
      const t = temps + (g.r > 14 ? 6 : 0), n = floor(t / CY), q = t - n * CY, k = min(q, MA), marche = doux(q / .8) * (1 - doux((q - MA + .8) / .8)), av = n * MA + k, a = g.a + g.s * av * .85 / g.r, x = cos(a) * g.r, z = sin(a) * g.r;
      const long = -a - g.s * PI / 2, vers = PI - a; let d = vers - long; d = Math.atan2(sin(d), cos(d)); const o = uG.ou.value[i]; o.set(x, z, long + d * (1 - doux(q / .8) * (1 - doux((q - MA) / 1))), 1);
      if (peu && i > 3) o.x += 900;
      if (cam && hypot(cam.position.x - x, cam.position.z - z) < 2.6 && cam.position.y < 3) o.x += 900;      // jamais dans l'œil de la caméra
      uG.pas.value[i].set(av * .85 / (g.t * .42) * PI * .5 + i, g.roues ? 0 : marche);
    });
  }
  place();
  function anime(dt, cam) { if (calme) return false; temps += dt; uP.t.value += dt; place(cam); return true; }
  const mats = [mur, vitre, salle.userData.sol];
  function fond(m, change) { for (const x of mats) { x.opacity = 1 - m; if (change) { x.alphaHash = m > 0 && m < 1; x.needsUpdate = true; } } rais.opacity = 1 - m; uP.a.value = 1 - m; salle.visible = m < 1; }
  function detail(x) { if (peu !== !x) { peu = !x; foule.geometry.setDrawRange(0, peu ? debut4 : Infinity); place(); } uSol.reflet.value = x > 0 ? 1 : 0; poussiere.visible = salle.userData.rais.visible = x > 0; }
  /** Une petite image du fossile d'une vitrine, pour son bouton : le jeu la dessine avec sa propre toile. */
  function fossile(id) { const F = new Forme(); FOSSILES[id](F); return new THREE.Mesh(F.geo(), bois); }
  return { salle, objets, places, anime, fond, detail, fossile };
}
