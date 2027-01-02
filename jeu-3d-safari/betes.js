// Le grand safari, les animaux de près : leur peau (pelage, rides, écailles, rayures et taches nettes), leurs yeux, leurs poils.
// Rien à télécharger pour cela : tout est peint par la carte graphique ou semé ici, à partir du modèle. L'atelier (outils/planche.html, outils/images.js) s'en sert aussi.
//   const B = creeBetes(THREE, N, { calme });      N : la nature (../joueurs/nature3d.js)
//   const h = B.habille(id, peau, os);              change la matière de la peau, pose les yeux, sème les poils ; os : { nom: THREE.Bone }
//   h.souffle(x), h.paupiere(k)                    de combien les flancs gonflent (en mètres du modèle), et l'œil : 0 ouvert, 1 fermé
//   B.detail(niveau)                               moins de poils quand la tablette peine
// Dans le modèle, la quatrième couleur d'un sommet dit sa matière (1 le pelage, 0 la truffe, l'ongle) ; « uv » donne la rayure (zèbre) ou la part de tache (girafe, jaguar, phoque).

/** genre : la matière ; grain : la taille du détail (mètres) ; iris, œil : prunelle [largeur, hauteur], paupière haute au repos ; poils : [nombre, longueur, largeur, ce qui les couche, relief] */
const ESPECES = {
  lion: { genre: 'poil', grain: 1, iris: '#d9992e', fond: '#8a5414', prunelle: [.36, .36], lourde: .34, poils: { n: 1500, long: .15, large: .034, ou: 'criniere' } },
  zebre: { genre: 'raie', grain: 1, iris: '#3a2416', fond: '#1c100a', prunelle: [.62, .42], lourde: .52, paupiere: '#332a26' },
  girafe: { genre: 'tache', grain: 1.6, iris: '#3a2416', fond: '#1a0e08', prunelle: [.62, .42], lourde: .4, cils: 1, paupiere: '#8a6240' },
  elephant: { genre: 'ride', grain: 1, iris: '#8a5a26', fond: '#4a2c10', prunelle: [.42, .42], lourde: .50, cils: 1 },
  elephanteau: { genre: 'ride', grain: .42, iris: '#6a4420', fond: '#3a220c', prunelle: [.46, .46], lourde: .45, cils: 1, poils: { n: 520, long: .030, large: .0045, ou: 'duvet' } },
  jaguar: { genre: 'rosette', grain: .8, iris: '#e0b432', fond: '#8a7a1c', prunelle: [.34, .34], lourde: .56, bord: '#120c0a', paupiere: '#3a2414' },
  toucan: { genre: 'plume', grain: .25, iris: '#5a4028', fond: '#1c120c', prunelle: [.5, .5], lourde: .9, bord: '#2a4a9a', paupiere: '#3a6ed0' },
  capucin: { genre: 'poil', grain: .4, iris: '#7a4a1c', fond: '#3a200c', prunelle: [.46, .46], lourde: .62, paupiere: '#b98a6c', poils: { n: 3200, long: .023, large: .0062, ventre: .45, couche: .55, ou: 'calotte' } },
  caiman: { genre: 'ecaille', grain: .055, plein: 1, iris: '#c8b23c', fond: '#7a7420', prunelle: [.13, .62], lourde: .45 },
  ours: { genre: 'poil', grain: 1.3, iris: '#3a2416', fond: '#150c08', prunelle: [.55, .55], lourde: .45, bord: '#1c1614', paupiere: '#8d857c', poils: { n: 1900, long: .085, large: .04, clair: .55 } },
  ourson: { genre: 'poil', grain: .6, iris: '#3a2416', fond: '#150c08', prunelle: [.58, .58], lourde: .55, bord: '#1c1614', paupiere: '#8d857c', poils: { n: 1500, long: .040, large: .019, clair: .55 } },
  phoque: { genre: 'anneau', grain: .5, plein: 1, iris: '#2a1a12', fond: '#0c0706', prunelle: [.7, .7], lourde: .75, bord: '#1a1816' },
  renard: { genre: 'poil', grain: .42, plein: 1, iris: '#a8742c', fond: '#4a2c10', prunelle: [.26, .5], lourde: .58, bord: '#1c1614', paupiere: '#d2cbc2', poils: { n: 1900, long: .034, large: .014, clair: .8 } },
  dromadaire: { genre: 'poil', grain: 1.2, iris: '#3a2414', fond: '#1a0e08', prunelle: [.66, .4], lourde: .36, cils: 1, paupiere: '#8a5e34', poils: { n: 900, long: .085, large: .036, ou: 'laine' } },
  fennec: { genre: 'poil', grain: .34, plein: 1, iris: '#5a3616', fond: '#241206', prunelle: [.3, .52], lourde: .6, bord: '#241610', poils: { n: 1600, long: .016, large: .0072, ventre: .5 } },
  vipere: { genre: 'serpent', grain: .0085, plein: 1, iris: '#cfa456', fond: '#8a6430', prunelle: [.12, .7], lourde: 1.1, sansPaupiere: 1 }      // un serpent n'a pas de paupières : il ne cligne jamais
};

// Des cellules irrégulières (taches, rosettes, anneaux) : la distance aux deux germes les plus proches, et un nombre au hasard par cellule. Huit voisins suffisent.
const GLSL_CELLULES = `
vec3 h3B(vec3 p) { p = fract(p * vec3(.1031, .1030, .0973)); p += dot(p, p.yxz + 33.33); return fract((p.xxy + p.yxx) * p.zyx); }
vec4 cellulesB(vec3 q) { vec3 b = floor(q - .5); vec4 r = vec4(9.0, 9.0, 0.0, 0.0); for (int i = 0; i < 8; i++) { vec3 c = b + vec3(float(i & 1), float((i >> 1) & 1), float(i >> 2)); vec3 h = h3B(c + 57.0); vec3 e = q - c - .16 - h * .68; float d = dot(e, e); if (d < r.x) { r.y = r.x; r.x = d; r.z = h.x; r.w = atan(e.y, e.x + e.z * .3); } else r.y = min(r.y, d); } return vec4(sqrt(r.xy), r.zw); }
`;
const GLSL_CELLULES2 = `
vec4 cellules2B(vec2 q, float g) { vec2 b = floor(q - .5); vec4 r = vec4(9.0, 9.0, 0.0, 0.0); for (int i = 0; i < 4; i++) { vec2 c = b + vec2(float(i & 1), float(i >> 1)); vec3 h = h3B(vec3(c + 57.0, g)); vec2 e = q - c - .2 - h.xy * .6; float d = dot(e, e); if (d < r.x) { r.y = r.x; r.x = d; r.z = h.z; r.w = atan(e.y, e.x); } else r.y = min(r.y, d); } return vec4(sqrt(r.xy), r.zw); }
`;
const MOTIFS = {
  raie: `float rB = sin(vUvB.x), lB = fwidth(vUvB.x) * .8; float kB = smoothstep(-lB, lB, rB + .02 + (texture2D(nBruit, vRepos.xy * 1.7).g - .5) * .55) * vUvB.y; diffuseColor.rgb = mix(diffuseColor.rgb, vec3(.012, .009, .008), kB);`,
  tache: `{ float z = vRepos.y - 3.0, z3; vec2 e = vec2(vRepos.x - .2 - max(z, 0.0) * .62, vRepos.z); if (z > 0.0) { float t = .34 * exp(-.41 * z); z3 = (1.0 / t - 1.0 / .34) / .41; e /= t; } else { float t = .34 * exp(.36 * z); z3 = -(1.0 / t - 1.0 / .34) / .36; e /= t; }
    vec4 c = cellulesB(vec3(e.x, z3, e.y) * 1.02 + (texture2D(nBruit, vRepos.xy * .9).rgb - .5) * .35); float b = c.y - c.x, l = fwidth(b) + .02; float k = smoothstep(.13 - l, .13 + l, b) * vUvB.y; diffuseColor.rgb = mix(diffuseColor.rgb, mix(vec3(.30, .095, .026), vec3(.19, .055, .018), c.z) * (1.12 - .4 * smoothstep(0.0, .5, c.x)), k); }`,
  rosette: `{ float ex = max(vRepos.x - .95, 0.0), ey = max(.5 - vRepos.y, 0.0), t = .105 * exp(-1.5 * ex - .9 * ey); vec3 q = vec3(vRepos.x < .95 ? vRepos.x / .105 : 8.05 + (1.0 / (.105 * exp(-1.5 * ex)) - 1.0 / .105) / 1.5, vRepos.y > .5 ? vRepos.y / t : .5 / t - (1.0 / (.105 * exp(-.9 * ey)) - 1.0 / .105) / .9, vRepos.z / t);
    if (vUvB.x > .3) { q.z = abs(q.z); vec4 c = cellules2B(vec2(q.x + q.z * .45, q.y - q.z * .9), vRepos.z > 0.0 ? 3.0 : 11.0); float l = min(fwidth(c.x), .2) + .015, g = texture2D(nBruit, vRepos.xy * 5.0).g - .5, r = c.x + g * .14;
      float an = smoothstep(.27 - l, .27 + l, r) * (1.0 - smoothstep(.45 - l, .45 + l, r)) * smoothstep(-.9, -.7, sin(c.w * 4.0 + c.z * 20.0)) * smoothstep(.0, .06, c.y - c.x), pt = (1.0 - smoothstep(.07 - l, .07 + l, r)) * step(.4, c.z), f = smoothstep(.45, .7, vUvB.x) * vUvB.y;
      diffuseColor.rgb = mix(diffuseColor.rgb, diffuseColor.rgb * vec3(.82, .62, .42), (1.0 - smoothstep(.26, .38, r)) * f); diffuseColor.rgb = mix(diffuseColor.rgb, vec3(.010, .007, .005), max(an, pt) * f); }
    if (vUvB.x < .7) { vec4 c = cellulesB(vRepos / mix(.047, .066, smoothstep(.55, .3, vRepos.y))); float l = min(fwidth(c.x), .2) + .02, r = c.x + (texture2D(nBruit, vRepos.xy * 5.0).g - .5) * .12, g = .25 + .1 * c.z; diffuseColor.rgb = mix(diffuseColor.rgb, vec3(.010, .007, .005), (1.0 - smoothstep(g - l, g + l, r)) * (1.0 - smoothstep(.3, .55, vUvB.x)) * vUvB.y); } }`,      // des points ronds sur la tête, le cou et les pattes
  // le serpent : des taches brunes en travers du dos, écaille par écaille (vUvB : le tour du corps en demi-écailles, puis la longueur)
  serpent: `vec2 gS = vec2(vUvB.x + vUvB.y, vUvB.x - vUvB.y) * .5, cS = floor(gS) + .5; float uS = cS.x + cS.y, vS = cS.x - cS.y, hS = fract(sin(dot(cS, vec2(12.99, 78.23))) * 437.5), dS = abs(uS - 16.0);
    { float k = smoothstep(.05, .5, sin(vS * .62 + sin(vS * .13) * 1.4) * 1.1 - .1 + (hS - .5) * .7) * (1.0 - smoothstep(3.6, 5.2, dS + hS)), f = (1.0 - smoothstep(.6, 1.6, abs(dS - 8.6))) * step(.35, sin(vS * .62 + 2.4)); diffuseColor.rgb = mix(diffuseColor.rgb, vec3(.215, .108, .040), max(k * .8, f * .45) * vColor.a * smoothstep(.262, .235, vRepos.x)); }`,
  anneau: `{ vec4 c = cellulesB(vRepos / .125 + (texture2D(nBruit, vRepos.xy * 2.0).rgb - .5) * .5); float l = fwidth(c.x) + .03, r = c.x; float an = smoothstep(.2 - l, .2 + l, r) * (1.0 - smoothstep(.33 - l, .33 + l, r)); diffuseColor.rgb = mix(diffuseColor.rgb, vec3(.52, .55, .55), an * vUvB.y * .8); diffuseColor.rgb *= 1.0 - .3 * (1.0 - smoothstep(.1, .22, r)) * vUvB.y; }`
};
// Le relief : une hauteur, dont la pente tourne la lumière. triB : une texture posée sur les trois faces du modèle au repos, elle ne glisse donc pas quand l'animal bouge.
const GLSL_RELIEF = `
vec4 triB(vec3 q, vec3 a, vec2 e) { return texture2D(nBruit, q.zy * e.xy) * a.x + texture2D(nBruit, q.xz * e.yx) * a.y + texture2D(nBruit, q.xy * e.yx) * a.z; }
vec3 bosseB(vec3 n, float h, float f) { vec3 p = -vViewPosition, x = dFdx(p), y = dFdy(p), a = cross(y, n), b = cross(n, x); float d = dot(x, a); d = abs(d) < 1e-9 ? 1e-9 : d; vec3 g = sign(d) * (dFdx(h) * a + dFdy(h) * b); return normalize(abs(d) * n - g * f); }
`;
const E_LOSANGE = g => +g < .02 ? 'vec2 gB = vec2(sB.x + sB.y, sB.x - sB.y) * .7;' : 'vec2 gB = vec2(sB.x + .5 * mod(floor(sB.y), 2.0), sB.y);';      // en losanges chez le serpent, en rangs sur le dos du caïman
const RELIEFS = {
  // le poil : des stries fines couchées vers l'arrière sur le tronc, vers le bas sur les pattes ; un fond plus sombre entre les mèches
  poil: g => `vec3 qB = vRepos / ${g}; float jB = smoothstep(.62, .42, vRepos.y * uTailleB); vec4 p1 = mix(triB(qB, aB, vec2(3.2, .55)), triB(qB, aB, vec2(.55, 3.2)), jB), p2 = mix(triB(qB * 2.7, aB, vec2(3.2, .5)), triB(qB * 2.7, aB, vec2(.5, 3.2)), jB);
    hB = (p1.b * .6 + p2.b * .4) * vColor.a; creuxB = mix(1.0, .84 + .32 * hB, vColor.a); forceB = .010 * ${g};`,
  // la peau d'éléphant : un réseau de crevasses, de grands plis en travers de la trompe et des pattes
  ride: g => { const u = g === '1.00' ? '1.0' : '.34'; return `vec3 qB = vRepos / ${u}; vec4 p1 = triB(qB * .9, aB, vec2(1.0)), p2 = triB(qB * 2.6, aB, vec2(1.1, .8)); float r1 = qB.y * 40.0 + (qB.x + qB.z) * 17.0 + p1.r * 9.0 + p2.r * 1.2, r2 = qB.y * 31.0 - (qB.x - qB.z) * 21.0 + p1.g * 9.0; float cB = ((1.0 - pow(abs(sin(r1)), .55)) * (.35 + p2.g * .8) * (1.0 - smoothstep(.5, 1.7, fwidth(r1))) + (1.0 - pow(abs(sin(r2)), .55)) * (.95 - p2.g * .7) * (1.0 - smoothstep(.5, 1.7, fwidth(r2)))) * .62;
    float trB = smoothstep(2.0, 2.2, qB.x) * smoothstep(2.75, 2.35, qB.y), paB = smoothstep(1.35, .8, qB.y) * (1.0 - trB), ligneB = qB.y * mix(24.0, 38.0, trB) + p1.r * 5.0, plB = (1.0 - pow(abs(sin(ligneB)), .6)) * (1.0 - smoothstep(.6, 1.8, fwidth(ligneB)));
    float fB = plB * max(trB * .8, paB * .35); cB *= 1.0 - max(trB, paB * .5); hB = -min(1.0, cB * .7 + fB) * vColor.a; creuxB = (1.0 - .40 * min(1.0, cB + fB) * vColor.a) * (.93 + .14 * p1.r); forceB = .008 * ${g};`; },
  // des écailles en quinconce, chacune un peu bombée, plus grandes sur le dos du caïman
  ecaille: g => `vec2 sB = aB.y > .55 ? vRepos.xz : (aB.x > .6 ? vRepos.zy : vRepos.xy); sB /= ${g}; sB.y *= 1.35; ${E_LOSANGE(g)} vec2 fB = fract(gB) - .5; float dB = max(abs(fB.x) * 1.05, abs(fB.y)); float lB = fwidth(sB.x) + fwidth(sB.y), vuB = 1.0 - smoothstep(.35, 1.1, lB);
    hB = (1.0 - smoothstep(.18, .5, dB)) * vuB; creuxB = 1.0 - .38 * smoothstep(.36, .5, dB) * vuB; creuxB *= .9 + .22 * fract(sin(dot(floor(gB), vec2(12.99, 78.23))) * 437.5) * vuB; forceB = .07 * ${g};${+g > .02 ? ' float tC = smoothstep(.86, .96, vRepos.x); if (tC > 0.0) { vec4 cC = cellulesB(vRepos / vec3(.040, .036, .030) + (texture2D(nBruit, vRepos.xz * 3.0).rgb - .5) * .4); float bC = cC.y - cC.x, vC = 1.0 - smoothstep(.4, 1.3, fwidth(cC.x) * 3.0); hB = mix(hB, smoothstep(.0, .35, bC) * vC * .6, tC); creuxB = mix(creuxB, (1.0 - .24 * (1.0 - smoothstep(.02, .14, bC)) * vC) * (.92 + .16 * cC.z), tC); }' : ''}`,      // sur la tête, des plaques irrégulières et presque plates
  // les plumes : des tuiles arrondies, en quinconce, couchées de la tête vers la queue ; chacune se relève à son bout, bordé d'un liseré clair, et porte des barbes fines
  plume: g => `float sP = dot(vRepos.xy, vec2(-.75, -.66)) / .0145, tP = mix(dot(vRepos.xy, vec2(.66, -.75)), vRepos.z, smoothstep(.46, .54, aB.x + aB.y)) / .0165, R = floor(sP) - 1.0; vec2 uvP = vec2(fract(tP + .5 * mod(R, 2.0)) - .5, (sP - R) / 1.75); float bP = 1.0 - 1.5 * uvP.x * uvP.x, kP = uvP.y / bP;
    if (kP > 1.0) { R += 1.0; uvP = vec2(fract(tP + .5 * mod(R, 2.0)) - .5, (sP - R) / 1.75); bP = 1.0 - 1.5 * uvP.x * uvP.x; kP = uvP.y / bP; }
    float vuB = (1.0 - smoothstep(.25, .8, fwidth(sP) + fwidth(tP))) * step(.9, vColor.a), noP = 1.0 - smoothstep(.05, .3, diffuseColor.g), baP = sin((abs(uvP.x) * 2.2 - uvP.y) * 60.0) * (1.0 - smoothstep(.4, 1.4, fwidth(tP) * 130.0)); hB = smoothstep(.5, .8, kP) * (1.0 - smoothstep(.84, 1.0, kP)) * smoothstep(.571, .72, uvP.y) * vuB; creuxB = 1.0 + (mix(.16, .9, noP) * smoothstep(.45, .95, kP) - mix(.16, .3, noP) * smoothstep(.55, .15, uvP.y) + baP * .05) * vuB; diffuseColor.rgb += vec3(.010, .011, .020) * noP * smoothstep(.6, .97, kP) * vuB; forceB = .0022;`,
  serpent: g => `vec2 fS = fract(gS) - .5; float dB = max(abs(fS.x), abs(fS.y)), vuB = (1.0 - smoothstep(.3, .9, fwidth(gS.x) + fwidth(gS.y))) * vColor.a, veS = smoothstep(11.4, 12.2, dS), laS = fract(vUvB.y * .5), car = 1.0 - smoothstep(.0, .13, abs(fS.x + fS.y));
    float deS = (1.0 - smoothstep(.20, .5, dB)) * .75 + car * .35 * (1.0 - smoothstep(.3, .5, dB)); hB = mix(deS, laS, veS) * vuB; creuxB = mix(1.0 - .42 * smoothstep(.36, .5, dB) + car * .10, .80 + .24 * smoothstep(.0, .25, laS), veS); creuxB = mix(1.0, creuxB * (.92 + .16 * hS), vuB); forceB = .0009;`,
  lisse: g => `vec4 p2 = triB(vRepos / ${g} * 2.4, aB, vec2(3.0, .5)); hB = p2.b * vColor.a; creuxB = .96 + .08 * p2.b; forceB = .0016;`
};
const DE = { raie: 'poil', tache: 'poil', rosette: 'poil', anneau: 'lisse' };

export function creeBetes(THREE, N, { calme = false } = {}) {
  const V3 = THREE.Vector3, tous = [], rot = new THREE.Matrix4(), rotM = new THREE.Matrix4(); let niveau = 0;
  const lin = c => new THREE.Color(c);

  /** Ajoute nos lignes après celles de la nature (brume, bord clair), qui restent les mêmes pour tout le paysage. */
  function ajoute(m, cle, U, f) { const avant = m.onBeforeCompile, k0 = m.customProgramCacheKey.bind(m); m.customProgramCacheKey = () => k0() + cle; m.onBeforeCompile = (s, r) => { avant.call(m, s, r); Object.assign(s.uniforms, U); f(s); }; m.needsUpdate = true; return m; }
  // les flancs qui respirent : le même geste pour la peau et pour ses poils
  const SOUFFLE = { tete: 'uniform float uSouffleB; uniform vec4 uTroncB;\n', geste: `\n{ vec3 e = (position - uTroncB.xyz) / uTroncB.w; e.y *= 1.6; transformed += vec3(0.0, normal.y * .5, normal.z) * uSouffleB * exp(-dot(e, e) * 2.2); }` };

  function matierePeau(E, U) {
    const seule = E.genre === 'poil', g = seule ? 'uGrainB' : E.grain.toFixed(E.grain < .1 ? 4 : 2), rel = E.genre in RELIEFS ? E.genre : DE[E.genre], motif = MOTIFS[E.genre], brille = { poil: .10, ride: .05, ecaille: .16, serpent: .14, plume: .24, lisse: .55 }[rel];
    const m = N.habille(new THREE.MeshLambertMaterial({ vertexColors: true }), { peau: { finesse: 1.1, force: .16 } });
    U.uGrainB = { value: E.grain };      // tous les pelages unis partagent la même matière : moins à préparer au démarrage
    return ajoute(m, 'B' + E.genre + (seule ? '' : E.grain), U, s => {
      s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\n' + SOUFFLE.tete + (motif ? 'varying vec2 vUvB;' : '')).replace('#include <begin_vertex>', '#include <begin_vertex>' + (motif ? '\nvUvB = uv;' : '') + SOUFFLE.geste);
      let f = s.fragmentShader.replace('#include <common>', '#include <common>\nuniform float uTailleB; uniform float uGrainB; float hB = 0.0, creuxB = 1.0, forceB = 0.0;' + (motif ? 'varying vec2 vUvB;' + '' : '') + (/cellules/.test(motif || '') || E.genre === 'ecaille' ? GLSL_CELLULES + GLSL_CELLULES2 : ''));
      f = f.replace('void main() {', GLSL_RELIEF + 'void main() {');
      f = f.replace('#include <color_fragment>', '#include <color_fragment>\n' + (motif || '') + `
#ifndef SIMPLE_N
  if (vViewPosition.z < 26.0) { vec3 aB = abs(normalize(vNRepos)); aB = aB * aB; aB /= aB.x + aB.y + aB.z; ${RELIEFS[rel](g)} diffuseColor.rgb *= mix(creuxB, 1.0, smoothstep(17.0, 26.0, vViewPosition.z)); }      // plus loin, le relief ne se voit pas : on ne le calcule pas
#endif
`);
      f = f.replace('#include <normal_fragment_maps>', `#include <normal_fragment_maps>
#ifndef SIMPLE_N
  if (vViewPosition.z < 26.0) normal = bosseB(normal, hB, forceB * (1.0 - smoothstep(9.0, 26.0, vViewPosition.z)));
#endif
`);
      // le luisant : un peu sur le poil, beaucoup sur la truffe, l'ongle, la peau mouillée du phoque
      f = f.replace('#include <opaque_fragment>', `#ifndef SIMPLE_N
{ vec3 vB = normalize(vDirN), nM = normalize((vec4(normal, 0.0) * viewMatrix).xyz); float bB = mix(.24, ${brille.toFixed(2)}, vColor.a), cB = max(dot(nM, normalize(nSoleil - vB)), 0.0), rB = pow(1.0 - max(dot(nM, -vB), 0.0), 4.0); outgoingLight += (nLueur * (pow(cB, mix(48.0, ${rel === 'poil' ? '9.0' : '26.0'}, vColor.a)) * .55) + cielN(reflect(vB, nM)) * rB * .35) * bB; }
#endif
#include <opaque_fragment>`);
      s.fragmentShader = f;
    });
  }

  // ---------------------------------------------------------------- les yeux
  const globe = new THREE.SphereGeometry(1, 24, 10, 0, Math.PI * 2, 0, Math.PI * .6); globe.rotateZ(-Math.PI / 2);      // le pôle vers l'avant : la prunelle est lisse ; l'arrière, enfoncé dans la tête, ne se voit jamais
  /** Un œil : le globe, l'iris rayé, la prunelle, le ciel et le soleil qui s'y reflètent, et deux paupières. x : vers où il regarde, y : le haut. */
  function matiereOeil(E, U) {
    const m = N.habille(new THREE.MeshLambertMaterial({ color: 0xffffff }), { peau: { finesse: .01, force: .0 } }), bi = E.plein ? '1.3' : '.72';      // l'iris d'un reptile remplit tout l'œil : pas de blanc
    return ajoute(m, 'Boeil' + (E.plein ? 'p' : 0), U, s => {
      let f = s.fragmentShader.replace('#include <common>', '#include <common>\nuniform vec3 uIris, uFondO, uPeauO, uBordO; uniform vec4 uOeil; uniform vec2 uRegardO; float luitB = 0.0;');
      f = f.replace('#include <color_fragment>', `#include <color_fragment>
  { vec3 o = normalize(vRepos); vec2 q = vec2(o.z, o.y) - uRegardO; float d = length(q), l = fwidth(d) + .01, a = atan(q.y, q.x);
    vec3 c = mix(vec3(.62, .56, .50), vec3(.30, .20, .16), smoothstep(.66, .95, length(o.zy)));
    float ray = texture2D(nBruit, vec2(a * .9, d * .35)).b; vec3 iris = mix(uFondO, uIris, clamp(smoothstep(.72, .22, d) * .75 + ray * .55 - .1, 0.0, 1.0)); iris *= 1.0 - ${E.plein ? '.45 * smoothstep(.6, 1.1, d)' : '.75 * smoothstep(.58, .74, d)'};
    c = mix(c, iris, 1.0 - smoothstep(${bi} - l, ${bi} + l, d));
    float p = length(q / (uOeil.xy * .72)); float lp = fwidth(p) + .04; c = mix(c, vec3(.004), 1.0 - smoothstep(1.0 - lp, 1.0 + lp, p));
    float haut = mix(uOeil.z, -.42, uOeil.w) - o.z * o.z * .55, bas = -.80 + .38 * uOeil.w + o.z * o.z * .5, lo = fwidth(o.y) + .015;      // la fente de l'œil, en amande
    float ferme = max(smoothstep(haut - lo, haut + lo, o.y), smoothstep(bas + lo, bas - lo, o.y)), lisere = max(smoothstep(haut - .16, haut - .03, o.y), smoothstep(bas + .13, bas + .02, o.y));
    c = mix(c, c * .35, smoothstep(haut - .45, haut, o.y));      // l'ombre de la paupière
    c = mix(c, uBordO, lisere); float pli = smoothstep(.0, .10, abs(o.y - haut - .2)); c = mix(c, mix(uBordO, uPeauO, smoothstep(.0, .14, max(o.y - haut, bas - o.y))) * (.72 + .28 * pli), ferme); if (o.x < .05) c = uPeauO * .7;
    diffuseColor.rgb = c; luitB = (1.0 - ferme) * step(.05, o.x); }`);
      f = f.replace('#include <opaque_fragment>', `
  { vec3 vB = normalize(vDirN), nM = normalize((vec4(normal, 0.0) * viewMatrix).xyz), r = reflect(vB, nM); float fr = .05 + .75 * pow(1.0 - max(dot(nM, -vB), 0.0), 4.0); vec3 ciel = cielN(vec3(r.x, abs(r.y), r.z)) * smoothstep(-.12, .18, r.y);
    float s = max(dot(r, nSoleil), 0.0), f1 = smoothstep(.13, .07, length(normal.xy - vec2(-.24, .42))), f2 = smoothstep(.07, .02, length(normal.xy - vec2(.22, -.12)));      // le soleil, et la clarté du ciel qui reste visible de partout
    outgoingLight = outgoingLight * mix(1.0, .8, luitB) + luitB * (ciel * fr + nLueur * smoothstep(.955, .985, s) * 1.1 + vec3(.95, .97, 1.0) * f1 * .85 + ciel * f2 * .35); }
#include <opaque_fragment>`);
      s.fragmentShader = f;
    });
  }
  // de longs cils, pour ceux qui en ont : deux rangs de brins au bord de la paupière haute, qui tombent puis se relèvent
  const cils = (() => { const P = [], n = 13; for (const rang of [0, 1]) for (let i = 0; i < n - rang; i++) { const a = ((i + rang * .5) / (n - 1) - .5) * 1.7, z = Math.sin(a) * .84, y = .40 + rang * .07 - z * z * .5, x = Math.sqrt(Math.max(.05, 1 - y * y - z * z)), L = (rang ? .50 : .68) * (.82 + .18 * Math.cos(i * 2.4)); const pt = (u, w) => [x * 1.01 + u * L * .84, y + .02 + L * (-.42 * u + .62 * u * u), z * (1 + u * .5) + w]; P.push(...pt(0, -.030), ...pt(0, .030), ...pt(.5, -.022), ...pt(.5, -.022), ...pt(0, .030), ...pt(.5, .022), ...pt(.5, -.022), ...pt(.5, .022), ...pt(1, 0)); } const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); g.computeVertexNormals(); return g; })();
  const matCils = N.habille(new THREE.MeshLambertMaterial({ color: 0x120c0a, side: THREE.DoubleSide }));

  // ---------------------------------------------------------------- les poils : des cartes, chacune une mèche d'une dizaine de brins
  let brins = null;
  function textureBrins() {
    if (brins) return brins; const L = 64, H = 64, d = new Uint8Array(L * H * 4), B = []; let g = 7; const al = () => (g = g * 16807 % 2147483647) / 2147483647;
    for (let i = 0; i < 15; i++) { const x = (i + al() * .8) / 15; B.push([.1 + .8 * x, (.5 - x) * .25 + (al() - .5) * .16, (.45 + al() * .3) + .25 * Math.sin(Math.PI * x), .040 + al() * .022]); }      // plus longs au milieu : la mèche finit en pinceau, pas en tuile
    for (let y = 0; y < H; y++) for (let x = 0; x < L; x++) { let a = 0, c = .9; const v = y / (H - 1), u = x / (L - 1); for (const [x0, dx, h, l] of B) { const w = l * (1 - v / h * .85), k = Math.max(0, 1 - Math.abs(u - x0 - dx * v * v) / Math.max(w, .001)); if (v < h && k > a) { a = k; c = .88 + .12 * ((x0 * 37) % 1); } } if (v < .12) a = Math.max(a, 1 - Math.abs(u - .5) * 2.1); const i = (y * L + x) * 4; d[i] = d[i + 1] = d[i + 2] = 255 * c; d[i + 3] = Math.min(255, a * 380); }
    brins = new THREE.DataTexture(d, L, H, THREE.RGBAFormat); brins.magFilter = THREE.LinearFilter; brins.minFilter = THREE.LinearMipmapLinearFilter; brins.generateMipmaps = true; brins.needsUpdate = true; return brins;
  }
  // le bord des mèches est fondu par l'anticrénelage (alphaToCoverage) ; le mélange garde l'opacité de l'image, sinon la page se verrait à travers
  function matierePoils(U) {
    const m = N.habille(new THREE.MeshLambertMaterial({ vertexColors: true, side: THREE.DoubleSide, map: textureBrins(), alphaTest: .34, alphaToCoverage: true, blending: THREE.CustomBlending, blendSrc: THREE.OneFactor, blendDst: THREE.ZeroFactor, blendSrcAlpha: THREE.ZeroFactor, blendDstAlpha: THREE.OneFactor }), {});
    return ajoute(m, 'Bpoils', U, s => {
      s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\n' + SOUFFLE.tete).replace('#include <begin_vertex>', '#include <begin_vertex>' + SOUFFLE.geste);
      s.fragmentShader = s.fragmentShader.replace('#include <normal_fragment_begin>', 'float faceDirection = 1.0; vec3 normal = normalize(vNormal); vec3 nonPerturbedNormal = normal;')      // une mèche s'éclaire comme la peau dessous, pas face par face
        .replace('#include <opaque_fragment>', '{ vec3 vB = normalize(vDirN); float c = 1.0 - abs(dot(normalize(normal), normalize(vViewPosition))), k = max(dot(vB, nSoleil), 0.0); outgoingLight += (diffuseColor.rgb + .04) * mix(nBas, nLueur, k) * (.22 + .9 * k) * c * c; }\n#include <opaque_fragment>');
    });
  }
  /** Où poussent les longs poils, et de quelle longueur (0 : nulle part). p : un point du modèle au repos (x devant, y en haut) ; b : sa boîte ; oeil : la distance à l'œil le plus proche, en longueurs d'animal. */
  const OU = {
    partout: (p, b, oeil, c, av, P) => { if (P.clair && c.g < P.clair) return 0; const y = (p.y - b.min.y) / (b.max.y - b.min.y); return y < .07 ? 0 : (y < .3 ? .55 : 1) * (oeil < .014 ? 0 : Math.min(1, .3 + oeil * 6)) * Math.min(1, Math.max(0, 1 + av * 22)); },
    calotte: (p, b, oeil, c, av, P) => OU.partout(p, b, oeil, c, av, P) * (c.r < .06 && p.y > .4 && p.x > .2 ? .4 : 1),      // le capucin : sur la calotte sombre, un poil ras ; de longues mèches y faisaient des triangles noirs
    criniere: (p, b, oeil, c) => c.r < .42 && c.r > c.b * 2.2 && p.x > .85 && p.y > .55 && oeil > .035 ? .55 + .45 * Math.min(1, oeil * 7) : p.x < -1.14 ? .7 : 0,
    laine: (p, b, oeil) => p.x > 1.95 ? 0 : Math.max(0, Math.min(1, (p.y - 1.95) * 4)) * (p.x < 1 ? 1 : .55) + (p.x > 1.15 && p.x < 1.8 && p.y < 1.75 ? .8 : 0),
    duvet: (p, b, oeil) => p.y > b.min.y + (b.max.y - b.min.y) * .78 && p.x > -.6 && Math.abs(p.z) < .16 && oeil > .02 ? .8 : 0
  };
  function seme(id, peau, P, U, yeux) {
    const g = peau.geometry, p = g.attributes.position, nn = g.attributes.normal, c = g.attributes.color, si = g.attributes.skinIndex, sw = g.attributes.skinWeight, ix = g.index, T = ix.count / 3, fn = OU[P.ou || 'partout']; let s = id.length * 91 + 7; const al = () => { s |= 0; s = s + 0x6D2B79F5 | 0; let t = Math.imul(s ^ s >>> 15, 1 | s); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; };
    g.computeBoundingBox(); const b = g.boundingBox, L = b.max.x - b.min.x, A = [new V3(), new V3(), new V3()], aire = new Float32Array(T), k = new THREE.Color(), v = new V3(), n = new V3(), q = new V3(), e = new V3(), d = new V3(), av = q => yeux.length ? (yeux[0].x - q.x) / L : 0; let total = 0;
    for (let t = 0; t < T; t++) { let a = 1; for (let j = 0; j < 3; j++) { const i = ix.getX(t * 3 + j); A[j].fromBufferAttribute(p, i); a = Math.min(a, c.itemSize > 3 ? c.getW(i) : 1); } if (a > .5) { v.copy(A[0]).add(A[1]).add(A[2]).divideScalar(3); const i = ix.getX(t * 3); k.setRGB(c.getX(i), c.getY(i), c.getZ(i)); let o = 9; for (const y of yeux) o = Math.min(o, y.distanceTo(v) / L); const w = fn(v, b, o, k, av(v), P); total += w > 0 ? d.copy(A[1]).sub(A[0]).cross(e.copy(A[2]).sub(A[0])).length() * (.35 + w * .65) : 0; } aire[t] = total; }
    if (!total) return null;
    const sens = peau.skeleton.bones.map(o => { if (!/^(queue|oreille)/.test(o.name)) return null; const D = new V3(0, 1, 0).applyQuaternion(o.getWorldQuaternion(new THREE.Quaternion())).normalize(); return D; });      // sur la queue et l'oreille, les poils se couchent vers le bout
    const oreille = peau.skeleton.bones.map(o => /^oreille/.test(o.name));      // à l'oreille, un duvet ras : plus long, il ferait des dents au bord
    const PO = [], NO = [], CO = [], UV = [], SI = [], SW = [], IX = [];
    for (let m = 0; m < P.n; m++) {
      const x = al() * total; let lo = 0, hi = T - 1; while (lo < hi) { const z = lo + hi >> 1; if (aire[z] < x) lo = z + 1; else hi = z; }
      let u = al(), w = al(); if (u + w > 1) { u = 1 - u; w = 1 - w; } const I = [0, 1, 2].map(j => ix.getX(lo * 3 + j)), B = [1 - u - w, u, w]; v.set(0, 0, 0); n.set(0, 0, 0); k.setRGB(0, 0, 0);
      I.forEach((i, j) => { v.addScaledVector(q.fromBufferAttribute(p, i), B[j]); n.addScaledVector(q.fromBufferAttribute(nn, i), B[j]); k.r += c.getX(i) * B[j]; k.g += c.getY(i) * B[j]; k.b += c.getZ(i) * B[j]; }); n.normalize();
      let o = 9; for (const y of yeux) o = Math.min(o, y.distanceTo(v) / L); const f = fn(v, b, o, k, av(v), P); if (f <= 0) continue; const ras = n.y < -.15 ? P.ventre || 1 : 1, i = I[B.indexOf(Math.max(...B))], ore = oreille[si.getComponent(i, 0)] ? .15 : 1, long = P.long * f * ras * ore * (.7 + al() * .6), large = P.large * ore * (.45 + f * .55) * (.8 + al() * .4), bas = v.y < b.min.y + (b.max.y - b.min.y) * .4;
      q.set(-.8 - al() * .3, bas ? -1.1 : -.55, (al() - .5) * .5); const sq = sens[si.getComponent(i, 0)]; if (sq) q.copy(sq).multiplyScalar(1.4).add(e.set((al() - .5) * .3, (al() - .5) * .3, (al() - .5) * .5)); q.addScaledVector(n, -q.dot(n)).normalize().multiplyScalar(.86).addScaledVector(n, (.30 + al() * .16) * (P.couche || 1)).normalize(); e.copy(q).cross(n).normalize(); const f0 = .96 + al() * .1, z = PO.length / 3;
      for (const [t, r] of [[0, .97], [.55, 1], [1, 1.05]]) for (const cote of [-1, 1]) { d.copy(v).addScaledVector(n, -long * .06 + long * .10 * Math.sin(t * 2.6)).addScaledVector(q, long * t).addScaledVector(e, cote * large * (1 - t * t * .62)); d.y -= long * t * t * .14; PO.push(d.x, d.y, d.z); NO.push(n.x + e.x * cote * .18 + q.x * .2 * t, n.y + e.y * cote * .18 + .12 * t, n.z + e.z * cote * .18 + q.z * .2 * t); CO.push(Math.min(1, k.r * f0 * r), Math.min(1, k.g * f0 * r), Math.min(1, k.b * f0 * r)); UV.push(cote > 0 ? 1 : 0, t); for (let j = 0; j < 4; j++) { SI.push(si.getComponent(i, j)); SW.push(sw.getComponent(i, j)); } }
      IX.push(z, z + 1, z + 2, z + 1, z + 3, z + 2, z + 2, z + 3, z + 4, z + 3, z + 5, z + 4);
    }
    const h = new THREE.BufferGeometry(), at = (nom, l, k, type = THREE.Float32BufferAttribute) => h.setAttribute(nom, new type(l, k)); at('position', PO, 3); at('normal', NO, 3); at('color', CO, 3); at('uv', UV, 2); at('skinIndex', SI, 4, THREE.Uint16BufferAttribute); at('skinWeight', SW, 4); h.setIndex(IX);
    const m = new THREE.SkinnedMesh(h, matierePoils(U)); m.bind(peau.skeleton, peau.bindMatrix); m.frustumCulled = false; m.name = 'poils'; m.raycast = () => {}; peau.parent.add(m); return m;
  }

  return {
    ESPECES,
    habille(id, peau, os, racine) {
      const E = ESPECES[id], g = peau.geometry; g.computeBoundingBox(); const b = g.boundingBox, L = b.max.x - b.min.x, po = os.poitrine || os.dos, ba = os.bassin, v = new V3(), w = new V3();
      racine.updateMatrixWorld(true); if (ba && po) { ba.getWorldPosition(v); po.getWorldPosition(w); v.lerp(w, .75); racine.worldToLocal(v); }
      const U = { uSouffleB: { value: 0 }, uTroncB: { value: new THREE.Vector4(v.x, v.y * .92, 0, Math.max(L * .2, .01)) }, uTailleB: { value: 1 / Math.max(.01, v.y) } };
      peau.material = matierePeau(E, U); const mats = [peau.material], yeux = [];
      const UO = { uIris: { value: lin(E.iris) }, uFondO: { value: lin(E.fond) }, uPeauO: { value: new THREE.Color(.2, .2, .2) }, uBordO: { value: lin(E.bord || '#1a1210') }, uOeil: { value: new THREE.Vector4(E.prunelle[0], E.prunelle[1], E.lourde, 0) }, uRegardO: { value: new THREE.Vector2() } }, mo = os.oeilG ? matiereOeil(E, UO) : null; if (mo) mats.push(mo);
      const poses = [];
      for (const c of ['G', 'D']) {
        const o = os['oeil' + c]; if (!o) continue; const r = o.userData.r || L * .01, C = o.getWorldPosition(new V3()), D = new V3(0, 1, 0).applyQuaternion(o.getWorldQuaternion(new THREE.Quaternion())).normalize();
        racine.worldToLocal(C); yeux.push(C.clone()); const H = new V3(0, 1, 0).addScaledVector(D, -D.y).normalize(), Z = new V3().crossVectors(D, H), m = new THREE.Matrix4(); const place = new THREE.Matrix4().makeBasis(D, H, Z).scale(new V3(r, r, r)).setPosition(C); m.copy(os.tete.matrixWorld).invert().multiply(racine.matrixWorld).multiply(place); poses.push(m);
      }
      // les deux yeux se dessinent d'un seul coup, les cils aussi
      const paire = (geo, mat, nom) => { const m = new THREE.InstancedMesh(geo, mat, poses.length); poses.forEach((p, i) => m.setMatrixAt(i, p)); m.computeBoundingSphere(); m.name = nom; m.castShadow = false; m.raycast = () => {}; os.tete.add(m); return m; };
      if (poses.length) paire(globe, mo, 'oeil'); const lesCils = E.cils && poses.length ? paire(cils, matCils, 'cils') : null;
      if (yeux.length) {                                       // la paupière prend la couleur de la peau autour de l'œil
        const p = g.attributes.position, c = g.attributes.color; let k = [0, 0, 0], n = 0; const r = (os.oeilG.userData.r || L * .01) * 2.6; for (let i = 0; i < p.count; i++) if (v.fromBufferAttribute(p, i).distanceTo(yeux[0]) < r) { k = [k[0] + c.getX(i), k[1] + c.getY(i), k[2] + c.getZ(i)]; n++; }
        if (E.paupiere) UO.uPeauO.value.set(E.paupiere); else if (n) UO.uPeauO.value.setRGB(k[0] / n, k[1] / n, k[2] / n);
      }
      const poils = E.poils ? seme(id, peau, E.poils, U, yeux) : null; if (poils) { mats.push(poils.material); poils.userData.n = poils.geometry.index.count; }
      const h = { mats, poils, souffle: x => { U.uSouffleB.value = x; }, paupiere: k => { if (E.sansPaupiere) return; UO.uOeil.value.w = k; if (lesCils && lesCils.userData.k !== k) { lesCils.userData.k = k; rot.makeRotationZ(-k * .9); poses.forEach((p, i) => lesCils.setMatrixAt(i, rotM.copy(p).multiply(rot))); lesCils.instanceMatrix.needsUpdate = true; } }, regard: (x, y) => UO.uRegardO.value.set(x, y) };
      h.cils = lesCils ? [lesCils] : []; h.fin = false; h.cil = true;
      // grand = hauteur de l'animal divisée par sa distance : de loin, les poils et les cils ne se voient plus, on ne les dessine pas (une petite marge évite qu'ils clignotent)
      h.vu = grand => { const seuil = niveau < 2 ? .07 : .12, fin = grand < seuil * (h.fin ? 1.15 : 1); if (fin !== h.fin) { h.fin = fin; regle(h); } const c = grand > (h.cil ? .23 : .26); if (c !== h.cil) { h.cil = c; for (const k of h.cils) k.visible = c; } };
      tous.push(h); regle(h); return h;
    },
    detail(n) { niveau = n; for (const h of tous) { regle(h); for (const m of h.mats) m.needsUpdate = true; } }
  };
  function regle(h) { if (!h.poils) return; h.poils.visible = niveau < 3 && !h.fin; h.poils.geometry.setDrawRange(0, Math.floor(h.poils.userData.n / 12 * (niveau < 2 ? 1 : .55)) * 12); }
}
