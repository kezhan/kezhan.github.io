/* Le poil, les écailles et le grain des créatures en 3D (js/jeu3d/creatures3d.js). Rien de plus à télécharger : tout est calculé ici.
   Le poil : la peau est redessinée en quelques couches de plus en plus hautes, trouées comme une brosse ; chaque brin s'amincit, s'éclaircit vers la pointe,
   se couche vers l'arrière et frémit. Sa longueur, point par point, vient de la famille : rien autour des yeux et du museau, ni sur les sabots, la pierre ou les pétales.
   Sous le poil, ou à sa place, la peau prend un grain en relief : écailles, plumes, pierre. */
import {THREE} from "./commun3d.js";
// longueur du poil (part de la taille), brins par unité, ce qui reste nu (couleur en teinte, saturation, clarté), relief de la peau nue
const FAMILLES3D = {
  matty: {long: .036, serre: 118}, plumix: {long: .044, serre: 108}, barli: {long: .052, serre: 100}, leiwchen: {long: .038, serre: 118}, cavalin: {long: .015, serre: 165},
  poussik: {ecailles: 17}, long: {ecailles: 21},
  // les Ombres et les chefs ; pour : où il pousse (teinte, saturation, clarté)
  grisouille: {long: .046, serre: 104}, brumichon: {long: .03, serre: 84}, maitre: {long: .02, serre: 120, pour: T => T.h > .6 && T.h < .8},
  ronchonnet: {long: .018, serre: 130, pour: T => T.h > .6 && T.h < .82},
  dragon: {ecailles: 17, pour: T => T.h > .6 && T.h < .8},
  // chacun sa matière (MATIERES) ; un peu de poil où il en faut : l'hermine du Roi, la mousse du Gardien
  roi: {matiere: "peau", long: .016, serre: 150, pour: (T, o, y) => T.l > .75 && (T.h < .2 || T.s < .06) && /^(cou|torse|cape|bassin|traine|queue)/.test(o) && (y < .2 || y > .45)}, vizir: {matiere: "etoffe"}, esprit: {matiere: "petale"},
  gardien: {matiere: "pierre", long: .014, serre: 150, pour: (T, o, y) => T.h > .2 && T.h < .42 && T.s > .25 && T.l < .55 && y > .5 && y < .76 && /^(tete|cou|torse)/.test(o)}, neantik: {matiere: "nuit"}
};
export const familleDe = cle => FAMILLES3D[cle.replace(/\d$/, "")] || null, SANS = () => true;
const bruits = {};
// un nuage de grains en volume, qui se répète : r la distance au grain le plus proche, g son numéro
function grains(N){
  if (bruits[N]) return bruits[N];
  const T = 64, c = T / N, d = new Uint8Array(T * T * T * 2), P = new Float32Array(N * N * N * 4); let g = 11; const h = () => (g = g * 16807 % 2147483647) / 2147483647;
  for (let i = 0; i < P.length; i++) P[i] = h();
  for (let z = 0, o = 0; z < T; z++) for (let y = 0; y < T; y++) for (let x = 0; x < T; x++, o += 2){
    const X = x / c, Y = y / c, Z = z / c, i = Math.floor(X), j = Math.floor(Y), k = Math.floor(Z); let m = 9, n = 0;
    for (let a = -1; a < 2; a++) for (let b = -1; b < 2; b++) for (let e = -1; e < 2; e++){ const q = (((k + e + N) % N) * N * N + ((j + b + N) % N) * N + (i + a + N) % N) * 4, u = i + a + .15 + .7 * P[q] - X, v = j + b + .15 + .7 * P[q + 1] - Y, w = k + e + .15 + .7 * P[q + 2] - Z, r = u * u + v * v + w * w; if (r < m) { m = r; n = P[q + 3]; } }
    d[o] = Math.min(255, Math.sqrt(m) * 255); d[o + 1] = n * 255;
  }
  const bruit = bruits[N] = new THREE.Data3DTexture(d, T, T, T); bruit.format = THREE.RGFormat; bruit.minFilter = bruit.magFilter = THREE.LinearFilter; bruit.wrapS = bruit.wrapT = bruit.wrapR = THREE.RepeatWrapping; bruit.unpackAlignment = 1; bruit.needsUpdate = true;
  return bruit;
}
const entre = (a, b, x) => { const t = Math.max(0, Math.min(1, (x - a) / (b - a))); return t * t * (3 - 2 * t); };
// la longueur du poil en chaque point de la peau
function longueurs(p, cle){
  const {g, e} = p.pieces.peau, Q = g.attributes, n = Q.position.count, L = new Float32Array(n), os = p.infos.os.map(o => o.nom), K = new THREE.Color(), T = {}, ta = p.infos.taille;
  const nuage = (m, max = 160) => { if (!p.pieces[m]) return []; const a = p.pieces[m].g.attributes.position, k = p.pieces[m].e, r = [], pas = Math.max(1, Math.floor(a.count / max)); for (let i = 0; i < a.count; i += pas) r.push([a.getX(i) * k, a.getY(i) * k, a.getZ(i) * k]); return r; };
  const yeux = nuage("yeux"), bouche = nuage("boucheFermee"), or = nuage("lueur", 900), pres = (l, x, y, z) => { let m = 9; for (const q of l) { const d = (q[0] - x) ** 2 + (q[1] - y) ** 2 + (q[2] - z) ** 2; if (d < m) m = d; } return Math.sqrt(m) / ta; };
  const fam = cle.replace(/\d$/, ""), pour = familleDe(cle).pour || SANS;
  for (let i = 0; i < n; i++){
    const x = Q.position.getX(i) * e, y = Q.position.getY(i) * e, z = Q.position.getZ(i) * e, o = os[Q.skinIndex.getX(i)]; K.setRGB(Q.color.getX(i), Q.color.getY(i), Q.color.getZ(i)).getHSL(T, THREE.SRGBColorSpace);
    let l = 1; if (/^(av|ar)[GD]3$/.test(o)) l *= entre(.03, .1, y / ta); if (/^oreille/.test(o)) l *= .55; if (/^(meche|aile|orbite|sourcil|larme)/.test(o)) l *= .12;
    if (l > .02) l *= entre(.004, .06, pres(yeux, x, y, z)) * entre(.012, .09, pres(bouche, x, y, z));
    if (l > .02 && or.length) l *= entre(.008, .02, pres(or, x, y, z));                // les runes et les étoiles restent lisibles
    if (fam === "cavalin" && T.h > .08 && T.h < .16 && T.s > .55) l = 0;                // l'or de l'armure
    if (T.l < .16 || T.l < .36 && pres(bouche, x, y, z) < .13 && z > 0) l *= T.l < .3 ? 0 : .4;                                                          // la truffe, les sabots
    if (fam === "barli" && T.s < .2) l = 0;                                          // la pierre
    if (fam === "leiwchen" && (T.h < .055 || T.h > .95) && T.s > .5) l *= .15;       // la braise de la crinière, les bottes
    L[i] = pour(T, o, y / ta) ? l : 0;
  }
  // les cristaux et les pierres : des faces planes, taillées ; jamais de poil dessus
  if (g.index) {
    const I = g.index.array, N = Q.normal, P = Q.position, plat = new Uint8Array(n).fill(1), A = new THREE.Vector3(), B = new THREE.Vector3(), C = new THREE.Vector3(), M = new THREE.Vector3(), grand = new Uint8Array(I.length / 3);
    // un point est sur une facette quand tous les triangles qui le touchent ont exactement sa normale
    for (let i = 0; i < I.length; i += 3) { A.fromBufferAttribute(P, I[i]); B.fromBufferAttribute(P, I[i + 1]).sub(A); C.fromBufferAttribute(P, I[i + 2]).sub(A); grand[i / 3] = Math.max(B.length(), C.length()) * e / ta > .016; M.crossVectors(B, C).normalize(); for (let j = 0; j < 3; j++) { A.fromBufferAttribute(N, I[i + j]).normalize(); if (A.dot(M) < .9985) plat[I[i + j]] = 0; } }
    const dur = new Uint8Array(n), pareil = (a, b) => A.fromBufferAttribute(N, a).normalize().dot(B.fromBufferAttribute(N, b).normalize()) > .9996;
    for (let i = 0; i < I.length; i += 3) { const [a, b, c] = [I[i], I[i + 1], I[i + 2]]; if (grand[i / 3] && (plat[a] && plat[b] && plat[c] || pareil(a, b) && pareil(a, c))) dur[a] = dur[b] = dur[c] = 1; }
    // et le poil se raccourcit à l'approche d'une pierre ou d'un cristal, qui dépasse ainsi pour de bon
    const pas = .035 * ta, cases = new Map(), cle3 = (x, y, z) => x * 73856093 ^ y * 19349663 ^ z * 83492791;
    for (let i = 0; i < n; i++) if (dur[i]) { const q = [P.getX(i) * e, P.getY(i) * e, P.getZ(i) * e], k = cle3(...q.map(v => Math.floor(v / pas))); L[i] = 0; if (!cases.has(k)) cases.set(k, []); cases.get(k).push(q); }
    if (cases.size) for (let i = 0; i < n; i++) if (L[i] > .02) {
      const x = P.getX(i) * e, y = P.getY(i) * e, z = P.getZ(i) * e, a = Math.floor(x / pas), b = Math.floor(y / pas), c = Math.floor(z / pas); let m = pas * pas;
      for (let u = -1; u < 2; u++) for (let v = -1; v < 2; v++) for (let w = -1; w < 2; w++) for (const q of cases.get(cle3(a + u, b + v, c + w)) || []) { const d = (q[0] - x) ** 2 + (q[1] - y) ** 2 + (q[2] - z) ** 2; if (d < m) m = d; }
      L[i] *= .12 + .88 * entre(.15, 1, Math.sqrt(m) / pas);
    }
  }
  return L;
}
// les écailles : sur le corps vert ; ni la crinière, ni les bois, ni les pétales
function ecailles(p, pour){
  const Q = p.pieces.peau.g.attributes, L = new Float32Array(Q.position.count), K = new THREE.Color(), T = {}, os = p.infos.os.map(o => o.nom);
  for (let i = 0; i < L.length; i++) { K.setRGB(Q.color.getX(i), Q.color.getY(i), Q.color.getZ(i)).getHSL(T, THREE.SRGBColorSpace); L[i] = pour ? pour(T) ? 1 : 0 : entre(.17, .23, T.h) * entre(.55, .5, T.h) * entre(.12, .25, T.s) * (/^(oreille|meche|aile)/.test(os[Q.skinIndex.getX(i)]) ? .2 : 1); }
  return L;
}
export function poser(p, cle, horloge, couches){
  const F = familleDe(cle); if (!F || !p.pieces.peau) return;
  const {g, e} = p.pieces.peau, L = F.long ? longueurs(p, cle) : F.matiere ? new Float32Array(p.pieces.peau.g.attributes.position.count) : ecailles(p, F.pour);
  g.setAttribute("poil", new THREE.BufferAttribute(L, 1));
  const u = {uGrains: {value: grains(F.ecailles ? 8 : 16)}, uN: {value: couches}, uE: {value: e}, uLong: {value: (F.long || 0) * p.infos.taille}, uSerre: {value: (F.serre || 80) / 16 / p.infos.taille}, uEcailles: {value: (F.ecailles || 0) / 8 / p.infos.taille}, uT: horloge};
  u.uTaille = {value: p.infos.taille}; const M = F.matiere && MATIERES[F.matiere];
  p.peau = new THREE.MeshStandardMaterial({vertexColors: true, roughness: F.ecailles ? .42 : .66, metalness: 0});
  p.peau.onBeforeCompile = s => {
    Object.assign(s.uniforms, u);
    s.vertexShader = "attribute float poil; uniform float uE; varying float vPoil; varying vec3 vP; varying mat3 vM;\n" + s.vertexShader.replace("#include <begin_vertex>", "#include <begin_vertex>\n vPoil = poil; vP = position * uE; vM = normalMatrix * mat3(bindMatrixInverse * skinMatrix * bindMatrix);");
    s.fragmentShader = "precision highp sampler3D; uniform sampler3D uGrains; uniform float uEcailles, uSerre; varying float vPoil; varying vec3 vP; varying mat3 vM;\n" + s.fragmentShader
      .replace("#include <color_fragment>", `#include <color_fragment>
 if (uEcailles <= 0.) diffuseColor.rgb *= 1. - .34 * vPoil; vec3 pente = vec3(0.);
 if (uEcailles > 0.){      // des écailles bombées, chacune un peu sous sa voisine du dessus
   vec3 q = vP * uEcailles; const float d = .009; vec2 a = texture(uGrains, q).rg; pente = vec3(texture(uGrains, q + vec3(d, 0., 0.)).r - texture(uGrains, q - vec3(d, 0., 0.)).r, texture(uGrains, q + vec3(0., d, 0.)).r - texture(uGrains, q - vec3(0., d, 0.)).r, texture(uGrains, q + vec3(0., 0., d)).r - texture(uGrains, q - vec3(0., 0., d)).r);
   diffuseColor.rgb *= mix(1., (.62 + .46 * smoothstep(.72, .3, a.r)) * (.9 + .2 * a.g), vPoil); pente *= vPoil; diffuseColor.rgb += diffuseColor.rgb * .5 * smoothstep(.1, .5, -pente.y - pente.z) * smoothstep(.25, .5, a.r) * vPoil; }`)
      .replace("#include <normal_fragment_maps>", `#include <normal_fragment_maps>
 if (uEcailles > 0.) normal = normalize(normal + (vM * pente) * 1.1);`)
      .replace("#include <opaque_fragment>", LIS + "\n #include <opaque_fragment>");
  };
  if (M) { const avant = p.peau.onBeforeCompile; p.peau.onBeforeCompile = s => { avant(s); s.fragmentShader = "uniform float uT, uTaille;\n" + s.fragmentShader
    .replace("#include <common>", "#include <common>\n" + OUTILS_MATIERE + M.relief)
    .replace("#include <normal_fragment_maps>", "vec3 q = vP / uTaille; float d = .004, ici = relief(q), pres = 1. - smoothstep(.004, .02, fwidth(q.x) + fwidth(q.y)); vec3 bosse = vec3(relief(q + vec3(d, 0., 0.)), relief(q + vec3(0., d, 0.)), relief(q + vec3(0., 0., d))) - ici;\n normal = normalize(normal - (vM * bosse) / d * force(teinte) * pres);\n#include <normal_fragment_maps>")
    .replace("#include <roughnessmap_fragment>", "vec3 teinte = diffuseColor.rgb; vec3 lueurM = vec3(0.); float roughnessFactor = roughness;\n { vec3 q = vP / uTaille; float bordM = 1. - clamp(dot(normalize(vViewPosition), normalize(vNormal)), 0., 1.); " + M.couleur + " }")
    .replace("#include <opaque_fragment>", "outgoingLight += lueurM;\n#include <opaque_fragment>"); }; }
  p.peau.customProgramCacheKey = () => "creature-peau-fine" + (F.matiere || "");
  if (!F.long || !couches) return;
  const G = new THREE.InstancedBufferGeometry(); G.index = g.index; for (const n in g.attributes) G.setAttribute(n, g.attributes[n]);
  // les triangles nus ne sont pas redessinés
  const ix = g.index ? g.index.array : null; if (ix) { const r = []; for (let i = 0; i < ix.length; i += 3) if (L[ix[i]] + L[ix[i + 1]] + L[ix[i + 2]] > .05) r.push(ix[i], ix[i + 1], ix[i + 2]); G.setIndex(r); }
  G.setAttribute("couche", new THREE.InstancedBufferAttribute(Float32Array.from({length: couches}, (_, i) => i + 1), 1)); G.instanceCount = couches; G.boundingSphere = g.boundingSphere;
  p.poil = {g: G, e, u, long: u.uLong.value, max: couches, m: new THREE.MeshStandardMaterial({vertexColors: true, roughness: .8, metalness: 0, alphaToCoverage: true,
    blending: THREE.CustomBlending, blendSrc: THREE.SrcAlphaFactor, blendDst: THREE.OneMinusSrcAlphaFactor, blendSrcAlpha: THREE.OneFactor, blendDstAlpha: THREE.OneMinusSrcAlphaFactor})};      // sans ce mélange, les bords du poil perçaient la peau sur une toile transparente (combat, dessins)
  p.poil.m.onBeforeCompile = s => {
    Object.assign(s.uniforms, u);
    s.vertexShader = "attribute float poil, couche; uniform float uE, uLong, uT, uN; varying float vPoil, vH; varying vec3 vP;\n" + s.vertexShader.replace("#include <begin_vertex>", `#include <begin_vertex>
 vPoil = poil; float haut = couche / uN; vH = haut; vP = position * uE; vec3 nu = normalize(normal), sens = vec3(0., -.55, -.8); sens -= nu * dot(sens, nu);
 vec3 vent = vec3(sin(uT * 1.7 + vP.y * 9. + vP.z * 6.), sin(uT * 2.3 + vP.x * 11.) * .5, cos(uT * 1.4 + vP.y * 7.)) * .16;
 transformed += (nu * haut + (sens * 1.05 + vent) * haut * haut) * uLong * poil / uE;`);
    s.fragmentShader = "precision highp sampler3D; uniform sampler3D uGrains; uniform float uSerre; varying float vPoil, vH; varying vec3 vP;\n" + s.fragmentShader
      .replace("#include <color_fragment>", `#include <color_fragment>
 vec2 a = texture(uGrains, vP * uSerre).rg; float touffe = texture(uGrains, vP * uSerre * .19).r, bout = vH / (.55 + .45 * a.g) / (.72 + .4 * (1. - touffe)), fin = .74 * (1. - bout * bout * .92) - a.r, bordure = max(fwidth(a.r), .02);
 float brin = smoothstep(-bordure, bordure, fin); if (brin < .2 || bout > 1. || vPoil < .03) discard; diffuseColor.a = brin;
 diffuseColor.rgb *= (.68 + .5 * vH) * (.88 + .24 * a.g);`)
      .replace("#include <opaque_fragment>", LIS + "\n #include <opaque_fragment>");
  };
  p.poil.m.customProgramCacheKey = () => "creature-poil";
}
/* Les matières : relief(q) une hauteur (q : la place sur le corps, taille 1), force(c) où elle se voit, puis la couleur, l'éclat (roughnessFactor) et ce qui luit (lueurM). */
const OUTILS_MATIERE = `
 vec2 gr(vec3 p){ return texture(uGrains, p).rg; }
 float nuee(vec3 p){ return gr(p).r * .55 + gr(p * 2.3 + .37).r * .3 + gr(p * 5.1 + .71).r * .15; }
 float violet(vec3 c){ return smoothstep(1.3, 1.9, c.b / max(c.g, .004)) * smoothstep(1.05, 1.5, c.b / max(c.r, .004)); }
 float rouge(vec3 c){ return smoothstep(3., 6., c.r / max(max(c.g, c.b), .004)); }
`;
const MATIERES = {
  // la pierre du Gardien : bosselée, tachetée, quelques veines claires
  pierre: {relief: `float relief(vec3 q){ return nuee(q * 1.1) * .05 + gr(q * 5.).r * .006; } float force(vec3 c){ return violet(c) * .42; }`,
    couleur: `float v = violet(teinte), n = nuee(q * 1.1), g = gr(q * 5.5).g, veine = 1. - smoothstep(.0, .022, abs(nuee(q * .8 + .2) - .47)); diffuseColor.rgb *= mix(1., (.72 + .75 * (1. - n)) * (.88 + .24 * g), v); diffuseColor.rgb += vec3(.13, .14, .3) * veine * v * .55; roughnessFactor = mix(roughness, .92, v); float mousse = smoothstep(1.1, 1.5, teinte.g / max(max(teinte.r, teinte.b), .004)); diffuseColor.rgb *= 1. - mousse * .5 * nuee(q * 3.);`},
  // l'étoffe du Vizir : un tissage serré, et des points d'or brodés sur la robe
  etoffe: {relief: `float relief(vec3 q){ return sin(q.x * 330. + q.z * 330.) * sin(q.y * 330.) * .0011 + nuee(q * .9) * .012; } float force(vec3 c){ return .5 * violet(c) * (1. - smoothstep(.02, .09, c.g)); }`,
    couleur: `float robe = violet(teinte) * (1. - smoothstep(.02, .09, teinte.g)); vec2 a = gr(q * 1.55 + .13); float point = robe * smoothstep(.29, .25, a.r) * step(.3, a.g);
      diffuseColor.rgb *= 1. - robe * .18 * nuee(q * 1.3); diffuseColor.rgb = mix(diffuseColor.rgb, vec3(1., .62, .14), point); roughnessFactor = mix(.8, .3, point); lueurM += vec3(.32, .2, .75) * robe * pow(bordM, 2.) * .4 + vec3(.5, .28, .05) * point * .35;`},
  // le Roi : une peau de morse mouillée, tachetée, plissée ; la cape en velours
  peau: {relief: `float relief(vec3 q){ return nuee(q * vec3(.9, 2.1, .9)) * .03 + gr(q * 4.2).r * .003; } float force(vec3 c){ return .2 * violet(c) + .2 * rouge(c); }`,
    couleur: `float v = violet(teinte), ro = rouge(teinte); vec2 a = gr(q * 1.9); diffuseColor.rgb *= 1. - v * (.3 * smoothstep(.34, .2, a.r) * step(.45, a.g) + .2 * nuee(q * 1.4)); roughnessFactor = mix(roughness, .36, v); roughnessFactor = mix(roughnessFactor, 1., ro);
      diffuseColor.rgb *= 1. - ro * .35 * nuee(q * vec3(3., .7, 3.)); lueurM += vec3(.9, .12, .16) * ro * pow(bordM, 1.6) * .5;`},
  // l'Esprit : des pétales veinés et nacrés, où une lumière monte doucement
  petale: {relief: `float relief(vec3 q){ return sin(atan(q.x, q.z + .001) * 46.) * .0016 * smoothstep(.55, .3, q.y) + nuee(q * vec3(1.8, .6, 1.8)) * .012; } float force(vec3 c){ return .5 * violet(c); }`,
    couleur: `float v = smoothstep(1.02, 1.4, teinte.b / max(teinte.g, .004)) * smoothstep(.7, .9, teinte.b / max(teinte.r, .004)) * smoothstep(4., 3., teinte.b / max(teinte.r, .004)), n = nuee(q * vec3(1.5, .55, 1.5) - vec3(0., uT * .012, 0.)), onde = smoothstep(.62, 1., sin(q.y * 15. - uT * 1.1 + n * 9.));
      diffuseColor.rgb = mix(diffuseColor.rgb, diffuseColor.rgb * (.78 + .5 * (1. - n)), v); vec3 nacre = .5 + .5 * cos(6.283 * (bordM * .9 + q.y * .7 + vec3(.0, .33, .62))); lueurM += v * (nacre * pow(bordM, 1.7) * .34 + vec3(.55, .38, .8) * onde * .16); roughnessFactor = mix(roughness, .38, v);`},
  // Néantik : un morceau de nuit, des étoiles qui clignent et une brume de galaxie
  nuit: {relief: `float relief(vec3 q){ return nuee(q * vec3(1.6, .5, 1.6)) * .014; } float force(vec3 c){ return .5 * violet(c); }`,
    couleur: `float v = violet(teinte), n = gr(q * .55 + vec3(0., uT * .004, 0.)).r * .65 + gr(q * 1.2 + .3).r * .35; vec2 a = gr(q * 2.1), b = gr(q * 4.3 + .4); float cil = .55 + .45 * sin(uT * (1. + 2. * a.g) + a.g * 40.), et1 = smoothstep(.24, .13, a.r) * step(.35, a.g) * cil, et2 = smoothstep(.24, .15, b.r) * step(.6, b.g) * .6;
      diffuseColor.rgb = mix(diffuseColor.rgb, diffuseColor.rgb * mix(vec3(.55, .5, .8), vec3(1.25, .95, 1.2), 1. - smoothstep(.3, .62, n)), v); lueurM += v * (vec3(.85, .95, 1.) * (et1 + et2) + vec3(.5, .16, .55) * (1. - smoothstep(.25, .5, n)) * .22 + vec3(.25, .5, .9) * pow(bordM, 2.5) * .5); roughnessFactor = mix(roughness, .5, v);`}
};
const LIS = "float bord = 1. - clamp(dot(normalize(vViewPosition), normal), 0., 1.);\n outgoingLight += (diffuseColor.rgb * .55 + .1) * pow(bord, 3.) * (.55 + .45 * normal.y);";

// de loin, moins de couches : personne ne les voit, et le jeu reste fluide
const ici = new THREE.Vector3(), la = new THREE.Vector3();
export function doser(m, p, taille){
  m.onBeforeRender = (r, s, cam) => { m.getWorldPosition(ici); cam.getWorldPosition(la); r.getCurrentViewport(vue); const px = taille * vue.w / (2 * Math.max(.1, ici.distanceTo(la)) * Math.tan(cam.fov * Math.PI / 360 || .3)), n = Math.max(4, Math.min(p.max, window.POIL_MAX || 99, Math.round(px / 20))); m.geometry.instanceCount = n; p.u.uN.value = n; p.u.uLong.value = p.long * Math.max(.5, Math.min(1, px / 240)); p.m.uniformsNeedUpdate = true; };
}
const vue = new THREE.Vector4();
