/* Les créatures d'Académia en 3D, sculptées par outils3d/creatures.py (assets/3d/creature_<cle>.glb).
     const c = await creerCreature("matty1"); scene.add(c.objet); c.jouer("joie"); c.temps(dt);
   Le contrat est dans commun3d.js ; une clé inconnue, ou dont le modèle manque, rend null. Une créature est une peau continue sur un squelette (les os sont
   décrits dans le modèle), des parties lumineuses qui palpitent, et des yeux peints par la carte graphique : iris, reflets, paupières.
   Géométries et matières de la peau sont partagées ; seuls le squelette et les yeux sont propres à chaque créature. */
import {THREE, charger, calme3D} from "./commun3d.js";
import {poser, doser} from "./pelage3d.js";
const CHEFS3D = ["vizir", "roi", "dragon", "esprit", "gardien", "maitre"];
// toutes les créatures prévues ; tant que le modèle d'une clé n'est pas là, creerCreature rend null et le jeu garde le dessin
export const CREATURES3D = [...["matty", "plumix", "barli", "leiwchen", "cavalin", "poussik"].flatMap(f => [f + 1, f + 2, f + 3, f + 4]), "long1", "long2", "long3", "long4", "neantik", "ombre", "grisouille", "brumichon", "ronchonnet", ...CHEFS3D];
const hauteurDe = cle => CHEFS3D.includes(cle) ? 1.9 : {1: 1.06, 2: 1.2, 3: 1.35, 4: 1.6}[cle.slice(-1)] || 1.05;
const horloge = {value: 0};

/* ---------- les matières ---------- */
// la peau : mate et douce, avec un liseré de lumière sur les bords
const LISERE = "float bord = 1. - clamp(dot(normalize(vViewPosition), normal), 0., 1.);\n outgoingLight += (diffuseColor.rgb * .55 + .1) * pow(bord, 3.) * (.55 + .45 * normal.y);";
const peau = new THREE.MeshStandardMaterial({vertexColors: true, roughness: .62, metalness: 0});
peau.onBeforeCompile = s => {
  s.fragmentShader = s.fragmentShader.replace("#include <opaque_fragment>", LISERE + "\n #include <opaque_fragment>");
};
peau.customProgramCacheKey = () => "creature-peau";
// ce qui brille de soi-même : runes, plumes d'or, cristal ; la lueur monte et descend
const lueur = new THREE.MeshStandardMaterial({vertexColors: true, roughness: .4});
lueur.onBeforeCompile = s => {
  s.uniforms.uT = horloge;
  s.fragmentShader = "uniform float uT;\n" + s.fragmentShader.replace("#include <emissivemap_fragment>", "totalEmissiveRadiance += vColor.rgb * (.72 + .22 * sin(uT * 2.1 + vViewPosition.y * 5.));").replace("#include <color_fragment>", "#include <color_fragment>\n diffuseColor.rgb *= .45;");
};
lueur.customProgramCacheKey = () => "creature-lueur";
const levres = new THREE.MeshStandardMaterial({vertexColors: true, roughness: .5});
// l'œil : uHaut et uBas ferment les paupières (0 ouvert, 1 fermé), uRegard déplace l'iris
const OEIL = `
uniform vec3 uI1, uI2, uI3; varying vec3 vTeinte, vNormPeau; uniform float uHaut, uBas, uRapport; uniform vec2 uRegard;
float oeilBrille = 0., oeilPeau = 0.;
vec3 oeil(vec2 q){
  float cote = q.x > 2. ? 1. : -1.; vec2 p = vec2(q.x > 2. ? q.x - 4. : q.x, q.y); float px = max(fwidth(p.y), .004) * 1.3, ext = p.x * cote, r = length(p);
  vec2 i = (p - uRegard - vec2(-.05 * cote, -.05)) * vec2(1., uRapport); float d = length(i);
  vec3 c = mix(vec3(.86, .88, .93), vec3(1.), smoothstep(-.9, .4, -p.y));                       // le blanc
  float g = clamp(.5 - i.y / 1.75, 0., 1.); vec3 iris = mix(mix(uI1, uI2, smoothstep(.0, .55, g)), uI3, smoothstep(.55, 1., g));
  float a = atan(i.y, i.x); iris *= .92 + .10 * sin(a * 17.) * sin(a * 7. + 1.) * smoothstep(.35, .6, d);
  iris += uI3 * .35 * (1. - smoothstep(0., .24, abs(length(i - vec2(0., .05)) - .74))) * (1. - smoothstep(-.5, .1, i.y));     // la lumière au bas de l'iris
  iris = mix(iris, uI1 * .32, smoothstep(.90, 1.10, d));
  c = mix(iris, c, smoothstep(1.09 - px, 1.09 + px, d));
  c = mix(vec3(.025, .02, .05), c, smoothstep(.52 - px * 2., .52 + px * 2., d + max(0., -i.y) * .06));     // la pupille
  c *= 1. - .55 * smoothstep(.05, .95, p.y + .18 * p.x * p.x);                                    // l'ombre de la paupière
  float e1 = length((p - vec2(-.26, .36) - uRegard * .4) * vec2(1., uRapport * .92)), e2 = length(p - vec2(.27, -.38) - uRegard * .4);
  float b = max(1. - smoothstep(.27 - px, .27 + px, e1), .9 * (1. - smoothstep(.125 - px, .125 + px, e2))); c = mix(c, vec3(1.), b);
  float ourlet = smoothstep(.90 - .14 * smoothstep(.0, .8, p.y), .95, r); c = mix(c, vec3(.045, .025, .06), ourlet); b *= 1. - ourlet;
  // les paupières, et le trait des cils qui les borde
  float yh = mix(1.35, -.42, uHaut) - .10 * uHaut * (1. - uHaut) - .28 * p.x * p.x * (1. - 2.2 * uHaut * uHaut), yb = mix(-1.4, .42, uBas) - .75 * p.x * p.x * uBas;
  yb = max(yb, mix(-1.4, yh, smoothstep(.72, 1., uHaut))); yh = min(yh, mix(1.35, yb, smoothstep(.6, .92, uBas)));      // fermé pour de bon : il ne reste que le trait
  float dh = p.y - yh, db = yb - p.y, l = max(dh, db), ferme = smoothstep(-px, px, l), trait = dh > db ? .17 : mix(.065, .17, smoothstep(.5, .8, max(uBas, uHaut))), cils = (1. - smoothstep(trait - px, trait + px, abs(l))) * step(.02, uHaut + uBas) * (1. - smoothstep(.9, 1., r));
  // l'œil rieur : un arc bien épais, aux bouts ronds
  float rire = smoothstep(.62, .9, uBas) * (1. - smoothstep(.3, .6, uHaut)), ax = clamp(abs(p.x), 0., .72);
  for (int n = 0; n < 4; n++){ float dy = -1.9 * ax; ax = clamp(ax - (ax - abs(p.x) + (.34 - .95 * ax * ax - p.y) * dy) / (1. + dy * dy), 0., .72); }      // le point de l'arc le plus proche
  float arc = length(vec2(abs(p.x) - ax, p.y - .34 + .95 * ax * ax)) - .2 + .14 * ax * ax;
  ferme = max(ferme, rire); cils = mix(cils, 1. - smoothstep(-px, px, arc), rire);
  c = mix(c, vTeinte, ferme); c = mix(c, vec3(.05, .025, .06), cils);      // la paupière a la couleur de la peau qu'elle recouvre
  oeilPeau = max(ferme, cils); oeilBrille = b * (1. - oeilPeau); return c;
}`;
function matiereYeux(o){
  const v = c => ({value: new THREE.Color(c)}), u = {uI1: v(o.iris[0]), uI2: v(o.iris[1]), uI3: v(o.iris[2]), uHaut: {value: 0}, uBas: {value: 0}, uRapport: {value: o.rapport}, uRegard: {value: new THREE.Vector2()}};
  const m = new THREE.MeshStandardMaterial({roughness: .14});
  m.onBeforeCompile = s => {
    Object.assign(s.uniforms, u);
    s.vertexShader = "attribute vec2 oeilUv; attribute vec3 peauTeinte, peauNormale; varying vec2 vOeil; varying vec3 vTeinte, vNormPeau;\n" + s.vertexShader.replace("#include <begin_vertex>", "#include <begin_vertex>\n vOeil = oeilUv * 8. - 1.; vTeinte = peauTeinte; vNormPeau = normalMatrix * peauNormale;");
    s.fragmentShader = "varying vec2 vOeil;\n" + OEIL + "\n" + s.fragmentShader.replace("#include <map_fragment>", "diffuseColor.rgb = oeil(vOeil);")
      .replace("#include <roughnessmap_fragment>", "float roughnessFactor = mix(roughness, .62, oeilPeau);")
      .replace("#include <normal_fragment_maps>", "#include <normal_fragment_maps>\n normal = normalize(mix(normal, normalize(vNormPeau), oeilPeau));")
      .replace("#include <opaque_fragment>", LISERE.replace("(diffuseColor", "oeilPeau * (diffuseColor") + "\n #include <opaque_fragment>")
      .replace("#include <emissivemap_fragment>", "totalEmissiveRadiance += vec3(oeilBrille) * .75 + diffuseColor.rgb * (1. - oeilPeau) * .22;");
  };
  m.customProgramCacheKey = () => "creature-oeil"; m.userData.u = u;
  return m;
}

/* ---------- le modèle, préparé une fois ---------- */
// chaque point de l'œil retient la couleur et la normale de la peau qu'il recouvre : la paupière fermée se confond avec elle
function peauSousOeil(p){
  const y = p.pieces.yeux, q = p.pieces.peau; if (!y || !q) return;
  const Y = y.g.attributes, Q = q.g.attributes, n = Y.position.count, teinte = new Float32Array(n * 3), normale = new Float32Array(n * 3), sourcil = p.infos.os.map(o => /^sourcil/.test(o.nom)), pres = [], P = [];
  let xm = 0, y0 = 9, y1 = -9;
  for (let i = 0; i < n; i++){ const v = [Y.position.getX(i) * y.e, Y.position.getY(i) * y.e, Y.position.getZ(i) * y.e]; P.push(v); xm = Math.max(xm, Math.abs(v[0])); y0 = Math.min(y0, v[1]); y1 = Math.max(y1, v[1]); }
  for (let i = 0; i < Q.position.count; i++){
    const a = Q.position.getX(i) * q.e, b = Q.position.getY(i) * q.e; if (Math.abs(a) > xm + .06 || b < y0 - .06 || b > y1 + .06 || sourcil[Q.skinIndex.getX(i)]) continue;
    pres.push([a, b, Q.position.getZ(i) * q.e, Q.color.getX(i), Q.color.getY(i), Q.color.getZ(i), Q.normal.getX(i), Q.normal.getY(i), Q.normal.getZ(i)]);
  }
  for (let i = 0; i < n; i++){
    const v = P[i], N = [Y.normal.getX(i), Y.normal.getY(i), Y.normal.getZ(i)], t = [0, 0, 0, 0, 0, 0]; let w = 0;
    for (const r of [.0004, .0016, .02]){      // d'abord tout près ; plus loin s'il n'y a personne ; jamais ce qui dépasse devant l'œil (monocle, sourcil)
      for (const h of pres){
        const a = h[0] - v[0], b = h[1] - v[1], c = h[2] - v[2], d = a * a + b * b + c * c; if (d > r || a * N[0] + b * N[1] + c * N[2] > .004 || h[6] * N[0] + h[7] * N[1] + h[8] * N[2] < .3) continue;
        const k = (1 - d / r) / (d + r * .04); w += k; for (let j = 0; j < 6; j++) t[j] += k * h[3 + j];
      }
      if (w) break;
    }
    if (!w){ t.splice(0, 6, ...p.infos.oeil.peau, ...N); w = 1; }
    for (let j = 0; j < 3; j++){ teinte[i * 3 + j] = t[j] / w; normale[i * 3 + j] = t[3 + j] / w; }
  }
  y.g.setAttribute("peauTeinte", new THREE.BufferAttribute(teinte, 3)); y.g.setAttribute("peauNormale", new THREE.BufferAttribute(normale, 3));
}
const prets = {};
function preparer(cle, scene){
  if (prets[cle]) return prets[cle];
  const p = {infos: scene.userData, pieces: {}};
  for (const o of scene.children){
    const g = o.geometry, e = o.scale.x;
    if (g.attributes.uv) g.setAttribute("oeilUv", g.attributes.uv);
    g.boundingSphere = new THREE.Sphere(new THREE.Vector3(0, .5 / e * p.infos.taille, 0), 1.3 / e * p.infos.taille);
    p.pieces[o.name] = {g, e};
  }
  peauSousOeil(p); poser(p, cle, horloge, typeof QUALITE !== "undefined" && QUALITE !== "hd" ? 8 : 16);
  return prets[cle] = p;
}

export async function creerCreature(cle){
  if (!CREATURES3D.includes(cle)) return null;
  const modele = await charger("creature_" + cle).catch(() => null); if (!modele) return null;
  const {infos, pieces, peau: fine, poil} = preparer(cle, modele.scene), hauteur = hauteurDe(cle);
  const objet = new THREE.Group(), axe = new THREE.Group(), O = {}, base = {};
  objet.name = "creature_" + cle; axe.scale.setScalar(hauteur / infos.taille); objet.add(axe);
  // le squelette
  const corps = new THREE.Group(), os = [], inverses = []; axe.add(corps);
  for (const o of infos.os){
    const b = new THREE.Bone(), q = o.parent ? infos.os.find(x => x.nom === o.parent).p : [0, 0, 0];
    b.name = o.nom; b.position.set(o.p[0] - q[0], o.p[1] - q[1], o.p[2] - q[2]); base[o.nom] = b.position.clone(); (O[o.parent] || corps).add(b); O[o.nom] = b; os.push(b);
    inverses.push(new THREE.Matrix4().makeTranslation(-o.p[0], -o.p[1], -o.p[2]));
  }
  const squelette = new THREE.Skeleton(os, inverses), ou = n => infos.os.find(x => x.nom === n).p;
  for (const n of ["peau", "lueur"]) if (pieces[n]){
    const m = new THREE.SkinnedMesh(pieces[n].g, n === "peau" ? fine || peau : lueur);
    m.boundingSphere = new THREE.Sphere(new THREE.Vector3(0, .5 * infos.taille, 0), 1.3 * infos.taille);
    m.castShadow = m.receiveShadow = n === "peau"; corps.add(m); m.bind(squelette, new THREE.Matrix4().makeScale(pieces[n].e, pieces[n].e, pieces[n].e));
  }
  if (poil){ const m = new THREE.SkinnedMesh(poil.g, poil.m); m.name = "poil"; doser(m, poil, hauteur); m.boundingSphere = new THREE.Sphere(new THREE.Vector3(0, .5 * infos.taille, 0), 1.3 * infos.taille); m.receiveShadow = true; corps.add(m); m.bind(squelette, new THREE.Matrix4().makeScale(poil.e, poil.e, poil.e)); }
  const fixe = (n, porteur, mat) => {
    if (!pieces[n]) return null;
    const m = new THREE.Mesh(pieces[n].g, mat), p = ou(porteur); m.scale.setScalar(pieces[n].e); m.position.set(-p[0], -p[1], -p[2]); O[porteur].add(m); return m;
  };
  const oeil = matiereYeux(infos.oeil), u = oeil.userData.u; const yeux = fixe("yeux", infos.oeil.os, oeil); if (yeux) yeux.receiveShadow = true;
  const bouches = {fermee: fixe("boucheFermee", infos.bouche, levres), ouverte: fixe("boucheOuverte", infos.bouche, levres), ronde: fixe("boucheRonde", infos.bouche, levres), sourire: fixe("boucheSourire", infos.bouche, levres)};      // sourire : seulement pour qui boude au repos

  /* ---------- les gestes ---------- */
  const DUREE = {joie: .95, touche: .6, attaque: .75}, s = Math.sin, c = Math.cos, PI = Math.PI, queue = os.filter(b => /^queue\d/.test(b.name)), meches = os.filter(b => /^meche\d/.test(b.name)), orbites = os.filter(b => /^orbite\d/.test(b.name));
  // l'humeur (0 le chagrin ou la grogne du repos, 1 consolé) : sourcils qui se détendent, larmes qui sèchent, bras qui s'ouvrent ; tout est décrit dans le modèle
  const sourcils = Object.entries(infos.sourcils || {}).map(([n, v]) => ({b: O[n], p: base[n], d: v.d, r: v.r})), larmes = os.filter(b => /^larme\d/.test(b.name)).map(b => ({b, f: (infos.larmes || {})[b.name] || [0, 0, 0]})), bras = Object.entries(infos.bras || {}).map(([n, q]) => ({b: O[n], q: new THREE.Quaternion(...q)}));
  const retenue = infos.retenue === undefined ? 1 : infos.retenue, qt = new THREE.Quaternion(), qc = new THREE.Quaternion(), q1 = new THREE.Quaternion(), faces = new Set(infos.faces || []), unite = new THREE.Quaternion(); let vue = false;
  if (faces.size) corps.traverse(m => { if (m.isSkinnedMesh && m.name !== "poil") m.onBeforeRender = (r, sc, cam) => { cam.getWorldQuaternion(qc); vue = true; }; });      // les chiffres se tournent vers la caméra
  const plis = Object.assign({av: [-1.3, -.12], ar: [-1.05, 1.35], pied: 1}, infos.couchee);      // les pattes de la créature couchée
  const centre = infos.orbite, k0 = orbites.map(b => { const p = ou(b.name); return {r: Math.hypot(p[0] - centre[0], p[2] - centre[2]), a: Math.atan2(p[0] - centre[0], p[2] - centre[2]), y: p[1]}; });
  /* la marche : chaque pas est compté sur le chemin parcouru, et le pied posé reste où il est posé (le genou plie tout seul pour
     le suivre). Lentement, au pas ; plus vite, au trot ; les petites pattes pressées galopent, tout le monde en l'air entre deux appuis. */
  const patte = n => { if (!O[n + "3"]) return null; const h = ou(n), g = ou(n + "2"), p = ou(n + "3"); if (p[1] > .3 * infos.taille || h[1] <= p[1]) return null;
    const c1 = [g[1] - h[1], g[2] - h[2]], c2 = [p[1] - g[1], p[2] - g[2]]; return {n, h, p, a: Math.hypot(...c1), b: Math.hypot(...c2), f1: Math.atan2(c1[1], c1[0]), f2: Math.atan2(c2[1], c2[0])}; };
  const pattes = ["avG", "avD", "arG", "arD"].map(patte).filter(Boolean), pivot = ou("torse"), echelle = hauteur / infos.taille, FLECHI = .2, TROT = {avG: 0, arD: .04, avD: .5, arG: .54}, GALOP = {arG: 0, arD: .1, avG: .5, avD: .6};
  const quadrupede = pattes.length === 4, enjambee = pattes.length ? Math.min(...pattes.map(q => { const r = q.a + q.b, h = Math.min(q.h[1] - q.p[1], r) - FLECHI * r; return 1.8 * Math.sqrt(Math.max(.01, r * r - h * h)); })) : 0;
  let phase = Math.random(), allure = 0, vit = 0, foulee = 0, appui = .5, longueur = enjambee, pris = 0;      // allure : 0 au trot, 1 au galop ; pris : 0 au repos, 1 en marche
  function avancer(d, dt){      // d : le chemin fait depuis la dernière image, dans l'unité du monde
    d /= echelle; vit += ((dt > 0 ? d / dt : 0) - vit) * (1 - Math.exp(-dt * (d ? 14 : 3))); if (!enjambee) { phase += d; return; }
    const cadence = Math.max(1.5, Math.min(4.8, vit / (enjambee / .5))); foulee = Math.max(enjambee / .62, vit / cadence); appui = Math.max(.16, enjambee / foulee); longueur = enjambee; phase += d / foulee;
    allure += ((quadrupede && appui < .33 ? 1 : 0) - allure) * (1 - Math.exp(-dt * 10));
  }
  const modulo = x => x - Math.floor(x), vers = (a, b, k) => a + (b - a) * k;
  function poserPattes(yCorps, tang){      // les trois angles de chaque patte, pour que son pied soit où il doit être
    const ct = Math.cos(tang), st = Math.sin(tang);
    for (const q of pattes) {
      const i = quadrupede ? vers(TROT[q.n], GALOP[q.n], allure) : q.n[2] === "G" ? 0 : .5, f = modulo(phase + 1 - i); let zf, yf = 0, r = q.a + q.b;
      if (f < appui) zf = longueur * (.5 - f / appui); else { const v = (f - appui) / (1 - appui), e = v * v * (3 - 2 * v); zf = longueur * (e - .5); yf = Math.sin(v * Math.PI) * r * .42; }
      const hy = q.h[1] - pivot[1], hz = q.h[2] - pivot[2], H = [pivot[1] + hy * ct - hz * st + yCorps, pivot[2] + hy * st + hz * ct], ty = q.p[1] + yf - H[0], tz = q.p[2] + zf - H[1];
      const l = Math.max(Math.abs(q.a - q.b) + .005, Math.min(r * .998, Math.hypot(ty, tz))), dir = Math.atan2(tz, ty), F = dir < 0 ? dir + 2 * Math.PI : dir;
      const A1 = Math.acos(Math.max(-1, Math.min(1, (q.a * q.a + l * l - q.b * q.b) / (2 * q.a * l)))), A2 = Math.acos(Math.max(-1, Math.min(1, (q.b * q.b + l * l - q.a * q.a) / (2 * q.b * l)))), plein = x => x < 0 ? x + 2 * Math.PI : x;
      const cuisse = F - A1 - plein(q.f1) - tang, jambe = F + A2 - plein(q.f2) - tang;      // le genou va vers l'avant
      O[q.n].rotation.x = vers(O[q.n].rotation.x, cuisse, pris); O[q.n + "2"].rotation.x = vers(O[q.n + "2"].rotation.x, jambe - cuisse, pris); O[q.n + "3"].rotation.x = vers(O[q.n + "3"].rotation.x, -jambe - tang + (f < appui ? 0 : .5 * Math.sin((f - appui) / (1 - appui) * Math.PI)), pris);
    }
  }
  let t = Math.random() * 9, tg = 0, geste = "repos", clin = 1 + Math.random() * 3, calme = calme3D(), tic = 2, cote = 1, vy = 0, y0 = 0, mou = 0, mouV = 0, regardT = 0, fermeture = 0, fond = "repos";
  // la vie au repos : de temps en temps, un petit geste à soi. Durée en secondes, et qui le fait
  const VIE = {renifle: 1.5, ebroue: 1.1, etire: 2.4, gratte: 1.7, baille: 2, patte: 1.6, tourne: 2.2, ailes: 1.3, queue: 1.8}, quatre = O.arG && O.avG && !bras.length;
  const actes = ["renifle", "tourne", "baille", ...quatre ? ["ebroue", "etire", "gratte", "patte"] : [], ...O.aileG ? ["ailes", "ailes"] : [], ...queue.length ? ["queue"] : []];
  let acte = "", ta = 0, prochain = 3.5 + Math.random() * 4, sens = 1;
  const A = {}, B = {}, regard = new THREE.Vector2();
  // une valeur de la pose : elle glisse vers sa cible, jamais d'à-coup
  const va = (n, v) => { B[n] = v; if (!(n in A)) A[n] = v; };
  let coup = {style: "", duree: DUREE.attaque, lance: .5};      // l'attaque : la manière de la famille, sa durée, quand elle porte (js/jeu/gestes_combat.js)
  function jouer(g, A){
    if (g === "attaque") coup = {style: "", duree: DUREE.attaque, lance: .5, ...A};
    if (g !== "marche" && g !== "parle" && g !== "fatigue" && g !== "console" && !DUREE[g]) g = "repos";
    if (g === geste && !DUREE[g]) return;
    fond = g === "console" || g === "joie" && geste === "console" ? "console" : "repos"; geste = g; tg = 0; calme = calme3D();
  }
  function temps(dt, chemin){      // chemin : la distance faite depuis la dernière image (sans elle, on marche sur place)
    dt = Math.min(dt, .05); t += dt; tg += dt; clin -= dt; tic -= dt; regardT -= dt; horloge.value = performance.now() / 1000;
    if (DUREE[geste] && tg >= (geste === "attaque" ? coup.duree : DUREE[geste])){ geste = fond; tg = 0; }      // la joie d'une créature consolée la laisse consolée
    if (clin < -.17) clin = Math.random() < .18 ? .12 : 1.8 + Math.random() * 3.6;
    if (tic < -.35){ tic = 1.5 + Math.random() * 4; cote = -cote; }
    if (regardT < 0){ regardT = .8 + Math.random() * 2.6; regard.set(geste === "repos" ? (Math.random() - .5) * .26 : 0, (Math.random() - .5) * .1); }
    const k = calme ? .35 : 1;
    let y = 0, z = 0, ec = 1, ry = 0, w = 3, ampQ = .22 * k, haut = 0, bas = 0, bouche = "fermee";
    va("tangage", 0); va("roulis", 0); va("couche", 0); va("torse", 0); va("tx", s(t * 1.1) * .03 * k); va("ty", s(t * .47) * .16 * k); va("tz", s(t * .73) * .05 * k); va("cx", 0); va("q", .1 + s(t * .9) * .05); va("or", 0); va("aile", 0); va("h", 0); va("bal", 0);
    const P = {avG: [0, 0], avD: [0, 0], arG: [0, 0], arD: [0, 0]};
    // les petits gestes du repos : jamais pendant un autre geste, jamais pour qui préfère moins de mouvement
    if (geste !== "repos" || calme) { acte = ""; prochain = Math.max(prochain, 1.5); }
    else if (acte) { ta += dt; if (ta >= VIE[acte]) { acte = ""; prochain = 2.5 + Math.random() * 5; } }
    else if ((prochain -= dt) < 0) { acte = actes[Math.floor(Math.random() * actes.length)]; ta = 0; sens = Math.random() < .5 ? 1 : -1; }
    if (acte){
      const v = ta / VIE[acte], m = Math.min(1, v * 5, (1 - v) * 5), e = m * m * (3 - 2 * m);      // e : le geste s'installe, puis s'en va
      if (acte === "renifle"){ B.cx = .2 * e; B.tx = (.16 + s(ta * 22) * .035) * e; B.ty = s(ta * 3) * .3 * e; B.or = .25 * e; B.torse = .05 * e; }
      else if (acte === "ebroue"){ const f = s(ta * 34) * e * (1 - v * .6); B.roulis = f * .09; B.tz = -f * .2; B.ty = f * .16; B.tx = .1 * e; B.or = -.2 * e + f * .3; B.aile = .35 * e; haut = e * .85; ampQ = .22 + .5 * e; w = 3 + 13 * e; }
      else if (acte === "etire"){ B.tangage = .3 * e; B.torse = .06 * e; B.cx = -.18 * e; B.tx = -.24 * e; P.avG = P.avD = [-.62 * e, -.12 * e]; P.arG = P.arD = [.16 * e, 0]; y = -.035 * e; B.q = .1 + .7 * e; haut = e * .7; B.aile = .5 * e; }
      else if (acte === "gratte"){ const g = s(ta * 30) * e; P[sens > 0 ? "arG" : "arD"] = [-1 * e + g * .22, .55 * e + g * .3]; B.tz = -sens * .3 * e; B.ty = -sens * .28 * e; B.tx = .1 * e; B.roulis = sens * .05 * e; bas = e * .93; }
      else if (acte === "baille"){ B.tx = -.3 * e; B.cx = -.06 * e; haut = e; bouche = e > .5 ? "ouverte" : "fermee"; ec = 1 + .025 * e; B.or = -.4 * e; }
      else if (acte === "patte"){ const n = sens > 0 ? "avG" : "avD"; P[n] = [(-.95 + s(ta * 9) * .16) * e, (.75 + s(ta * 9 + 1) * .25) * e]; B.tz = sens * .12 * e; B.roulis = -sens * .035 * e; B.tx = .06 * e; }
      else if (acte === "tourne"){ B.ty = sens * .62 * s(Math.min(1, v * 1.15) * PI); B.tz = -sens * .1 * e; B.or = .3 * e; regard.x = sens * .12 * e; }
      else if (acte === "ailes"){ B.aile = .9 * e; w = 3 + 15 * e; ampQ = .1; B.tx = -.08 * e; ec = 1 + .03 * e; y = .02 * e * Math.abs(s(ta * 12)); }
      else if (acte === "queue"){ ampQ = .22 + .5 * e; w = 3 + 9 * e; B.q = .1 + .45 * e; B.torse = s(ta * 9) * .03 * e; B.tz = s(ta * 4.5) * .08 * e; bas = e * .4; bouche = bouches.sourire ? "sourire" : "fermee"; }
    }
    if (geste === "marche"){
      // le corps suit les appuis : il descend sur le pied posé et remonte entre deux ; au galop, le dos bascule d'avant en arrière
      avancer(chemin === undefined ? dt * 1.6 : chemin, dt); w = 9; const f = (phase - appui / 2 - .05 * allure) * PI * 2, elan = Math.min(1, vit / 2.5), jambe = pattes.length ? Math.min(...pattes.map(q => q.a + q.b)) : .2;
      y = -FLECHI * jambe * .8 + (.5 - .5 * c(f * 2)) * jambe * (.12 + .3 * allure) * (calme ? .5 : 1) * elan; B.tangage = (.03 - c(f) * .13 * allure) * k * elan; B.roulis = s(f) * .025 * (1 - allure) * k; B.torse = 0; B.cx = 0; B.tx = (c(f) * .1 * allure - s(f * 2 + .8) * .035) * k; B.ty = 0; B.tz = 0; B.q = .3 + .2 * allure; ampQ = .22 * k; B.or = -.12 - .25 * allure;
      if (!pattes.length) y = .02 + .02 * s(t * 5);
    } else if (geste === "joie"){
      const v = tg / DUREE.joie, h = v < .18 || v > .8 ? 0 : s((v - .18) / .62 * PI);
      y = h * .34 * k; ec = v < .18 ? 1 - s(v / .18 * PI) * .12 * k : v > .8 ? 1 - s((v - .8) / .2 * PI) * .1 * k : 1 + .05 * h * k; ry = calme ? 0 : s(v * PI * 2) * .3;
      B.tangage = -.32 * h * k; B.tx = -.16 * h; B.ty = 0; B.tz = s(tg * 13) * .1 * k; P.avG = P.avD = [-.85 * h, .75 * h]; P.arG = P.arD = [.6 * h, .35 * h]; B.q = .5; ampQ = .55 * k; w = 17; haut = .06; bas = .93; bouche = "ouverte"; B.or = .15; B.aile = .5; B.h = 1;
    } else if (geste === "console"){
      // consolée, ou simplement heureuse : elle se balance, regard doux, et de temps en temps ses yeux rient ; les pieds ne bougent pas
      const f = t * 1.7; ec = 1 + s(f * 2) * .008 * k; B.h = 1; B.bal = s(f) * (O.arG ? .045 : .025) * k; B.tz = s(f - .5) * .085 * k; B.tx = -.03 + s(f * 2) * .015 * k; B.ty = s(t * .4) * .12 * k; B.q = .3; ampQ = .3 * k; w = 4; B.or = .08; B.aile = .08;
      haut = .1; bas = tg % 5.6 > 3.6 ? .93 : .4; bouche = bouches.sourire ? "sourire" : "fermee";
    } else if (geste === "parle"){
      B.tx = s(tg * 7) * .055 * k; B.tz = s(tg * 3.1) * .09 * k; B.ty = s(tg * 1.7) * .12 * k; bouche = s(tg * 15) + s(tg * 9.3) * .7 > -.1 ? "ouverte" : "fermee"; w = 6; B.q = .22;
    } else if (geste === "touche"){
      const v = tg / DUREE.touche, f = (1 - v) * (1 - v); z = -s(Math.min(1, v * 1.5) * PI) * .12 * k; ec = 1 - f * .12 * k; B.tangage = -.14 * (1 - v) * k; B.roulis = s(tg * 40) * .06 * f * k; B.tx = .2 * (1 - v); B.ty = s(tg * 34) * .12 * f; P.avG = P.avD = [-.25 * f, .1]; P.arG = P.arD = [-.2 * f, .1];
      haut = 1; bas = .3; bouche = "ronde"; B.q = -.25; B.or = -.4; ampQ = 0;
    } else if (geste === "attaque" && coup.style){
      // la préparation monte jusqu'au coup, le coup retombe : chaque famille a la sienne, os par os
      const v = tg / coup.duree, l = coup.lance, p = v < l ? s(v / l * PI / 2) : 0, f = v < l ? 0 : Math.max(0, 1 - (v - l) / (1 - l) * 1.5), bat = s(tg * 26), pattes = (av, ar) => { P.avG = P.avD = av; P.arG = P.arD = ar; };
      haut = p * .3; bouche = f > .1 ? "ouverte" : "fermee"; B.q = .4; B.ty = 0; B.or = -.35 * p + .2 * f; w = 12;
      if (coup.style === "lance"){ const g = Math.max(0, s(v * PI * 3)); B.tangage = (-.42 * p + .14 * f) * k; P.avG = [-1.45 * g * k, .8 * g]; P.avD = [-1.45 * (1 - g) * p * k, .8 * (1 - g) * p]; P.arG = P.arD = [.1 * p, .25 * p]; B.tx = -.1 * p + .16 * f; }
      else if (coup.style === "vol"){ B.aile = 1.1; w = v < l ? 24 : 15; pattes([.45, .8], [.6, .5]); B.tangage = (-.25 * p + .3 * f) * k; B.tx = -.22 * p + .1 * f; ampQ = .35 * k; }
      else if (coup.style === "pietine"){ B.tangage = (-.5 * p + .22 * f) * k; pattes([-1.25 * p - .1 * f, .95 * p], [.12 * p, .3 * p + .25 * f]); B.tx = -.15 * p + .24 * f; ec = 1 - .07 * f * k; B.roulis = bat * .04 * f * k; }
      else if (coup.style === "rugit"){ B.tx = -.42 * p + .16 * f; B.tangage = (-.16 * p + .08 * f) * k; B.tz = bat * .07 * f * k; ec = 1 + (.07 * p) * k; pattes([-.2 * p - .55 * f, .2 * f], [.2 * f, .1]); B.q = .75; ampQ = .5 * k; B.or = .25 * p; haut = f * .5; }
      else if (coup.style === "rue"){ const g = s(tg * 17); P.avG = [g * .8 * p - .9 * f, .5 * p]; P.avD = [-g * .8 * p - .9 * f, .5 * p]; P.arG = [-g * .7 * p + 1.25 * f, .4 * p]; P.arD = [g * .7 * p + 1.25 * f, .4 * p]; B.tangage = (-.22 * p + .34 * f) * k; B.tx = -.12 * p; }
      else { pattes([-.55 * p - .3 * f, .15], [.5 * p + .3 * f, .1]); P.avG = [.4 * p, .2]; B.q = .85; ampQ = .7 * k; w = 20; B.tz = s(tg * 13) * .16 * k; B.aile = .6; B.h = f; }
    } else if (geste === "attaque"){
      const v = tg / coup.duree, a = v < .3 ? -s(v / .3 * PI / 2) : v < .5 ? -1 + (v - .3) / .2 * 2 : 1 - (v - .5) / .5, h = v > .3 && v < .7 ? s((v - .3) / .4 * PI) : 0;
      z = (a < 0 ? a * .1 : a * .34) * k; y = h * .14 * k - (a < 0 ? -a * .02 : 0); ec = a < 0 ? 1 + a * .08 * k : 1; B.tangage = (a < 0 ? -a * .16 : -h * .2) * k; B.tx = a < 0 ? -.12 : .1; B.ty = 0;
      P.avG = P.avD = a < 0 ? [-.12, .3] : [-1.05 * h, .35 * h]; P.arG = P.arD = a < 0 ? [-.15, .3] : [.75 * h, .1]; haut = .22; B.q = .35; w = 14; B.or = -.3; B.aile = .6; bouche = a > 0 ? "ouverte" : "fermee";
    } else if (geste === "fatigue"){
      // couchée, le menton bas, les yeux clos
      ec = 1 + s(t * 1.5) * .02; B.couche = 1; P.avG = P.avD = plis.av; P.arG = P.arD = plis.ar; B.cx = .3; B.tx = .02 + s(t * 1.5) * .02; B.ty = .12; B.tz = .07; haut = 1; B.q = -.3; ampQ = .04 * k; w = 1.4; B.or = -.22; bouche = s(t * 1.5) > .3 ? "ronde" : "fermee";
    }
    pris += ((geste === "marche" ? 1 : 0) - pris) * (1 - Math.exp(-dt * 16)); if (pris < .01) pris = 0; if (geste === "marche") y *= pris;
    const vif = DUREE[geste] ? 24 : geste === "marche" ? 30 : 12, g = 1 - Math.exp(-dt * vif);
    for (const n in P){ va(n + "a", P[n][0]); va(n + "b", P[n][1]); }
    for (const n in B) A[n] += (B[n] - A[n]) * g;
    // un ressort : oreilles, mèches et queue suivent le mouvement avec retard
    vy = dt > 0 ? (y - y0) / dt : 0; y0 = y; mouV += (-(mou * 160) - mouV * 13 - (vy - (temps.v || 0)) * 26) * dt; temps.v = vy; mou = Math.max(-.6, Math.min(.6, mou + mouV * dt));
    const resp = 1 + (s(t * 2.3) + .25 * s(t * 4.6 + .6)) * .02 * k;
    corps.position.set(0, (y - A.couche * Math.max(0, infos.ventre - .015)), z); corps.rotation.set(0, ry, A.roulis); corps.scale.set(1 / Math.sqrt(ec), ec, 1 / Math.sqrt(ec));
    O.torse.rotation.set(A.tangage + A.torse, 0, A.bal); O.torse.scale.set(resp, resp, 1);
    if (O.cou) O.cou.rotation.set(A.cx - A.tangage * .55, A.ty * .35, 0);
    O.tete.rotation.set(A.tx - A.cx * .6, A.ty * .65, A.tz);
    // les pieds restent à plat : la dernière articulation défait ce que les autres ont fait
    for (const n in P) if (O[n]){ const a = A[n + "a"], b = A[n + "b"], f = -A.tangage * (n[1] === "v" ? 0 : 1); const m = n[1] === "v" ? retenue + (1 - retenue) * A.h : 1; O[n].rotation.set(a * m + f, 0, bras.length && n[1] === "v" ? 0 : -A.bal); if (O[n + "2"]) O[n + "2"].rotation.set(b * m, 0, 0); if (O[n + "3"]) O[n + "3"].rotation.x = -(a + b) * m * (A.couche > .5 ? plis.pied : .75); }
    if (pris) poserPattes(y, A.tangage + A.torse);
    for (const v of bras) v.b.quaternion.multiply(qt.slerpQuaternions(unite, v.q, A.h));
    for (const v of sourcils){ v.b.position.set(v.p.x + v.d[0] * A.h, v.p.y + v.d[1] * A.h, v.p.z + v.d[2] * A.h); v.b.rotation.z = v.r * A.h; }
    larmes.forEach(({b, f}, i) => { const v = 1 + s(t * 2.2 + i * 1.7) * .05 * (1 - A.h) * (f[0] ? 0 : 1); b.scale.set(...f.map(e => e || A.h < .985 ? v + (e - v) * A.h : 0)); });
    const oreille = (n, sg) => { if (O["oreille" + n]) O["oreille" + n].rotation.set(A.or * -.8 + mou * .7 - (tic < 0 && cote === sg ? s(-tic / .35 * PI) * .25 * k : 0), 0, -sg * (A.or * .5 + mou * .5 + s(t * 1.3 + sg) * .02 * k)); };
    oreille("G", -1); oreille("D", 1);
    queue.forEach((b, i) => b.rotation.set(-(A.q * .45 - mou * .5) / (1 + i * .3) , s(t * w * .62 - i * .75) * ampQ * (1 + i * .25), s(t * w * .62 - i * .75 - .6) * ampQ * .25));
    meches.forEach((b, i) => b.rotation.set(s(t * 1.9 + i * 2.1) * .03 * k + mou * .22, 0, s(t * 1.5 + i * 2.1) * .025 * k));
    for (const [n, sg] of [["aileG", 1], ["aileD", -1]]) if (O[n]) O[n].rotation.set(0, sg * (.05 + s(t * w * .8) * (.06 + A.aile * .5) * k), -sg * s(t * w * .8 - .5) * (.05 + A.aile * .6) * k);
    orbites.forEach((b, i) => { const q = k0[i], a = q.a + t * (calme ? .25 : .7) * (geste === "attaque" ? 1.4 : 1); b.position.set(centre[0] + s(a) * q.r, q.y + s(t * 1.6 + i * 2) * .025, centre[2] + c(a) * q.r); if (infos.droites) b.rotation.set(0, t * .5 + i, s(t * 1.3 + i) * .06); else if (!faces.has(b.name)) b.rotation.set(t * .5 + i, t * .8, 0); else { b.quaternion.identity(); if (vue) b.quaternion.copy(corps.getWorldQuaternion(q1).invert()).multiply(qc); b.rotateZ(s(t * 1.2 + i * 2) * .16); } });
    // le visage
    const plisse = haut || infos.oeil.lourd, batt = clin < 0 && !haut && !bas ? s(Math.min(1, -clin / .17) * PI) : 0;
    fermeture += (Math.max(plisse, batt) - fermeture) * (batt ? 1 : 1 - Math.exp(-dt * 20)); u.uHaut.value = fermeture; u.uBas.value += (Math.max(bas, batt * .12) - u.uBas.value) * (1 - Math.exp(-dt * 22)); u.uRegard.value.lerp(regard, 1 - Math.exp(-dt * 14));
    for (const n in bouches) if (bouches[n]) bouches[n].visible = n === bouche;
  }
  temps(0);
  return {objet, hauteur, temps, jouer, geste: () => geste, foulee: () => foulee * echelle, vie: n => { if (VIE[n]) { acte = n; ta = 0; sens = 1; } }};
}
