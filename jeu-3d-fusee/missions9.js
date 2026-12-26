// Mission fusée — la série difficile : la gravité et les orbites. Les vols suivent la vraie loi (orbites.js) ; les engins sont dessinés
// bien plus gros que nature, sinon on ne les verrait pas. Tout se passe dans le plan de l'écran, la Terre au milieu.
import { THREE, V3, E, Son, viser, anime, attends, cam, mel, chaque, promesse } from './moteur.js';
import { G, astres, aller, acteur, orbite, RT, allume } from './monde.js';
import { etat, consigne, aide, cacheAide, explique, choisir, bouton, toucher, tableau, jauge, glissiere, actions, fete } from './interface.js';
import { RAYON, G_MONDES, QUESTIONS, ronde, periode, chute, orbiteDe, vol, jugeRonde, jugeRelais, RELAIS, jugeFuite, JOUR, jugeFixe, vHaut, jugeArrondi, AVANCE, STATION, retard, jugeRattrape, LUNE, VOYAGE, PAR_JOUR, versLune, jugeLune } from './orbites.js';

const $ = id => document.getElementById(id), v3 = (x, y, z) => new V3(x, y, z), droit = k => k;
const nombre = n => String(Math.round(n)).replace(/\B(?=(\d{3})+(?!\d))/g, '\u202f'), virgule = (x, n = 1) => x.toFixed(n).replace('.', ',');
const VERT = 0x7dffb0, OR = 0xffd36a, BLEU = 0x8fc8ff, CORAIL = 0xff8a6a;
let U = 30 / RAYON, banc = null, trace = null, axe0 = null, station0 = null;      // U : combien d'unités de la scène pour un kilomètre

// ------------------------------------------------------------------ le décor
function vide() { if (banc) for (const o of [...banc.children]) { banc.remove(o); o.traverse(x => { if (x.geometry) x.geometry.dispose(); if (x.material) { if (x.material.map) x.material.map.dispose(); x.material.dispose(); } }); } }
export function nettoie9() {
  if (!axe0) return;
  vide(); trace = null; astres.axe.rotation.copy(axe0); astres.pivot.rotation.set(0, 0, 0); G.capsule.scale.setScalar(1); allume('capsule', 0);
  G.station.scale.setScalar(1); G.station.position.copy(station0); G.station.rotation.set(0, 0, 0);
}
/** Prépare la scène ; rayon : celui de la Terre dans la scène (0 : pas de Terre). */
function decor(rayon) {
  if (!axe0) { axe0 = astres.axe.rotation.clone(); station0 = G.station.position.clone(); banc = acteur(new THREE.Group()); }
  nettoie9();
  aller('espace', { terre: rayon ? [0, 0, 0, rayon / RT] : null, lune: null, sol: [.35, .5, .8] });
  banc.visible = true; G.station.visible = false; orbite.v = 0;
}
const mince = (couleur, opacite = 1) => new THREE.MeshBasicMaterial({ color: couleur, transparent: opacite < 1, opacity: opacite, toneMapped: false, depthWrite: opacite === 1 });
const plein = couleur => new THREE.MeshStandardMaterial({ color: couleur, roughness: .6 });
function pose(o, x = 0, y = 0, z = 0) { o.position.set(x, y, z); banc.add(o); return o; }
/** Cadre un cercle de `r` unités autour de (x, y), entre la consigne et les boutons, quelle que soit la forme de l'écran. */
function cadre(r, direct, x = 0, y = 0) {
  const dist = r / (Math.tan(THREE.MathUtils.degToRad(cam.fov / 2)) * Math.min(.6, cam.aspect * .92));
  viser({ cible: v3(x, y + (cam.aspect > 1 ? r * .1 : 0), 0), dist, az: .1, el: .08, champ: 40 }, direct); return dist;
}
const anneau = (km, couleur, d, op = .8) => pose(new THREE.Mesh(new THREE.TorusGeometry(km * U, d * .0022, 6, 160), mince(couleur, op)));
/** Une bande entre deux altitudes : là où l'orbite doit passer. */
const bande = (a, b, couleur) => pose(new THREE.Mesh(new THREE.RingGeometry((RAYON + a) * U, (RAYON + b) * U, 128), Object.assign(mince(couleur, .28), { side: THREE.DoubleSide })), 0, 0, -.1);
function mot(t, taille, couleur = '#fff') {
  const c = document.createElement('canvas'), x = c.getContext('2d'), f = '800 64px "Baloo 2", system-ui, sans-serif'; x.font = f; c.width = Math.ceil(x.measureText(t).width) + 40; c.height = 88;
  x.font = f; x.textAlign = 'center'; x.textBaseline = 'middle'; x.lineWidth = 12; x.lineJoin = 'round'; x.strokeStyle = '#0d1228'; x.strokeText(t, c.width / 2, 46); x.fillStyle = couleur; x.fillText(t, c.width / 2, 46);
  const m = new THREE.CanvasTexture(c); m.colorSpace = THREE.SRGBColorSpace;
  const s = new THREE.Sprite(new THREE.SpriteMaterial({ map: m, depthTest: false, transparent: true, toneMapped: false })); s.scale.set(taille * c.width / c.height, taille, 1); s.renderOrder = 8; return s;
}
function satellite(couleur, taille) {
  const g = new THREE.Group(); g.add(new THREE.Mesh(new THREE.BoxGeometry(1, 1, 1), plein(couleur)));
  for (const s of [-1, 1]) { const a = new THREE.Mesh(new THREE.BoxGeometry(1.8, .9, .08), plein(0x2d5fc4)); a.position.x = s * 1.6; g.add(a); }
  g.scale.setScalar(taille); return pose(g);
}
function traine(d) {
  const geo = new THREE.BufferGeometry().setAttribute('position', new THREE.BufferAttribute(new Float32Array(1500 * 3), 3));
  trace = pose(new THREE.Points(geo, new THREE.PointsMaterial({ color: OR, size: Math.max(4, innerHeight / 170), sizeAttenuation: false, toneMapped: false }))); trace.frustumCulled = false; geo.setDrawRange(0, 0);
  G.capsule.visible = true; G.capsule.scale.setScalar(d * .026);
}
/** Pose la capsule au point (x, y) en km, tournée dans le sens (vx, vy). */
function capsule(x, y, vx, vy) { G.capsule.position.set(x * U, y * U, 0); G.capsule.rotation.z = Math.atan2(vy, vx) + Math.PI; }
/** Joue un vol : pts en km, à intervalles réguliers (la capsule va donc vraiment plus vite en bas qu'en haut). f(k) : ce qui bouge avec elle. */
async function joue(pts, duree, f) {
  const n = pts.length, a = trace.geometry.attributes.position; pts.forEach((p, i) => a.setXYZ(i, p[0] * U, p[1] * U, 0)); a.needsUpdate = true;
  await anime(duree, k => {
    const x = k * (n - 1), i = Math.min(n - 2, Math.floor(x)), r = x - i, p = pts[i], q = pts[i + 1];
    trace.geometry.setDrawRange(0, i + 1); capsule(mel(p[0], q[0], r), mel(p[1], q[1], r), q[0] - p[0], q[1] - p[1]);
    const h = Math.hypot(p[0], p[1]) - RAYON; jauge('alt', 0, nombre(Math.max(0, h)) + ' km'); if (f) f(k, h);
  }, droit, true);
}
/** Un curseur et un bouton : on règle, on essaie, on regarde ce qui arrive ; essai(v) rend l'explication s'il faut recommencer. */
async function regler(o) {
  let val = o.val;
  while (true) {
    glissiere(o.nom, o.min, o.max, val, o.pas, o.affiche, v => { val = v; if (o.change) o.change(v); });
    await bouton(o.bouton); $('glisse').hidden = true; cacheAide();
    const t = await o.essai(val);
    if (!t) break;
    aide(t); await attends(1.6); if (o.remet) o.remet(val);
  }
  if (E.avis) E.avis(true);
  Son.oui(); return val;
}
async function question(n) { const q = QUESTIONS[n]; etat.etape = n; consigne(q.q); await choisir(q.c); cacheAide(); }
async function fin(ou) { await fete(ou, 60); await attends(1.4); }
const poussee = async (d = .7) => { allume('capsule', 1); Son.moteur(.35, true); await attends(d); allume('capsule', 0); Son.moteur(0); };

// ------------------------------------------------------------------ 1. la chute libre
async function chutes() {
  decor(0);
  const H = 20, mondes = [['terre', 'Terre', 0x3f8fd8, -9], ['mars', 'Mars', 0xc8643a, 0], ['lune', 'Lune', 0xa9a9b2, 9]], billes = {}, lieux = {};
  for (const [n, nom, c, x] of mondes) {
    const g = lieux[n] = pose(new THREE.Group(), x, 0, 0), sol = new THREE.Mesh(new THREE.CylinderGeometry(3.4, 3.4, .8, 48), plein(c)); sol.position.y = -.4; g.add(sol);
    const mat = new THREE.Mesh(new THREE.CylinderGeometry(.12, .12, H + 2, 12), plein(0xe8ecf4)); mat.position.set(-1.7, H / 2 + 1, -1); g.add(mat);
    for (let h = 5; h <= H; h += 5) { const t = new THREE.Mesh(new THREE.BoxGeometry(1.5, .14, .14), plein(OR)); t.position.set(-1.1, h, -1); g.add(t); }
    const m = mot(nom, 3); m.position.set(0, -2.6, 0); g.add(m);
    billes[n] = pose(new THREE.Mesh(new THREE.SphereGeometry(1, 32, 24), plein(CORAIL)), x, H + 1, 0);
  }
  cadre(13.5, true, 0, 8.6);
  const lache = async (liste, T) => {      // liste : [objet, rayon, gravité, nom de la jauge]
    const sons = new Set();
    await anime(T + .5, k => { const t = k * (T + .5); for (const [o, r, g, j] of liste) { const tt = chute(H, g), h = Math.max(0, H - g * t * t / 2); o.position.y = h + r; if (j) jauge(j, 0, virgule(Math.min(t, tt)) + ' s', t >= tt ? 'bon' : ''); if (t >= tt && !sons.has(o)) { sons.add(o); Son.sourd(); } } }, droit, true);
  };
  etat.etape = 'chute';
  consigne('Trois billes pareilles vont tomber de 20 mètres, en même temps, sur trois mondes. Touche celle qui arrivera en bas la première.');
  await toucher(mondes.map(([n, nom]) => ({ nom: n, objet: billes[n], aussi: [lieux[n]], bon: n === 'terre',
    aide: n === 'lune' ? 'La Lune est petite : elle attire six fois moins fort que la Terre. Sa bille tombera au ralenti.' : 'Mars est plus petite que la Terre : elle attire presque trois fois moins fort. Cherche celle qui attire le plus !' })));
  cacheAide(); consigne('Regarde bien les chronomètres !');
  tableau(mondes.map(([n, nom]) => ({ id: n, nom, sansBarre: true })));
  await lache(mondes.map(([n]) => [billes[n], 1, G_MONDES[n], n]), chute(H, G_MONDES.lune));
  await explique('Sur Terre, 2 secondes. Sur Mars, un peu plus de 3. Sur la Lune, 5 ! Plus un monde attire fort, plus la chute est rapide.');
  tableau(null);
  await question('vitesse'); await explique(QUESTIONS.vitesse.r);
  // la bille et le boulet, sur la Lune
  billes.terre.visible = billes.mars.visible = false; const lourd = pose(new THREE.Mesh(new THREE.SphereGeometry(1.5, 32, 24), plein(0x59617a)), 10.4, H + 1.5, 0); billes.lune.scale.setScalar(.6); billes.lune.position.set(7.9, H + .6, 0);
  await question('boulet'); await lache([[billes.lune, .6, G_MONDES.lune], [lourd, 1.5, G_MONDES.lune]], chute(H, G_MONDES.lune));
  await explique(QUESTIONS.boulet.r);
  await question('jupiter'); await explique(QUESTIONS.jupiter.r);
  await fin(v3(0, 10, 2));
}

// ------------------------------------------------------------------ 2. la bonne vitesse
async function vitesses() {
  U = 30 / RAYON; decor(30);
  let d = cadre(46, true), ring = bande(100, 1000, VERT);
  const but = [ring]; traine(d);
  const remet = () => { trace.geometry.setDrawRange(0, 0); capsule(0, RAYON + 400, 1, 0); jauge('alt', 0, '400 km'); }, vis = r => { d = cadre(r); G.capsule.scale.setScalar(d * .026); };
  tableau([{ id: 'alt', nom: 'Altitude', sansBarre: true }]); remet();
  const tire = async (v, tours = 1) => {
    const o = orbiteDe(400, v), long = o.tour === Infinity ? 40000 : Math.min(o.tour * tours, 60000), r = vol(400, v, long); await poussee(.4);
    if (o.haut > 3000) vis(o.haut === Infinity ? 330 : Math.min(330, (o.haut + RAYON) * U * 1.05));
    await joue(r.pts, r.sol ? 1.5 + r.pts.length / 120 : 6); if (r.sol) Son.sourd(); return o;
  };
  const reg = { nom: 'Vitesse', min: 6, max: 12, val: 6.5, pas: .1, affiche: v => virgule(v) + ' km/s', bouton: 'Lancer !' };
  etat.etape = 'ronde';
  consigne('Ta capsule est à 400 km d’altitude. Trouve la vitesse qui la garde dans la bande verte pendant tout un tour.');
  await regler({ ...reg, remet: () => { remet(); vis(46); }, essai: async v => { const j = jugeRonde(v), o = await tire(v); return !j ? '' : j < 0 ? `À ${virgule(v)} km/s, c’est trop lent : la Terre l’attire et elle retombe dans l’air. Va plus vite.` : o.haut === Infinity ? `À ${virgule(v)} km/s, la capsule s’en va et ne revient plus ! Ralentis beaucoup.` : `À ${virgule(v)} km/s, elle monte jusqu’à ${nombre(Math.round(o.haut / 100) * 100)} km : c’est trop vite pour un cercle.`; } });
  await explique('Environ 7,7 km/s, c’est-à-dire 28 000 km/h ! La capsule tombe sans arrêt, mais le sol, tout rond, se dérobe sous elle.');
  but.forEach(o => { banc.remove(o); }); const relais = satellite(CORAIL, 5); relais.position.set(0, -(RAYON + RELAIS) * U, 0); const nom = pose(mot('Relais', 11), 0, -(RAYON + RELAIS) * U - 11, 0);
  remet(); vis(92); etat.etape = 'relais';
  consigne('De l’autre côté de la Terre, un satellite relais t’attend à 10 000 km d’altitude. À quelle vitesse lancer la capsule pour monter jusqu’à lui ?');
  await regler({ ...reg, val: 7.7, remet: () => { remet(); vis(92); }, essai: async v => { const j = jugeRelais(v), o = await tire(v, j ? 1 : .5), h = nombre(Math.round(o.haut / 100) * 100); return !j ? '' : j < 0 ? (o.bas < 100 ? 'Trop lent : la capsule retombe. Il faut aller plus vite que pour le cercle.' : `Elle ne monte qu’à ${h} km. Un peu plus vite !`) : o.haut === Infinity ? 'La capsule part pour toujours ! C’est beaucoup trop vite.' : `Elle monte jusqu’à ${h} km : tu passes au-dessus du relais. Un peu moins vite.`; } });
  await explique('Rendez-vous réussi ! En allant un peu plus vite que pour le cercle, l’orbite s’allonge : on monte très haut de l’autre côté.');
  relais.visible = nom.visible = false; remet(); vis(110); etat.etape = 'fuite';
  consigne('Et pour quitter la Terre sans jamais retomber ? Trouve la plus petite vitesse qui suffit.');
  await regler({ ...reg, val: 9, remet: () => { remet(); vis(110); }, essai: async v => { const j = jugeFuite(v), o = await tire(v); return !j ? '' : j < 0 ? (o.bas < 100 ? 'Elle retombe ! Il faut aller bien plus vite.' : `Elle s’éloigne jusqu’à ${nombre(Math.round(o.haut / 1000) * 1000)} km… mais la Terre finit par la ramener. Plus vite !`) : 'Ça marche : elle ne revient plus ! Mais tu brûles trop de carburant. Trouve une vitesse plus petite qui suffit encore.'; } });
  await explique('Presque 11 km/s : c’est la vitesse de libération. La Terre freine toujours la capsule, mais de moins en moins, sans jamais l’arrêter.');
  await question('carre'); await explique(QUESTIONS.carre.r);
  await fin(v3(0, 40, 0));
}

// ------------------------------------------------------------------ 3. plus haut, plus lent
async function hauteurs() {
  U = 30 / RAYON; decor(30);
  let d = cadre(130, true); const S = [[400, 'A', OR], [8000, 'B', VERT], [20200, 'C', BLEU]].map(([alt, n, c], i) => { anneau(RAYON + alt, c, d, .5); const s = satellite(c, 5), m = mot(n, 14, '#fff'); banc.add(m); return { alt, n, s, m, a: 1.2 + i * 2.1, w: 2 * Math.PI / periode(RAYON + alt) }; });
  const vite = 280, bouge = chaque(dt => { for (const x of S) { x.a -= x.w * vite * dt; const r = (RAYON + x.alt) * U; x.s.position.set(Math.cos(x.a) * r, Math.sin(x.a) * r, 0); x.s.rotation.z = x.a; x.m.position.set(Math.cos(x.a) * (r + 13), Math.sin(x.a) * (r + 13), 1); } });
  etat.etape = 'rapide';
  consigne('Trois satellites tournent autour de la Terre, à leur vraie allure (en accéléré). Touche celui qui finit son tour en premier.');
  await toucher(S.map(x => ({ nom: x.n, objet: x.s, aussi: [x.m], bon: x.n === 'A', marge: 60, aide: x.n === 'C' ? 'C est le plus haut : son chemin est le plus long, et il avance le plus lentement. Il lui faut 12 heures !' : 'B met presque 5 heures pour un tour. Un autre est encore plus rapide.' })));
  cacheAide(); await explique('A, le plus bas : 1 h 30 à peine. B met presque 5 heures, et C, un satellite de GPS, 12 heures. Plus c’est haut, plus c’est lent !');
  await question('huit'); await explique(QUESTIONS.huit.r);
  // le satellite fixe : on regarde la Terre depuis le pôle Nord, elle tourne sous nos yeux
  bouge(); vide(); astres.axe.rotation.set(0, 0, 0); astres.pivot.rotation.set(Math.PI / 2, 0, 0);
  const tour0 = astres.terre.rotation.y, nu0 = astres.nuages.rotation.y, sat = satellite(OR, 9), ant = pose(new THREE.Group()), lien = pose(new THREE.Mesh(new THREE.BoxGeometry(1, 1.6, 1.6), mince(VERT, .8)));
  const mat = new THREE.Mesh(new THREE.CylinderGeometry(.9, 2, 9, 12), plein(CORAIL)); mat.position.y = 34; const plat = new THREE.Mesh(new THREE.SphereGeometry(5, 24, 12, 0, 6.3, 0, 1.2), Object.assign(plein(0xffffff), { side: THREE.DoubleSide })); plat.rotation.x = Math.PI; plat.position.y = 43; ant.add(mat, plat);
  let alt = 10000, an = 0, as = 0;
  const place = () => {      // an, as : les tours de l'antenne et du satellite (dans le sens de la Terre vue du nord)
    const r = (RAYON + alt) * U; ant.rotation.z = an; astres.terre.rotation.y = tour0 + an; astres.nuages.rotation.y = nu0 + an; sat.position.set(-Math.sin(as) * r, Math.cos(as) * r, 0); sat.rotation.z = as;
    const e = Math.abs(((as - an) % (2 * Math.PI) + 3 * Math.PI) % (2 * Math.PI) - Math.PI); lien.visible = e < .22; lien.scale.x = Math.max(1, r - 45); lien.position.set(-Math.sin(as) * (r + 45) / 2, Math.cos(as) * (r + 45) / 2, 0); lien.rotation.z = as + Math.PI / 2;
  };
  const monte = () => { d = cadre(Math.max(110, (RAYON + alt) * U * 1.06)); sat.scale.setScalar(d * .02); ant.children.forEach((o, i) => { o.scale.setScalar(d / 300); o.position.y = 30 + (i ? 12 : 4) * d / 300; }); }; place(); monte(); etat.etape = 'fixe';
  consigne('Vue du pôle Nord : la Terre fait un tour en 24 heures. À quelle hauteur placer le satellite pour qu’il reste toujours au-dessus de l’antenne ?');
  await regler({ nom: 'Altitude', min: 2, max: 60, val: 10, pas: 1, affiche: v => nombre(v * 1000) + ' km', bouton: 'Essayer', change: v => { alt = v * 1000; place(); monte(); }, remet: () => { an = as = 0; place(); },
    essai: async () => {
      const T = periode(RAYON + alt), j = jugeFixe(alt); await anime(j ? 6 : 7, k => { an = k * 2 * Math.PI; as = k * JOUR / T * 2 * Math.PI; place(); }, droit, true);
      return !j ? '' : j < 0 ? `Il fait un tour en ${virgule(T / 3600)} heures : il tourne plus vite que la Terre et dépasse l’antenne. Place-le plus haut.` : `Il met ${virgule(T / 3600)} heures pour un tour : la Terre tourne plus vite que lui. Place-le plus bas.`;
    } });
  await explique('Près de 36 000 km ! Il fait son tour en même temps que la Terre : vu du sol, il ne bouge pas. Les paraboles de télévision visent ces satellites.');
  astres.terre.rotation.y = tour0; astres.nuages.rotation.y = nu0;
  await fin(sat.position.clone());
}

// ------------------------------------------------------------------ 4. changer d'orbite
async function transfert() {
  U = 30 / RAYON; decor(30);
  let d = cadre(92, true); anneau(RAYON + 400, BLEU, d); anneau(RAYON + RELAIS, VERT, d); traine(d);
  const remet = () => { trace.geometry.setDrawRange(0, 0); capsule(0, RAYON + 400, 1, 0); jauge('vit', 0, virgule(ronde(400)) + ' km/s'); jauge('alt', 0, '400 km'); };
  tableau([{ id: 'alt', nom: 'Altitude', sansBarre: true }, { id: 'vit', nom: 'Vitesse', sansBarre: true }]); remet(); etat.etape = 'monter';
  const vit = (v0, r0) => (k, h) => jauge('vit', 0, virgule(Math.sqrt(Math.max(0, v0 * v0 + 2 * 398600.44 * (1 / (RAYON + h) - 1 / r0)))) + ' km/s');
  consigne('Tu tournes sur le cercle bleu. Il faut passer sur le cercle vert, à 10 000 km. Combien de vitesse ajouter pour monter jusqu’à lui ?');
  const reg = { nom: 'En plus', min: 0, max: 3, pas: .1, affiche: v => '+ ' + virgule(v) + ' km/s', bouton: 'Moteur !' };
  await regler({ ...reg, val: .5, remet: () => { remet(); d = cadre(92); }, essai: async dv => {
    const v = ronde(400) + dv, o = orbiteDe(400, v), j = jugeRelais(v); await poussee(); if (o.haut > 12000) cadre(Math.min(330, (o.haut + RAYON) * U));
    await joue(vol(400, v, Math.min(o.tour / 2, 40000)).pts, 5, vit(v, RAYON + 400));
    return !j ? '' : j < 0 ? `Tu montes seulement à ${nombre(Math.round(o.haut / 100) * 100)} km. Ajoute plus de vitesse.` : 'Tu dépasses de loin le cercle vert. Ajoute moins de vitesse.'; } });
  const haut = () => { capsule(0, -(RAYON + RELAIS), -1, 0); jauge('alt', 0, nombre(RELAIS) + ' km'); jauge('vit', 0, virgule(vHaut()) + ' km/s'); };
  haut(); await explique('Te voilà sur le cercle vert… pour un instant seulement !'); await question('retombe'); await explique(QUESTIONS.retombe.r);
  etat.etape = 'arrondir';
  consigne('Tu arrives en haut, à 3,8 km/s. Donne le deuxième coup de moteur pour rester sur le cercle vert.');
  await regler({ ...reg, val: .3, remet: () => { trace.geometry.setDrawRange(0, 0); haut(); cadre(92); }, essai: async dv => {
    const v = vHaut() + dv, o = orbiteDe(RELAIS, v), j = jugeArrondi(dv), r = vol(RELAIS, v, Math.min(o.tour, 90000)); await poussee(); if (o.haut > 16000) cadre(Math.min(330, (o.haut + RAYON) * U));
    await joue(r.pts.map(p => [-p[0], -p[1]]), 6, vit(v, RAYON + RELAIS));
    return !j ? '' : j < 0 ? `Pas assez : tu redescends à ${nombre(Math.max(0, Math.round(o.bas / 100) * 100))} km. Pousse un peu plus.` : o.haut === Infinity ? 'Bien trop fort : tu quittes la Terre !' : `Trop fort : tu montes à ${nombre(Math.round(o.haut / 100) * 100)} km de l’autre côté.`; } });
  await explique('Deux coups de moteur, et te voilà sur la nouvelle orbite. Les satellites montent vraiment à leur place comme cela.');
  tableau(null); await question('paradoxe'); await explique(QUESTIONS.paradoxe.r);
  await fin(G.capsule.position.clone());
}

// ------------------------------------------------------------------ 5. rattraper la station
async function rattraper() {
  U = 30 / RAYON; decor(30);
  const r = RAYON + STATION, T = periode(r); let d = cadre(56, true); anneau(r, BLEU, d); traine(d); const s = G.station; s.visible = true; s.scale.setScalar(d * .0075);
  const station = deg => { const a = deg * Math.PI / 180; s.position.set(Math.sin(a) * r * U, Math.cos(a) * r * U, 0); s.rotation.z = -a; };
  const remet = () => { trace.geometry.setDrawRange(0, 0); capsule(0, r, 1, 0); station(AVANCE); jauge('ecart', 0, nombre(ecart(AVANCE)) + ' km'); cadre(56); }, ecart = deg => Math.round(Math.abs(deg) * Math.PI / 180 * r / 10) * 10;
  tableau([{ id: 'alt', nom: 'Altitude', sansBarre: true }, { id: 'ecart', nom: 'Station à', sansBarre: true }]); jauge('alt', 0, nombre(STATION) + ' km'); remet();
  const tour = async dv => { const v = ronde(STATION) - dv / 1000, o = orbiteDe(STATION, v); await poussee(.5); if (o.haut > 3500) cadre((o.haut + RAYON) * U * 1.1);
    await joue(vol(STATION, v, o.tour).pts, 7, k => station(AVANCE + 360 * k * o.tour / T)); const e = retard(dv); jauge('ecart', 0, nombre(ecart(e)) + ' km'); return e; };
  etat.etape = 'manoeuvre';
  consigne('La station est devant toi, sur la même orbite, à la même vitesse. Tu veux la rattraper en un tour. Que fais-tu ?');
  while (true) {
    etat.attente = 'actions';
    const f = await promesse(ok => actions([{ t: 'J’accélère', id: 'mAccelerer', f: () => ok(-140) }, { t: 'Je freine', id: 'mFreiner', f: () => ok(140) }, { t: 'J’attends', id: 'mAttendre', f: () => ok(0) }]));
    actions(null); cacheAide(); const e = await tour(f); if (f > 0) break;
    aide(f ? `Raté : elle est maintenant à ${nombre(ecart(e))} km ! En accélérant, tu es monté plus haut, et ton tour a duré plus longtemps.` : 'Rien n’a changé : même orbite, même vitesse, même distance. Il faut changer d’orbite.');
    await attends(2); remet();
  }
  if (E.avis) E.avis(true);
  Son.oui(); await explique('Surprenant, non ? En freinant, tu descends. Plus bas, le tour est plus court et tu vas plus vite : tu rattrapes la station !');
  remet(); etat.etape = 'dosage'; station(AVANCE);
  consigne('À toi de doser le freinage. Après un tour, il faut arriver juste à côté de la station.');
  await regler({ nom: 'Freinage', min: 0, max: 300, val: 50, pas: 10, affiche: v => v + ' m/s', bouton: 'Freiner', remet, essai: async dv => { const j = jugeRattrape(dv), e = await tour(dv); return !j ? '' : j < 0 ? `La station est encore ${nombre(ecart(e))} km devant. Freine plus fort, pour passer plus bas.` : `Tu l’as dépassée de ${nombre(ecart(e))} km ! Freine moins fort.`; } });
  await explique('Pile au rendez-vous !'); await question('rester'); await explique(QUESTIONS.rester.r);
  trace.geometry.setDrawRange(0, 0); await poussee(.5); await joue(vol(STATION, ronde(STATION), T).pts, 6, k => station(6 + 360 * k)); await fin(s.position.clone());
}

// ------------------------------------------------------------------ 6. viser la Lune
async function viserLune() {
  U = 200 / LUNE; decor(13);
  const d = cadre(215, true), L = astres.lune, rad = Math.PI / 180, A0 = 60; anneau(LUNE, BLEU, d, .5); traine(d); L.visible = true; L.scale.setScalar(9);
  const lune = jours => { const a = (A0 + jours * PAR_JOUR) * rad; L.position.set(Math.cos(a) * 200, Math.sin(a) * 200, 0); return a; };
  const but = pose(new THREE.Mesh(new THREE.TorusGeometry(15, 1.6, 8, 40), mince(VERT))), rayon = pose(new THREE.Mesh(new THREE.BoxGeometry(1, 1, 1), mince(VERT, .55))), route = versLune();
  const fin0 = route.pts[route.pts.length - 1], a0 = Math.atan2(fin0[1], fin0[0]);
  const vise = av => { const a = (A0 + av) * rad; but.position.set(Math.cos(a) * 200, Math.sin(a) * 200, 0); rayon.scale.x = 172; rayon.position.set(Math.cos(a) * 99, Math.sin(a) * 99, -1); rayon.rotation.z = a; };
  const tourne = av => { const b = (A0 + av) * rad - a0, c = Math.cos(b), s = Math.sin(b); return route.pts.map(p => [p[0] * c - p[1] * s, p[0] * s + p[1] * c]); };
  const remet = () => { trace.geometry.setDrawRange(0, 0); G.capsule.visible = false; lune(0); jauge('jour', 0, '0'); }; tableau([{ id: 'jour', nom: 'Jour', sansBarre: true }]); remet(); etat.etape = 'viser';
  consigne('Le voyage dure 3 jours. Pendant ce temps, la Lune avance de 13° par jour. De combien de degrés faut-il viser devant elle ?');
  await regler({ nom: 'Devant la Lune', min: 0, max: 90, val: 0, pas: 1, affiche: v => v + '°', bouton: 'Partir !', change: vise, remet, essai: async av => {
    G.capsule.visible = true; const j = jugeLune(av); Son.moteur(.35, true); anime(1, null).then(() => Son.moteur(0), () => {});
    await joue(tourne(av), 8, k => { lune(k * VOYAGE); jauge('jour', 0, virgule(k * VOYAGE)); });
    return !j ? '' : j < 0 ? 'Trop tard : la Lune est déjà passée. Compte combien de degrés elle parcourt en 3 jours, et vise plus en avant.' : 'Trop en avant : tu arrives avant la Lune. 13° par jour, pendant 3 jours, cela fait…'; } });
  await explique('3 × 13 = 39° ! On ne vise pas la Lune, on vise l’endroit où elle sera. Comme pour lancer un ballon à quelqu’un qui court.');
  rayon.visible = but.visible = false; tableau(null); await question('arrivee');
  // le moteur freine : la capsule se met à tourner autour de la Lune
  const c = L.position.clone(), a1 = Math.atan2(-c.y, -c.x), p0 = G.capsule.position.clone(); trace.visible = false; G.capsule.scale.setScalar(2.6);
  viser({ cible: c, dist: d * .16 }); const pres = k => { const a = a1 - k * 4 * Math.PI, r = mel(p0.distanceTo(c) || 0, 16, Math.min(1, k * 6)); G.capsule.position.set(c.x + Math.cos(a) * r, c.y + Math.sin(a) * r, 6 * Math.min(1, k * 6)); G.capsule.rotation.z = a - Math.PI / 2 + Math.PI; };
  allume('capsule', 1); const vole = anime(9, pres, droit, true); await explique(QUESTIONS.arrivee.r); allume('capsule', 0); await vole;
  await fin(G.capsule.position.clone());
}

export const ICO9 = {
  chute: '<path d="M8 42h32"/><circle class="plein" cx="24" cy="29" r="6"/><path d="M24 5v12M15 9v8M33 9v8"/>',
  orbite: '<circle class="plein" cx="24" cy="24" r="8"/><circle cx="24" cy="24" r="17"/><path d="M34 6l7 3-4 7"/>',
  satellite: '<path d="M18 18h12v12H18zM4 20h14v8H4zM30 20h14v8H30zM24 18V9"/><circle class="plein" cx="24" cy="7" r="3.5"/>',
  transfert: '<circle class="plein" cx="24" cy="20" r="5"/><circle cx="24" cy="20" r="10"/><path d="M24 10c14 0 17 10 17 16 0 10-8 17-17 17"/><path d="M29 38l-5 5 5 4"/>',
  rattrape: '<path d="M7 36a22 22 0 0 1 34 0"/><path class="plein" d="M10 18h8v9h-8zM29 15h11v11H29z"/><path d="M20 22h6"/>',
  cible: '<circle cx="31" cy="17" r="12"/><circle class="plein" cx="31" cy="17" r="4"/><path d="M5 43l17-17"/>'
};
export const M9 = [
  { titre: 'La chute libre', ico: 'chute', jouer: chutes, bravo: 'La gravité accélère tout ce qui tombe, léger ou lourd, et chaque monde attire à sa façon.' },
  { titre: 'La bonne vitesse', ico: 'orbite', jouer: vitesses, bravo: '7,7 km/s pour tourner en rond, un peu plus pour monter, presque 11 pour partir : tout est une question de vitesse.' },
  { titre: 'Plus haut, plus lent', ico: 'satellite', jouer: hauteurs, bravo: 'Plus un satellite est haut, plus son tour est long. À 36 000 km, il tourne avec la Terre.' },
  { titre: 'Changer d’orbite', ico: 'transfert', jouer: transfert, bravo: 'Un coup de moteur pour monter, un autre pour rester en haut : voilà comment on change d’orbite.' },
  { titre: 'Rattraper la station', ico: 'rattrape', jouer: rattraper, bravo: 'En orbite, il faut freiner pour rattraper ! Plus bas, le tour est plus court.' },
  { titre: 'Viser la Lune', ico: 'cible', jouer: viserLune, bravo: 'Tu as visé l’endroit où la Lune serait trois jours plus tard, puis freiné pour rester avec elle.' }];
