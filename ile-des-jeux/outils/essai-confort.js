// Essai du confort de l'île : le cadre, le toucher, ce qui bouge sur l'eau, le mode allégé, le mouvement réduit, sans WebGL.
// Il complète outils/essai.js (le parcours complet) et se lance de la même façon, le site étant servi à la racine :
//   PORT=8765 node ile-des-jeux/outils/essai-confort.js                 toutes les tailles
//   PORT=8765 node ile-des-jeux/outils/essai-confort.js 390x844         une seule (les tailles peuvent se lancer en parallèle)
//   PORT=8765 node ile-des-jeux/outils/essai-confort.js reste           seulement ce qui ne dépend pas de la taille
// CAPTURES=<dossier> garde des captures. Chaque ligne commence par OK ou ÉCHEC ; le script sort avec le code 1 au moindre ÉCHEC.
const { chromium } = require('playwright');
const ARGS = ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'];
const URL = process.env.ILE_URL || `http://localhost:${process.env.PORT || 8765}/ile-des-jeux/`;
const CAPTURES = process.env.CAPTURES;
const TAILLES = [[390, 844], [844, 390], [1024, 768], [1366, 768]];
let echecs = 0;
const ok = (c, m) => { if (!c) echecs++; console.log((c ? 'OK   ' : 'ÉCHEC') + ' ' + m); };
const liste = (l) => (l.length ? ' — ' + l.join(' ; ') : '');

async function ouvrir(b, l, h, options, avant) {
  const ctx = await b.newContext(Object.assign({ viewport: { width: l, height: h }, hasTouch: true, isMobile: true, reducedMotion: 'reduce' }, options));
  if (avant) await ctx.addInitScript(avant);
  const p = await ctx.newPage();
  p.erreurs = [];
  p.on('pageerror', e => p.erreurs.push('exception : ' + e.message));
  p.on('console', m => { if (/error|warning/.test(m.type()) && !/GL Driver Message|GPU stall/.test(m.text())) p.erreurs.push(m.type() + ' : ' + m.text()); });
  await p.goto(URL);
  return p;
}
const pret = async (p) => {
  await p.waitForFunction(() => window.ileDesJeux && ileDesJeux.etat().images > 3, null, { timeout: 60000 });
  await p.evaluate(() => { document.getElementById('chargement').hidden = true; ileDesJeux.niveau(0, true); });     // le plus léger : l'essai va plus vite
};
const image = (p) => p.evaluate(() => new Promise(o => { const n = ileDesJeux.etat().images + 1; const f = () => (ileDesJeux.etat().images >= n ? o() : requestAnimationFrame(f)); f(); }));
const lieu = (p, n) => p.evaluate((n) => ileDesJeux.lieu(n), n);
const etat = (p) => p.evaluate(() => ileDesJeux.etat());
const libre = (p) => p.evaluate(() => { const b = (s) => document.querySelector(s).getBoundingClientRect(); return { haut: b('.barre').bottom, bas: b('#quartiers').top }; });

// Pour les centaines de touchers, on saute la peinture : la page vit, la caméra et les matrices suivent, seul le rendu logiciel (très lent) manque.
const peindre = (p, oui) => p.evaluate((oui) => { const r = ileDesJeux.renderer; r.vrai = r.vrai || r.render; r.render = oui ? r.vrai : (s, c) => { c.updateMatrixWorld(); s.updateMatrixWorld(); }; }, oui);
const capture = async (p, nom) => { if (!CAPTURES) return; await peindre(p, true); await image(p); await image(p); await p.screenshot({ path: `${CAPTURES}/${nom}.png` }); await peindre(p, false); };

// toucher un lieu depuis la vue où l'on est : combien de touchers pour le choisir ? (0 : raté). Le second tombe `aCote` pixels à côté.
async function choisir(p, nom, aCote) {
  let v = await lieu(p, nom);
  if (v.cache) return 0;
  await p.touchscreen.tap(v.x, v.y); await image(p);
  let e = await etat(p);
  if (e.lieu) return e.lieu === nom ? 1 : 0;
  if (!e.pres) return 0;
  await p.waitForTimeout(520);                             // plus tôt, ce serait un double toucher
  v = await lieu(p, nom);
  await p.touchscreen.tap(v.x + aCote, v.y); await image(p);
  e = await etat(p);
  return e.lieu === nom ? 2 : 0;
}

async function taille(b, l, h) {
  console.log(`\n--- ${l} x ${h} ---`);
  const p = await ouvrir(b, l, h);
  await pret(p);
  await peindre(p, false);
  const z = await libre(p);
  // le cadre : à chaque douzième de tour, chaque lieu est dans l'écran et hors des boutons
  const hors = new Set();
  for (let i = 0; i < 12; i++) {
    (await p.evaluate((a) => { ileDesJeux.tourner(a); return ileDesJeux.lieux(); }, i * Math.PI / 6)).forEach(v => { if (v.x < 8 || v.x > l - 8 || v.y < z.haut || v.y > z.bas) hors.add(v.nom); });
  }
  ok(hors.size === 0, `vue d'ensemble, douze côtés : les ${(await p.evaluate(() => ileDesJeux.lieux())).length} lieux restent dans le cadre, entre les boutons` + liste([...hors]));
  await capture(p, 'ensemble-' + l);
  const boutons = await p.evaluate(() => [...document.querySelectorAll('#quartiers button')].map(b => { const r = b.getBoundingClientRect(); return { n: b.textContent, x: r.left, r: r.right, b: r.bottom, h: r.height }; }));
  ok(boutons.every(b => b.x >= 0 && b.r <= l && b.b <= h && b.h >= 44), 'les cinq boutons de quartier sont entiers à l\'écran, hauts d\'au moins 44 px');
  // chaque lieu, depuis la vue d'ensemble : un ou deux touchers, le second un peu à côté
  const noms = await p.evaluate(() => ileDesJeux.lieux().map(v => v.nom)), rates = [], coups = [0, 0, 0];
  let tours = 0;
  for (const n of noms) {
    await p.evaluate(() => { ileDesJeux.retour(); ileDesJeux.tourner(0.35); }); await image(p);
    if ((await lieu(p, n)).cache) {                       // derrière la montagne ou un autre lieu : on tourne d'abord l'île
      tours++;
      for (let i = 1; i < 12 && (await lieu(p, n)).cache; i++) await p.evaluate((a) => ileDesJeux.tourner(a), 0.35 + i * Math.PI / 6);
      await image(p);
    }
    const c = await choisir(p, n, 10);
    coups[c]++;
    if (!c) rates.push(`${n} (choisi : ${(await etat(p)).lieu})`);
  }
  ok(rates.length === 0, `${noms.length} lieux touchés depuis la vue d'ensemble : ${coups[1]} en un toucher, ${coups[2]} en deux (${tours} après avoir tourné l'île)` + liste(rates));
  // les quartiers : tous leurs lieux dans le cadre, et chacun se touche de là
  for (const q of await p.evaluate(() => ileDesJeux.quartiers())) {
    const aller = async () => { await p.evaluate((id) => { ileDesJeux.retour(); document.querySelector(`#quartiers button[data-q="${id}"]`).click(); }, q.id); await image(p); };
    await aller();
    await capture(p, `quartier-${q.id}-${l}`);
    const vus = (await p.evaluate(() => ileDesJeux.lieux())).filter(v => q.lieux.includes(v.nom));
    const dehors = vus.filter(v => v.x < 8 || v.x > l - 8 || v.y < z.haut || v.y > z.bas).map(v => v.nom), manques = [];
    for (const v of vus) {
      if (v.cache || dehors.includes(v.nom)) { if (v.cache) manques.push(v.nom + ' (caché)'); continue; }
      await aller();
      if (!await choisir(p, v.nom, 10)) manques.push(`${v.nom} (choisi : ${(await etat(p)).lieu})`);
    }
    ok(!dehors.length && !manques.length, `quartier ${q.id} : ses ${q.lieux.length} lieux sont dans le cadre et se touchent en deux gestes au plus` + liste(dehors.map(n => n + ' hors cadre').concat(manques)));
  }
  ok(p.erreurs.length === 0, 'aucune erreur ni avertissement dans la console' + liste(p.erreurs));
  await p.context().close();
}

async function reste(b) {
  console.log('\n--- pincer un îlot ---');
  let p = await ouvrir(b, 1024, 768);
  await pret(p);
  const cdp = await p.context().newCDPSession(p);
  const doigts = (type, pts) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: pts.map(([x, y], id) => ({ x, y, id })) });
  let v = await lieu(p, 'mesures');
  const pincer = async (x, y, de, a) => {
    await doigts('touchStart', [[x - de, y], [x + de, y]]);
    for (let i = 1; i <= 6; i++) { const e = de + (a - de) * i / 6; await doigts('touchMove', [[x - e, y], [x + e, y]]); }
    await doigts('touchEnd', []); await image(p);
  };
  const d0 = (await etat(p)).dist;
  await pincer(v.x, v.y, 40, 110);
  const w = await lieu(p, 'mesures');
  ok((await etat(p)).dist < d0 * 0.5 && Math.hypot(w.x - v.x, w.y - v.y) < 60, `écarter deux doigts sur un îlot rapproche de cet îlot, qui reste sous les doigts (${Math.hypot(w.x - v.x, w.y - v.y).toFixed(0)} px d'écart)`);
  ok(await p.locator('#retour').isVisible(), '« Toute l\'île » apparaît dès qu\'on s\'est approché');
  for (let i = 0; i < 4; i++) await pincer(512, 380, 150, 40);
  const e = await etat(p);
  const tous = await p.evaluate(() => ileDesJeux.lieux());
  ok(!e.pres && e.dist <= e.distTout * 1.11 && tous.every(v => v.x > 0 && v.x < 1024 && v.y > 0 && v.y < 768), 'pincer à fond ramène tout l\'archipel dans le cadre, sans aller se perdre au large');

  console.log('\n--- ce qui bouge sur l\'eau, le mode allégé ---');
  await p.context().close();
  p = await ouvrir(b, 1024, 768, { reducedMotion: 'no-preference' });
  await pret(p);
  const eau = await p.evaluate(() => {
    const r = { voilier: 1e9, baleine: 1e9, croise: 1e9, sauts: 0 }; let la = false;
    for (let i = 0; i < 4000; i++) {
      ileDesJeux.avancer(0.25);
      if (i % 40 === 0) ileDesJeux.tourner(i * 0.013);
      const o = ileDesJeux.surLEau(), bal = o.find(x => x.nom === 'baleine');
      o.forEach(x => { r[x.nom] = Math.min(r[x.nom], x.terre); if (bal && x !== bal) r.croise = Math.min(r.croise, Math.hypot(x.x - bal.x, x.z - bal.z)); });
      if (bal && !la) r.sauts++;
      la = !!bal;
    }
    return r;
  });
  ok(eau.voilier > 4, `mille secondes de vie : les voiliers restent à ${eau.voilier.toFixed(1)} au moins de toute terre`);
  ok(eau.sauts > 5 && eau.baleine > 4.5 && eau.croise > 5, `${eau.sauts} sauts de baleine : à ${eau.baleine.toFixed(1)} au moins de toute terre, à ${eau.croise.toFixed(1)} au moins des voiliers`);
  const mesures = {};
  for (const n of [3, 0]) {
    await p.evaluate((n) => { ileDesJeux.niveau(n, true); }, n);
    const t = Date.now(), i0 = (await etat(p)).images;
    await p.waitForTimeout(4000);
    const e = await etat(p);
    mesures[n] = { ms: (Date.now() - t) / (e.images - i0), appels: e.appels, triangles: e.triangles, pixels: e.pixels, ombres: e.ombres };
  }
  ok(mesures[0].ms < mesures[3].ms * 0.7 && mesures[0].triangles < mesures[3].triangles && mesures[0].ombres === 0, `mode allégé : ${mesures[3].ms.toFixed(0)} → ${mesures[0].ms.toFixed(0)} ms par image (rendu logiciel), ${mesures[3].triangles} → ${mesures[0].triangles} triangles, sans ombres`);
  ok(mesures[3].appels <= 80, `${mesures[3].appels} appels de dessin pour tout l'archipel`);
  ok(p.erreurs.length === 0, 'aucune erreur dans la console' + liste(p.erreurs));
  await p.context().close();

  console.log('\n--- mouvement réduit ---');
  p = await ouvrir(b, 1024, 768);
  await pret(p);
  const calme = await p.evaluate(() => {
    const az = ileDesJeux.etat().az; let baleines = 0;
    ileDesJeux.repos(12);
    for (let i = 0; i < 400; i++) { ileDesJeux.avancer(1); baleines += ileDesJeux.surLEau().filter(o => o.nom === 'baleine').length; }
    return { az, baleines };
  });
  await p.waitForTimeout(1500);
  ok(calme.baleines === 0 && Math.abs((await etat(p)).az - calme.az) < 1e-6, 'l\'île ne tourne pas seule, la baleine ne saute pas');
  await p.evaluate(() => document.querySelector('#quartiers button[data-q="monde"]').click());
  ok(!(await etat(p)).enVol, 'on change de vue sans vol de caméra');
  await p.context().close();

  console.log('\n--- sans WebGL ---');
  for (const [l, h] of TAILLES) {
    p = await ouvrir(b, l, h, null, () => { const vrai = HTMLCanvasElement.prototype.getContext; HTMLCanvasElement.prototype.getContext = function (t) { return /webgl/.test(t) ? null : vrai.apply(this, arguments); }; });
    await p.waitForSelector('#liste-jeux a.jeu');
    const s = await p.evaluate(() => ({ jeux: ILE_DES_JEUX.jeux.length, liens: document.querySelectorAll('#liste-jeux a.jeu').length, large: document.documentElement.scrollWidth, toile: document.getElementById('toile').offsetHeight,
      sauts: [...document.querySelectorAll('.aller a')].filter(a => document.querySelector(a.getAttribute('href'))).length, dit: document.querySelector('#liste .dit').textContent }));
    ok(s.liens === s.jeux && s.large <= l && s.toile === 0 && s.sauts === 5, `${l} x ${h} : la liste prend toute la page, ${s.liens} liens, cinq raccourcis de quartier, rien ne dépasse — « ${s.dit} »`);
    if (CAPTURES) await p.screenshot({ path: `${CAPTURES}/sans-webgl-${l}.png` });
    await p.context().close();
  }
}

(async () => {
  const b = await chromium.launch({ args: ARGS }), quoi = process.argv[2];
  for (const [l, h] of TAILLES) if (!quoi || quoi === `${l}x${h}`) await taille(b, l, h);
  if (!quoi || quoi === 'reste') await reste(b);
  await b.close();
  console.log(echecs ? `\n${echecs} ÉCHEC(S)` : '\nTout est bon.');
  process.exit(echecs ? 1 : 0);
})().catch((e) => { console.error(e); process.exit(1); });
