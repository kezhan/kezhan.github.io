// Rejoue vraiment « Le musée des dinosaures » dans Chromium (WebGL logiciel) et affiche OK / ÉCHEC.
//
//   1. servir la racine du site :      python3 -m http.server 8802
//   2. lancer :                        node jeu-3d-dinos/outils/jouer.mjs [adresse] [dossier_captures] [parties]
//      adresse par défaut   http://localhost:8802/jeu-3d-dinos/
//      captures par défaut  /tmp/musee-dinos-captures
//      parties (toutes par défaut) : parcours,tailles,limites,perf   (ex. « node … jouer.mjs '' '' limites,perf »)
//
// Ce qui est rejoué : les 8 missions des deux âges en entier (une erreur puis la réussite à chaque sorte d'étape, souris et
// doigt), les 5 tailles d'écran (cibles tactiles, texte coupé, pièces hors champ, erreurs de console), les cas limites
// (touches répétées, deux doigts, retour au plan en pleine mission, rechargement, localStorage interdit, paquet.js absent,
// pas de voix, pas de WebGL, perte du contexte WebGL, écran qui tourne) et les chiffres de performance.
// Playwright doit être installé (npm i playwright) ; le jeu accepte ?q=0 (qualité fixe) et ?vite (sans temps de lecture).
import { createRequire } from 'module';
import fs from 'fs';
const require = createRequire(import.meta.url);
let chromium;
try { ({ chromium } = require('playwright')); } catch (e) { ({ chromium } = createRequire('/usr/lib/node_modules/')('playwright')); }
const { ANIMAUX, MISSIONS, PERIODES } = await import('../donnees.js');

const URL0 = process.argv[2] || 'http://localhost:8802/jeu-3d-dinos/';
const OUT = process.argv[3] || '/tmp/musee-dinos-captures';
const PARTIES = (process.argv[4] || 'parcours,tailles,limites,perf').split(',');
fs.mkdirSync(OUT, { recursive: true });
const ARGS = ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'];
let fautes = 0, bons = 0;
const ok = (c, m) => { console.log((c ? 'OK    ' : 'ÉCHEC ') + m); c ? bons++ : fautes++; return c; };
const TAILLES = [[1180, 820], [1024, 768], [820, 1180], [390, 844], [844, 390]];

// ------------------------------------------------------------------ outils
async function ouvrir(b, opts = {}, q = '', prepare) {
  const c = await b.newContext({ viewport: { width: 1180, height: 820 }, ...opts });
  if (prepare) await prepare(c);
  const p = await c.newPage(); p.erreurs = []; p.tactile = !!opts.hasTouch;
  p.on('console', m => { if (m.type() === 'error' && !/Failed to load resource/.test(m.text())) p.erreurs.push(m.text()); });
  p.on('pageerror', e => p.erreurs.push('exception : ' + e.message));
  p.on('requestfailed', r => { if (!/fonts\.g|paquet\.js/.test(r.url())) p.erreurs.push('requête perdue : ' + r.url()); });
  p.on('response', r => { if (r.status() >= 400 && !/fonts\.g|paquet\.js|favicon/.test(r.url())) p.erreurs.push(r.status() + ' ' + r.url()); });
  await p.goto(URL0 + q);
  return p;
}
const pret = (p, tout = true) => p.waitForFunction(t => window.__jeu && document.body.dataset.ecran !== 'charge' && (!t || __jeu.pret), tout, { timeout: 90000 });
const ecran = p => p.evaluate(() => document.body.dataset.ecran);
const sansVoile = p => p.waitForFunction(() => !document.getElementById('voile').classList.contains('vu'), null, { timeout: 15000 });
const clic = async (p, sel) => { if (p.tactile) await p.tap(sel, { force: true }); else await p.click(sel, { force: true }); };
const touche = async (p, x, y) => { if (p.tactile) await p.touchscreen.tap(x, y); else await p.mouse.click(x, y); };
const texte = p => p.evaluate(() => document.getElementById('texte').textContent.replace(/[\u00a0\u202f]/g, ' '));
const aide = p => p.evaluate(() => { const a = document.getElementById('aide'); return a.hidden ? '' : a.textContent.replace(/[\u00a0\u202f]/g, ' '); });
const prise = async (p, nom) => { await p.waitForTimeout(150); await p.screenshot({ path: `${OUT}/${nom}.png` }); };
/** la scène est-elle vraiment dessinée ? on compte les nuances de la toile */
async function nuances(p) {
  const png = await p.locator('#toile').screenshot();
  return p.evaluate(async b64 => { const i = new Image(); i.src = 'data:image/png;base64,' + b64; await i.decode(); const c = document.createElement('canvas'); c.width = 160; c.height = 100; const g = c.getContext('2d'); g.drawImage(i, 0, 0, 160, 100); const d = g.getImageData(0, 0, 160, 100).data, s = new Set(); for (let k = 0; k < d.length; k += 4) s.add((d[k] >> 3) + ',' + (d[k + 1] >> 3) + ',' + (d[k + 2] >> 3)); return s.size; }, png.toString('base64'));
}
/** glisser, à la souris ou au doigt (CDP) */
async function glisse(p, de, vers, pas = 8, lache = true) {
  if (p.tactile) {
    const s = p.cdp || (p.cdp = await p.context().newCDPSession(p));
    await s.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: de.x, y: de.y, id: 1 }] });
    for (let i = 1; i <= pas; i++) { await s.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: de.x + (vers.x - de.x) * i / pas, y: de.y + (vers.y - de.y) * i / pas, id: 1 }] }); await p.waitForTimeout(40); }
    await p.waitForTimeout(350);
    if (lache) await s.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  } else {
    await p.mouse.move(de.x, de.y); await p.mouse.down();
    for (let i = 1; i <= pas; i++) { await p.mouse.move(de.x + (vers.x - de.x) * i / pas, de.y + (vers.y - de.y) * i / pas); await p.waitForTimeout(40); }
    await p.waitForTimeout(350);
    if (lache) await p.mouse.up();
  }
}
const pieces = p => p.evaluate(() => (__jeu.pieces ? __jeu.pieces() : []));
const attendSuite = (p, t = 60000) => p.waitForSelector('#suite:not([hidden])', { timeout: t });

// ------------------------------------------------------------------ jouer chaque sorte d'étape
async function joueMonte(p, e, o) {
  const nom = `${o.nom}-monte-${e.a}`;
  await p.waitForFunction(() => __jeu.etat.etape === 'monte' && __jeu.pieces && __jeu.pieces().length > 0, null, { timeout: 30000 }); await sansVoile(p); await p.waitForTimeout(400);
  let P = await pieces(p); const n0 = P.length;
  const vp = p.viewportSize();
  if (o.verif) {
    const dehors = P.filter(q => q.de.x < 10 || q.de.x > vp.width - 10 || q.de.y < 60 || q.de.y > vp.height - 5);
    ok(!dehors.length, `${nom} : les ${n0} pièces du plateau sont à l'écran` + (dehors.length ? ' — dehors : ' + JSON.stringify(dehors.map(d => [d.nom, Math.round(d.de.x), Math.round(d.de.y)])) : ''));
    const cibles = P.filter(q => q.vers.x < 0 || q.vers.x > vp.width || q.vers.y < 50 || q.vers.y > vp.height);
    ok(!cibles.length, `${nom} : toutes les places du squelette sont à l'écran`);
  }
  if (o.capture) await prise(p, nom);
  if (o.erreur) {
    const q = P[0], loin = { x: q.vers.x > vp.width / 2 ? 40 : vp.width - 40, y: vp.height * .45 };
    await glisse(p, q.de, loin); await p.waitForTimeout(600);
    const a = await aide(p), P2 = await pieces(p);
    ok(P2.length === n0 && /Essaie encore|forme qui brille/.test(a), `${nom} : une pièce lâchée au mauvais endroit revient, avec une aide (« ${a} »)`);
    if (o.capture) await prise(p, nom + '-erreur');
    await p.waitForTimeout(500);
  }
  for (let garde = 0; garde < 40; garde++) {
    P = await pieces(p); if (!P.length) break;
    await glisse(p, P[0].de, P[0].vers); await p.waitForTimeout(450);
  }
  ok(!(await pieces(p)).length, `${nom} : les ${n0} pièces sont posées`);
  await attendSuite(p); await p.waitForTimeout(o.vite ? 300 : 1500);
  if (o.capture) await prise(p, nom + '-debout');
  await clic(p, '#suite');
  await p.waitForSelector('#fiche:not([hidden])', { timeout: 60000 }); await attendSuite(p); await p.waitForTimeout(o.vite ? 600 : 2500);
  const f = await p.evaluate(() => ({ nom: document.getElementById('ficheNom').textContent, faits: document.querySelectorAll('#ficheFaits li').length, amb: __jeu.scene.fog ? 1 : 0 }));
  ok(f.nom === ANIMAUX[e.a].nom && f.faits >= 2 && f.amb === 1, `${nom} : l'animal reprend vie dans son paysage, fiche « ${f.nom} » (${f.faits} faits)`);
  if (o.capture) await prise(p, nom + '-vie');
  if (o.verif) await verifEcran(p, nom + '-vie');
  await clic(p, '#suite');
}
async function joueTouche(p, e, o) {
  for (let mi = 0; mi < e.manches.length; mi++) {
    const M = e.manches[mi], nom = `${o.nom}-touche-${mi + 1}`;
    await p.waitForFunction(q => __jeu.etat.etape === 'touche' && __jeu.cibles && document.getElementById('texte').textContent.replace(/[\u00a0\u202f]/g, ' ') === q, M.q, { timeout: 60000 }); await sansVoile(p); await p.waitForTimeout(350);
    const C = await p.evaluate(() => __jeu.cibles()), vp = p.viewportSize();
    if (o.verif) ok(C.every(c => c.x > 20 && c.x < vp.width - 20 && c.y > 70 && c.y < vp.height - 10), `${nom} : les ${C.length} animaux sont à l'écran`);
    if (o.capture) await prise(p, nom);
    if (o.erreur && mi < 2) {
      const faux = C.find(c => !c.bon); await touche(p, faux.x, faux.y); await p.waitForTimeout(500);
      const a = await aide(p);
      ok(a.length > 10 && (await texte(p)) === M.q, `${nom} : mauvais animal → aide, et on peut rejouer (« ${a.slice(0, 70)}… »)`);
      if (o.capture && mi === 0) await prise(p, nom + '-erreur');
    }
    const bon = C.find(c => c.bon); await touche(p, bon.x, bon.y); await p.waitForTimeout(300);
    ok((await texte(p)) === M.bravo, `${nom} : « ${M.q} » → « ${M.bravo.slice(0, 50)}… »`);
  }
}
async function joueChoix(p, e, o) {
  for (let mi = 0; mi < e.manches.length; mi++) {
    const M = e.manches[mi], nom = `${o.nom}-choix-${mi + 1}`;
    await p.waitForFunction(q => !document.getElementById('choix').hidden && document.getElementById('choix').dataset.fini !== '1' && document.getElementById('texte').textContent.replace(/[\u00a0\u202f]/g, ' ') === q, M.q, { timeout: 60000 }); await sansVoile(p); await p.waitForTimeout(400);
    if (o.capture) await prise(p, nom);
    if (o.verif) await verifEcran(p, nom);
    const bon = M.options.findIndex(x => x.ok);
    if (o.erreur) {
      const faux = M.options.findIndex(x => !x.ok); await clic(p, `.option:nth-child(${faux + 1})`); await p.waitForTimeout(350);
      const a = await aide(p);
      ok(a.length > 10 && await p.evaluate(i => document.querySelectorAll('.option')[i].classList.contains('non'), faux), `${nom} : mauvaise réponse grisée, aide « ${a.slice(0, 70)}… »`);
      if (o.capture && mi === 0) await prise(p, nom + '-erreur');
    }
    await clic(p, `.option:nth-child(${bon + 1})`); await p.waitForTimeout(250);
    ok((await texte(p)) === M.bravo, `${nom} : « ${M.q} » → ${M.options[bon].t}`);
    if (o.capture && M.scene.apres) { await p.waitForTimeout(900); await prise(p, nom + '-apres'); }
  }
  await attendSuite(p); await clic(p, '#suite');
}
async function joueFrise(p, e, o) {
  for (let i = 0; i < e.animaux.length; i++) {
    const id = e.animaux[i], d = ANIMAUX[id], nom = `${o.nom}-frise-${i + 1}`, q = 'Quand vivait ' + d.le + ' ? Pose-le sur la frise du temps.';
    await p.waitForFunction(q => !document.getElementById('frise').hidden && document.getElementById('frise').dataset.fini !== '1' && document.getElementById('texte').textContent.replace(/[\u00a0\u202f]/g, ' ') === q, q, { timeout: 60000 }); await sansVoile(p); await p.waitForTimeout(350);
    if (o.capture && (i === 0 || i === 2 || i === 5)) await prise(p, nom);
    if (o.verif && i === 0) await verifEcran(p, nom);
    if (o.erreur && i < 3) {
      const faux = PERIODES.find(x => x.cle !== d.periode).cle; await clic(p, `.periode[data-p="${faux}"]`); await p.waitForTimeout(350);
      const a = await aide(p), tot = PERIODES.findIndex(x => x.cle === faux) > PERIODES.findIndex(x => x.cle === d.periode);
      ok(new RegExp(tot ? 'plus tôt.*gauche' : 'plus tard.*droite').test(a), `${nom} : mauvaise période → « ${a} »`);
    }
    // le « Oui ! » ne reste que 350 ms à l'écran avec ?vite : on le guette dès le clic, sans attendre un délai fixe
    const oui = p.waitForFunction(t => document.getElementById('texte').textContent.replace(/[\u00a0\u202f]/g, ' ') === t, 'Oui ! ' + d.quand, { timeout: 3000, polling: 30 }).then(() => true, () => false);
    await clic(p, `.periode[data-p="${d.periode}"]`);
    ok(await oui, `${nom} : ${d.nom} → ${d.periode}`); await p.waitForTimeout(100);
  }
  await attendSuite(p);
  const rangs = await p.evaluate(() => [...document.querySelectorAll('.periode')].map(b => b.querySelectorAll('img').length));
  ok(rangs.join() === '1,2,3', `${o.nom}-frise : 1 animal au Trias, 2 au Jurassique, 3 au Crétacé (${rangs})`);
  if (o.capture) await prise(p, o.nom + '-frise-fin');
  if (o.verif) await verifEcran(p, o.nom + '-frise-fin');
  await clic(p, '#suite');
}
async function joueFouille(p, e, o) {
  const nom = `${o.nom}-fouille-${e.a}`;
  await p.waitForFunction(() => __jeu.etat.etape === 'fouille' && __jeu.fouille, null, { timeout: 30000 }); await sansVoile(p); await p.waitForTimeout(400);
  const F = await p.evaluate(() => __jeu.fouille()), vp = p.viewportSize();
  if (o.verif) ok(F.x0 > -5 && F.x1 < vp.width + 5 && F.y0 > 50 && F.y1 < vp.height + 5, `${nom} : le bac de fouille est à l'écran (${[F.x0, F.y0, F.x1, F.y1].map(Math.round)})`);
  if (o.capture) await prise(p, nom);
  // on frotte en lignes, comme un enfant
  const s = p.tactile ? (p.cdp || (p.cdp = await p.context().newCDPSession(p))) : null;
  const bas = async (x, y) => s ? s.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x, y, id: 1 }] }) : (await p.mouse.move(x, y), p.mouse.down());
  const va = async (x, y) => s ? s.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x, y, id: 1 }] }) : p.mouse.move(x, y);
  const haut = async () => s ? s.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }) : p.mouse.up();
  const L = 9; let fini = false;
  for (let l = 0; l < L && !fini; l++) {
    const y = F.y0 + (F.y1 - F.y0) * (l + .5) / L, x0 = F.x0 + 8, x1 = F.x1 - 8;
    await bas(l % 2 ? x1 : x0, y);
    for (let k = 1; k <= 10; k++) await va(l % 2 ? x1 + (x0 - x1) * k / 10 : x0 + (x1 - x0) * k / 10, y + (k % 2 ? 6 : -6));
    await haut(); await p.waitForTimeout(60);
    if (o.capture && l === 3) await prise(p, nom + '-milieu');
    fini = await p.evaluate(() => !__jeu.fouille || __jeu.fouille().reste <= .2);
  }
  ok(fini, `${nom} : le sable frotté dégage le fossile`);
  await p.waitForSelector('.option', { timeout: 30000 }); await p.waitForTimeout(400);
  if (o.capture) await prise(p, nom + '-question');
  if (o.verif) await verifEcran(p, nom + '-question');
  if (o.erreur) {
    const faux = e.options.findIndex(x => x !== e.a); await clic(p, `.option:nth-child(${faux + 1})`); await p.waitForTimeout(350);
    ok((await aide(p)) === e.non, `${nom} : mauvais crâne → « ${e.non} »`);
  }
  await clic(p, `.option:nth-child(${e.options.indexOf(e.a) + 1})`); await p.waitForTimeout(250);
  ok((await texte(p)) === e.bravo, `${nom} : ${e.q} → ${ANIMAUX[e.a].nom}`);
  await attendSuite(p); await clic(p, '#suite');
}
const JOUE = { monte: joueMonte, touche: joueTouche, choix: joueChoix, frise: joueFrise, fouille: joueFouille };
/** joue la mission affichée, jusqu'au plan ou à l'écran de fin de salle */
async function joueMission(p, age, i, o = {}) {
  o = { nom: `${age}ans-m${i + 1}`, ...o };
  await p.waitForFunction(i => document.body.dataset.ecran === 'jeu' && __jeu.etat.mission === i, i, { timeout: 90000 });
  const num = await p.evaluate(() => document.getElementById('num').textContent);
  if (num !== `Mission ${i + 1} / 8`) ok(false, `${o.nom} : étiquette « ${num} »`);
  for (const e of MISSIONS[age][i].etapes) await JOUE[e.t](p, e, o);
  await p.waitForFunction(() => ['plan', 'fin'].includes(document.body.dataset.ecran), null, { timeout: 30000 });
  await sansVoile(p);
  return ecran(p);
}

// ------------------------------------------------------------------ ce qu'on vérifie sur chaque écran
/** cibles tactiles d'au moins 44 px, rien qui dépasse de l'écran, texte non coupé, pas de chevauchement de l'interface */
async function verifEcran(p, nom) {
  const r = await p.evaluate(() => {
    const vus = [...document.querySelectorAll('a, button')].filter(e => { const r = e.getBoundingClientRect(), s = getComputedStyle(e); return r.width > 0 && r.height > 0 && s.visibility !== 'hidden' && !e.closest('[hidden]'); });
    const W = innerWidth, H = innerHeight, petits = [], dehors = [], coupes = [], dessus = [];
    for (const e of vus) { const b = e.getBoundingClientRect(); if (b.width < 43.5 || b.height < 43.5) petits.push((e.id || e.className) + ' ' + Math.round(b.width) + 'x' + Math.round(b.height)); }
    const blocs = [...document.querySelectorAll('#haut > a, #haut > button, #num, #consigne, #aide, #fiche, #suite, #choix .option, #frise, .age, .salle, #changerAge, h1, h2, .histoire, .sur, #finSuite, #paquet')].filter(e => { const r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0 && !e.closest('[hidden]'); });
    for (const e of blocs) { const b = e.getBoundingClientRect(); if (b.left < -1 || b.top < -1 || b.right > W + 1 || b.bottom > H + 1) dehors.push((e.id || e.className || e.tagName) + ' ' + [b.left, b.top, b.right, b.bottom].map(Math.round)); if (e.scrollWidth > e.clientWidth + 2 && getComputedStyle(e).overflow !== 'visible') coupes.push(e.id || e.className); }
    const touche = (a, b) => a.left < b.right - 2 && b.left < a.right - 2 && a.top < b.bottom - 2 && b.top < a.bottom - 2;
    const groupes = [...document.querySelectorAll('#haut > a, #haut > button, #num, #consigne, #aide, #fiche, #suite, #choix, #frise')].filter(e => { const r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0 && !e.closest('[hidden]'); });
    for (let i = 0; i < groupes.length; i++) for (let j = i + 1; j < groupes.length; j++) if (touche(groupes[i].getBoundingClientRect(), groupes[j].getBoundingClientRect())) dessus.push(groupes[i].id + '/' + groupes[j].id);
    return { petits, dehors, coupes, dessus };
  });
  const tout = [...r.petits.map(x => 'cible < 44 px : ' + x), ...r.dehors.map(x => 'hors écran : ' + x), ...r.coupes.map(x => 'coupé : ' + x), ...r.dessus.map(x => 'chevauchement : ' + x)];
  ok(!tout.length, `${nom} : interface lisible (cibles ≥ 44 px, rien de coupé ni de superposé)` + (tout.length ? ' — ' + tout.join(' ; ') : ''));
}
const sansErreur = (p, nom) => ok(!p.erreurs.length, `${nom} : aucune erreur dans la console` + (p.erreurs.length ? ' — ' + p.erreurs.slice(0, 4).join(' | ') : ''));

// ------------------------------------------------------------------ 1. les deux parcours complets
async function parcours(b) {
  for (const [age, opts] of [[4, { viewport: { width: 1180, height: 820 } }], [7, { viewport: { width: 1024, height: 768 }, hasTouch: true }]]) {
    console.log(`\n=== Parcours complet ${age} ans (${opts.viewport.width}x${opts.viewport.height}, ${opts.hasTouch ? 'doigt' : 'souris'}) ===`);
    const p = await ouvrir(b, opts, '?q=0&vite'); await pret(p, false);
    ok(await nuances(p) > 60, `accueil : la scène 3D est dessinée (${await nuances(p)} nuances)`);
    await prise(p, `${age}ans-accueil`); await verifEcran(p, 'accueil');
    await clic(p, `.age[data-age="${age}"]`); await p.waitForFunction(() => document.body.dataset.ecran === 'plan');
    let M = await p.evaluate(() => [...document.querySelectorAll('.mission')].map(b => !b.disabled));
    ok(M.length === 8 && M.every(Boolean), 'plan : les huit missions sont ouvertes dès le début');
    await prise(p, `${age}ans-plan`); await verifEcran(p, 'plan');
    for (let i = 0; i < 8; i++) {
      await clic(p, `.mission >> nth=${i}`);
      const fin = await joueMission(p, age, i, { erreur: true, capture: true, verif: true, vite: true });
      const garde = await p.evaluate(a => JSON.parse(localStorage.getItem('musee-dinos'))[a], age);
      ok(garde.includes(i) && fin === (i % 4 === 3 ? 'fin' : 'plan'), `${age} ans, mission ${i + 1} : réussie, gardée (${JSON.stringify(garde)}), écran « ${fin} »`);
      if (fin === 'fin') {
        const f = await p.evaluate(() => ({ t: document.getElementById('finTxt').textContent, paquet: !document.getElementById('paquet').hidden && document.getElementById('paquet').getAttribute('href'), album: localStorage.getItem('cartes-album-' + __jeu.etat.age) }));
        ok(/paquet de Cartes/.test(f.t) && /cartes\/index\.html\?age=/.test(f.paquet || '') && JSON.parse(f.album).paquets === (i === 3 ? 1 : 2), `fin de salle ${i === 3 ? 1 : 2} : paquet de cartes donné (${f.paquet}, album ${f.album})`);
        await prise(p, `${age}ans-fin-salle${i === 3 ? 1 : 2}`); await verifEcran(p, 'fin de salle');
        await clic(p, '#finSuite'); await p.waitForFunction(() => document.body.dataset.ecran === 'plan');
      }
      await sansVoile(p);
    }
    M = await p.evaluate(() => [...document.querySelectorAll('.mission')].map(b => b.classList.contains('faite') && !b.disabled));
    ok(M.every(Boolean) && await p.evaluate(() => document.querySelectorAll('.salle.finie').length) === 2, 'plan : les 8 missions ont leur étoile, les 2 salles sont finies');
    await prise(p, `${age}ans-plan-fini`);
    // rejouer la dernière mission ne redonne pas de paquet
    await clic(p, '.mission >> nth=3'); const fin = await joueMission(p, age, 3, { vite: true });
    const f = await p.evaluate(() => ({ paquet: !document.getElementById('paquet').hidden, n: JSON.parse(localStorage.getItem('cartes-album-' + __jeu.etat.age)).paquets }));
    ok(fin === 'fin' && !f.paquet && f.n === 2, 'rejouer une salle finie ne redonne pas de paquet (toujours 2)');
    // le rechargement garde la progression ; le lien retour mène aux jeux
    await p.reload(); await pret(p, false); await clic(p, `.age[data-age="${age}"]`); await p.waitForFunction(() => document.body.dataset.ecran === 'plan');
    if (age === 7) { ok(await p.evaluate(() => __jeu.etat.age) === 9, 'la série des 7 ans finie, la porte ouvre la série difficile'); await clic(p, '.plusFacile'); }
    ok(await p.evaluate(() => document.querySelectorAll('.mission.faite').length) === 8, 'après rechargement : les 8 missions sont toujours réussies');
    ok(await p.evaluate(() => document.getElementById('retour').getAttribute('href')) === '../jeux/', 'le lien retour mène à ../jeux/');
    sansErreur(p, `parcours ${age} ans`);
    await p.context().close();
  }
}

// ------------------------------------------------------------------ 2. les cinq tailles d'écran
async function tailles(b) {
  const choisies = { 4: [0, 1, 3, 5, 7], 7: [0, 2, 4, 5, 7] };       // chaque sorte d'étape, chaque animal à monter au moins une fois
  for (const [w, h] of TAILLES) {
    console.log(`\n=== Écran ${w}x${h} ===`);
    const tactile = w < 1100;
    for (const age of [4, 7]) {
      const p = await ouvrir(b, { viewport: { width: w, height: h }, hasTouch: tactile, deviceScaleFactor: 1 }, '?q=0&vite&tout'); await pret(p, false);
      if (age === 4) { await prise(p, `t${w}x${h}-accueil`); await verifEcran(p, `${w}x${h} accueil`); }
      await clic(p, `.age[data-age="${age}"]`); await p.waitForFunction(() => document.body.dataset.ecran === 'plan');
      await prise(p, `t${w}x${h}-${age}ans-plan`); await verifEcran(p, `${w}x${h} plan ${age} ans`);
      for (const i of choisies[age]) {
        await sansVoile(p); await clic(p, `.mission >> nth=${i}`);
        const fin = await joueMission(p, age, i, { nom: `t${w}x${h}-${age}ans-m${i + 1}`, capture: true, verif: true, vite: true, erreur: i === 0 });
        if (fin === 'fin') { await prise(p, `t${w}x${h}-${age}ans-fin`); await verifEcran(p, `${w}x${h} fin`); await clic(p, '#finSuite'); await p.waitForFunction(() => document.body.dataset.ecran === 'plan'); }
      }
      sansErreur(p, `${w}x${h}, ${age} ans`);
      await p.context().close();
    }
  }
}

// ------------------------------------------------------------------ 3. les cas limites
async function limites(b) {
  console.log('\n=== Cas limites ===');
  let p;
  // --- retour au plan en pleine mission, puis même mission : les réponses doivent rester
  p = await ouvrir(b, {}, '?q=0&age=4&m=6&tout'); await pret(p);
  await p.waitForSelector('.option'); await sansVoile(p); await p.waitForTimeout(500);
  await clic(p, '.option:nth-child(2)'); await p.waitForTimeout(400);
  await clic(p, '#versPlan'); await p.waitForFunction(() => document.body.dataset.ecran === 'plan');
  await clic(p, '.mission >> nth=5'); await p.waitForSelector('.option'); await p.waitForTimeout(9000);
  ok(await p.evaluate(() => !document.getElementById('choix').hidden && document.querySelectorAll('.option').length === 2 && document.getElementById('suite').hidden), 'plan puis même mission : les réponses restent affichées (pas de minuterie fantôme)');
  // --- bouton plan pendant le fondu d'entrée
  await clic(p, '#versPlan'); await p.waitForFunction(() => document.body.dataset.ecran === 'plan'); await sansVoile(p);
  await p.evaluate(() => { document.querySelectorAll('.mission')[0].click(); setTimeout(() => document.getElementById('versPlan').click(), 80); });
  await p.waitForTimeout(1500);
  ok(await ecran(p) === 'plan' && await p.evaluate(() => { let n = 0; __jeu.scene.traverse(o => { if (o.isMesh && o.name.startsWith('os_')) n++; }); return n; }) > 5, 'plan touché pendant le fondu : on reste au plan, le squelette de l\'entrée est là');
  // --- touches répétées très vite
  await p.evaluate(() => { const m = document.querySelectorAll('.mission'); for (let k = 0; k < 6; k++) m[k % 2 ? 1 : 0].click(); });
  await p.waitForTimeout(2500);
  let e = await p.evaluate(() => ({ ecran: document.body.dataset.ecran, m: __jeu.etat.mission, etape: __jeu.etat.etape, cons: document.getElementById('consigne').hidden }));
  ok(e.ecran === 'jeu' && e.m === 1 && e.etape === 'touche' && !e.cons, `6 touches rapides sur deux missions : une seule démarre proprement (mission ${e.m + 1}, étape ${e.etape})`);
  let C = await p.evaluate(() => __jeu.cibles()), bon = C.find(c => c.bon);
  for (let k = 0; k < 5; k++) await p.mouse.click(bon.x, bon.y, { delay: 5 });
  await p.waitForTimeout(300);
  ok((await texte(p)).startsWith('Oui !'), '5 touches rapides sur le bon animal : une seule réussite');
  for (let k = 0; k < 4; k++) { await clic(p, '#son'); }
  ok(await p.evaluate(() => document.getElementById('son').getAttribute('aria-pressed')) === 'true', 'bouton son touché 4 fois : toujours cohérent');
  await clic(p, '#redire');
  sansErreur(p, 'retours au plan et touches rapides'); await p.context().close();

  // --- doigt qui glisse hors de l'écran, deux doigts, écran qui tourne en pleine mission
  p = await ouvrir(b, { viewport: { width: 1024, height: 768 }, hasTouch: true }, '?q=0&vite&age=7&m=2'); await pret(p);
  await p.waitForFunction(() => __jeu.pieces && __jeu.pieces().length > 0); await sansVoile(p); await p.waitForTimeout(500);
  let P = await pieces(p); const n0 = P.length, s = p.cdp = await p.context().newCDPSession(p);
  await s.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: P[0].de.x, y: P[0].de.y, id: 1 }] });
  await s.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: 500, y: 400, id: 1 }] }); await p.waitForTimeout(200);
  await s.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: 1023, y: 5, id: 1 }] }); await p.waitForTimeout(200);
  await s.send('Input.dispatchTouchEvent', { type: 'touchCancel', touchPoints: [] }); await p.waitForTimeout(900);
  let P2 = await pieces(p);
  ok(P2.length === n0 && Math.hypot(P2[0].de.x - P[0].de.x, P2[0].de.y - P[0].de.y) < 12, 'doigt qui glisse hors de l\'écran (geste annulé) : la pièce revient sur le plateau');
  // deux doigts : le second ne vole pas la pièce, ne casse rien
  await s.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: P[1].de.x, y: P[1].de.y, id: 1 }] });
  await s.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: P[1].de.x, y: P[1].de.y, id: 1 }, { x: P[2].de.x, y: P[2].de.y, id: 2 }] });
  for (let k = 1; k <= 8; k++) { await s.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: P[1].de.x + (P[1].vers.x - P[1].de.x) * k / 8, y: P[1].de.y + (P[1].vers.y - P[1].de.y) * k / 8, id: 1 }, { x: P[2].de.x + k * 5, y: P[2].de.y - k * 9, id: 2 }] }); await p.waitForTimeout(40); }
  await p.waitForTimeout(350);
  await s.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [{ x: P[2].de.x + 40, y: P[2].de.y - 72, id: 2 }] });
  await s.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await p.waitForTimeout(700);
  P2 = await pieces(p);
  ok(P2.length === n0 - 1, `deux doigts : la pièce du premier doigt est posée, l'autre n'a pas bougé (${n0} → ${P2.length} pièces)`);
  // l'écran tourne : les pièces restantes doivent rester attrapables
  await p.setViewportSize({ width: 768, height: 1024 }); await p.waitForTimeout(700);
  P = await pieces(p);
  ok(P.every(q => q.de.x > 10 && q.de.x < 758 && q.de.y > 60 && q.de.y < 1020 && q.vers.x > 0 && q.vers.x < 768 && q.vers.y > 50), 'l\'écran tourne en pleine mission : les pièces et le squelette sont recadrés');
  await prise(p, 'limite-ecran-tourne');
  for (let g = 0; g < 30; g++) { P = await pieces(p); if (!P.length) break; await glisse(p, P[0].de, P[0].vers); await p.waitForTimeout(400); }
  ok(!(await pieces(p)).length, 'après rotation, le squelette se termine quand même');
  await attendSuite(p); await p.setViewportSize({ width: 1024, height: 768 }); await p.waitForTimeout(500); await clic(p, '#suite');
  await p.waitForSelector('#fiche:not([hidden])', { timeout: 60000 });
  // rechargement en pleine mission : retour à l'accueil, rien de cassé, mission non comptée
  await p.reload(); await pret(p);
  ok(await p.evaluate(() => document.body.dataset.ecran === 'jeu' && !(JSON.parse(localStorage.getItem('musee-dinos') || '{}')[7] || []).includes(1)), 'rechargement en pleine mission : la mission repart du début, elle n\'est pas comptée');
  sansErreur(p, 'doigts, rotation, rechargement'); await p.context().close();

  // --- localStorage interdit
  p = await ouvrir(b, {}, '?q=0&vite&age=4&m=6', c => c.addInitScript(() => { Object.defineProperty(window, 'localStorage', { get() { throw new DOMException('refusé', 'SecurityError'); } }); }));
  await pret(p);
  let fin = await joueMission(p, 4, 5, { vite: true });
  let M = await p.evaluate(() => [...document.querySelectorAll('.mission')].map(b => (b.classList.contains('faite') ? 'F' : '') + (b.classList.contains('suivante') ? 'S' : '') + (b.disabled ? 'x' : '')));
  ok(fin === 'plan' && M[5] === 'F' && M[0] === 'S', `localStorage interdit : le jeu marche, la mission réussie est gardée le temps de la visite (${M.join(' ')})`);
  sansErreur(p, 'localStorage interdit'); await p.context().close();
  // --- localStorage abîmé
  p = await ouvrir(b, {}, '?q=0', c => c.addInitScript(() => { try { localStorage.setItem('musee-dinos', 'null'); } catch (e) {} })); await pret(p, false);
  await clic(p, '.age[data-age="4"]'); await p.waitForTimeout(600);
  ok(await ecran(p) === 'plan' && await p.evaluate(() => document.querySelectorAll('.mission').length) === 8, 'progression abîmée (« null ») : le plan s\'ouvre quand même');
  sansErreur(p, 'progression abîmée'); await p.context().close();
  // --- ancienne progression : mêmes clé et format
  p = await ouvrir(b, {}, '?q=0', c => c.addInitScript(() => { try { localStorage.setItem('musee-dinos', '{"4":[0,1,2],"7":[0]}'); } catch (e) {} })); await pret(p, false);
  await clic(p, '.age[data-age="4"]'); await p.waitForFunction(() => document.body.dataset.ecran === 'plan');
  M = await p.evaluate(() => [...document.querySelectorAll('.mission')].map(b => (b.classList.contains('faite') ? 'F' : '') + (b.classList.contains('suivante') ? 'S' : '') + (b.disabled ? 'x' : '')));
  ok(M.join(',') === 'F,F,F,S,,,,', `progression déjà enregistrée ({"4":[0,1,2]}) relue telle quelle : ${M.join(' ')}`);
  await p.context().close();

  // --- sans ../cartes/paquet.js, sans voix
  p = await ouvrir(b, {}, '?q=0&vite&tout&age=4&m=8', async c => { await c.route('**/cartes/paquet.js', r => r.abort()); await c.addInitScript(() => { try { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined }); } catch (e) {} delete window.SpeechSynthesisUtterance; }); });
  await pret(p);
  ok(await p.evaluate(() => !window.Paquet && !window.speechSynthesis), 'essai sans paquet.js ni synthèse vocale : les deux manquent bien');
  await p.evaluate(() => localStorage.setItem('musee-dinos', '{"4":[4,5,6]}'));
  fin = await joueMission(p, 4, 7, { vite: true });
  let f = await p.evaluate(() => ({ t: document.getElementById('finTxt').textContent, paquet: !document.getElementById('paquet').hidden }));
  ok(fin === 'fin' && !f.paquet && !/paquet/.test(f.t), `sans paquet.js ni voix : la salle se termine, sans annoncer de cartes (« ${f.t} »)`);
  await clic(p, '#redire').catch(() => {});
  sansErreur(p, 'sans paquet.js ni voix'); await p.context().close();

  // --- sans WebGL
  for (const [nom, prep, q] of [['?sansgl=1', null, '?sansgl=1'], ['getContext refusé', c => c.addInitScript(() => { const g = HTMLCanvasElement.prototype.getContext; HTMLCanvasElement.prototype.getContext = function (t, ...a) { return /webgl/.test(t) ? null : g.call(this, t, ...a); }; }), '']]) {
    p = await ouvrir(b, {}, q, prep); await p.waitForTimeout(1200);
    const r = await p.evaluate(() => ({ e: document.body.dataset.ecran, vu: !document.getElementById('sansgl').hidden, lien: document.querySelector('#sansgl a').getAttribute('href'), charge: document.getElementById('charge').hidden, trois: performance.getEntriesByType('resource').some(x => /three/.test(x.name)) }));
    ok(r.e === 'sansgl' && r.vu && r.charge && r.lien === '../jeux/' && !r.trois, `sans WebGL (${nom}) : message gentil, lien retour, three.js non téléchargé`);
    await verifEcran(p, 'sans WebGL'); if (!q) await prise(p, 'limite-sansgl');
    sansErreur(p, `sans WebGL (${nom})`); await p.context().close();
  }
  // --- perte du contexte WebGL
  p = await ouvrir(b, {}, '?q=0&age=4&m=1'); await pret(p); await p.waitForFunction(() => __jeu.pieces && __jeu.pieces().length > 0); await p.waitForTimeout(800);
  const avant = await nuances(p);
  await p.evaluate(() => { window.__ext = __jeu.rendu.getContext().getExtension('WEBGL_lose_context'); window.__ext.loseContext(); });
  await p.waitForTimeout(1000); await p.evaluate(() => window.__ext.restoreContext()); await p.waitForTimeout(1800);
  const apres = await nuances(p);
  ok(apres > avant * .7 && await p.evaluate(() => document.getElementById('panne').hidden), `contexte WebGL perdu puis rendu : l'image revient (${avant} → ${apres} nuances)`);
  P = await pieces(p); await glisse(p, P[0].de, P[0].vers); await p.waitForTimeout(500);
  ok((await pieces(p)).length === P.length - 1, 'après la perte du contexte, on peut continuer à jouer');
  await p.evaluate(() => window.__ext.loseContext()); await p.waitForTimeout(3200);
  ok(await p.evaluate(() => !document.getElementById('panne').hidden), 'contexte perdu pour de bon : un écran propose de réveiller le musée');
  await prise(p, 'limite-contexte-perdu'); await verifEcran(p, 'contexte perdu');
  await Promise.all([p.waitForNavigation(), clic(p, '#recharge2')]); await pret(p);
  ok(await ecran(p) === 'jeu', 'le bouton « Réveiller le musée » recharge la page');
  sansErreur(p, 'perte du contexte WebGL'); await p.context().close();

  // --- un modèle qui n'arrive pas
  p = await ouvrir(b, {}, '?q=0', c => c.route('**/modeles/stegosaure.suite.glb.gz', r => r.abort())); await pret(p, false);
  await clic(p, '.age[data-age="4"]'); await p.waitForFunction(() => document.body.dataset.ecran === 'plan'); await clic(p, '.mission >> nth=0');
  await p.waitForSelector('#recharge:not([hidden])', { timeout: 20000 });
  ok(/n’a pas pu ouvrir/.test(await p.evaluate(() => document.getElementById('chargeTxt').textContent)), 'un modèle manquant : message clair et bouton « Recharger la page » (pas d\'écran figé)');
  await prise(p, 'limite-modele-manquant'); await p.context().close();

  // --- le temps de lecture réel (sans ?vite) et le rappel du bouton à 4 ans
  p = await ouvrir(b, {}, '?q=0&age=4&m=6'); await pret(p);
  await p.waitForSelector('.option'); await sansVoile(p); await p.waitForTimeout(400);
  const t0 = Date.now(); await clic(p, '.option:nth-child(2)');
  await p.waitForFunction(() => /Que mange/.test(document.getElementById('texte').textContent), null, { timeout: 30000 });
  const dt = (Date.now() - t0) / 1000;
  ok(dt > 3.5 && dt < 20, `le bravo reste ${dt.toFixed(1)} s à l'écran avant la manche suivante (temps de le lire ou de l'entendre)`);
  sansErreur(p, 'temps de lecture'); await p.context().close();
}

// ------------------------------------------------------------------ 4. performance
async function perf(b) {
  console.log('\n=== Performance (rendu logiciel : comparer, ne pas lire dans l\'absolu) ===');
  // poids et temps de chargement
  let p = await ouvrir(b, {}, ''); let octets = 0, glb = 0; const t0 = Date.now();
  p.on('response', async r => { try { const n = (await r.body()).length; octets += n; if (/\.glb/.test(r.url())) glb += n; } catch (e) {} });
  await p.reload(); await pret(p, false); const tAccueil = Date.now() - t0; await pret(p, true); const tTout = Date.now() - t0;
  await p.waitForTimeout(500);
  console.log(`      poids transféré : ${(octets / 1024).toFixed(0)} Ko (modèles ${(glb / 1024).toFixed(0)} Ko) ; accueil utilisable en ${tAccueil} ms, tout chargé en ${tTout} ms`);
  ok(glb < 2.8e6, `les modèles pèsent moins de 2,8 Mo (${(glb / 1e6).toFixed(2)} Mo)`);      // 2,1 Mo avant les peaux en image et le nouveau paysage
  await p.context().close();
  const scenes = [['accueil', ''], ['plan', '', true], ['4 ans monter', '?age=4&m=1'], ['4 ans toucher', '?age=4&m=2'], ['4 ans crâne', '?age=4&m=6'], ['7 ans fouille', '?age=7&m=1'], ['7 ans tailles', '?age=7&m=3'], ['7 ans frise', '?age=7&m=5']];
  const T = {};
  for (const [nom, q, plan] of scenes) {
    p = await ouvrir(b, { deviceScaleFactor: 1 }, q + (q ? '&' : '?') + 'q=0'); await pret(p);
    if (plan) { await clic(p, '.age[data-age="4"]'); }
    await p.waitForTimeout(2500);
    T[nom] = await p.evaluate(() => new Promise(res => {
      const r = __jeu.rendu, gl = r.getContext(), px = new Uint8Array(4), n0 = __jeu.dessinees, t0 = performance.now(); let n = 0;
      (function f(t) { n++; if (t - t0 < 3000) return requestAnimationFrame(f);
        // comme dans le jeu, l'ombre du soleil n'est recalculée qu'une image sur deux : on mesure les deux sortes d'images
        let s = 0, tri = 0, triMax = 0, appels = 0;
        for (let i = 0; i < 6; i++) {
          if (__jeu.soleil) __jeu.soleil.shadow.needsUpdate = i % 2 === 0;
          const a = performance.now(); r.render(__jeu.scene, __jeu.cam); gl.readPixels(0, 0, 1, 1, gl.RGBA, gl.UNSIGNED_BYTE, px); s += performance.now() - a;
          tri += r.info.render.triangles; triMax = Math.max(triMax, r.info.render.triangles); appels = Math.max(appels, r.info.render.calls);
        }
        res({ 'tours/s': Math.round(n / 3), 'dessinées/s': Math.round((__jeu.dessinees - n0) / 3 * 10) / 10, 'ms par image': Math.round(s / 6), appels, triangles: Math.round(tri / 6), 'triangles (image avec ombre)': triMax });
      })(t0);
    }));
    sansErreur(p, 'perf ' + nom); await p.context().close();
  }
  console.table(T);
  ok(T.plan['dessinées/s'] <= 3 && T['4 ans monter']['dessinées/s'] <= 3 && T['7 ans fouille']['dessinées/s'] <= 3, 'rien ne bouge (plan, plateau d\'os, bac de fouille) : presque plus rien n\'est redessiné');
  // dedans et à la fouille, le budget de toujours ; dans la forêt, celui de LISEZMOI.md (les appels : 49 mesurés depuis GR1)
  const dehors = ['4 ans toucher', '7 ans tailles', '7 ans frise'];
  ok(Object.entries(T).every(([n, x]) => dehors.includes(n) || x.appels <= 40 && x.triangles <= 45000), 'musée et fouille : jamais plus de 40 appels de dessin ni de 45 000 triangles par image en moyenne');
  ok(dehors.every(n => T[n].appels <= 50 && T[n].triangles <= 150000), 'forêt : jamais plus de 50 appels de dessin ni de 150 000 triangles par image en moyenne');
  // la qualité baisse toute seule sur un appareil lent (ici : le rendu logiciel, écran à 2 points par point)
  p = await ouvrir(b, { deviceScaleFactor: 2 }, ''); await pret(p, false);
  const q0 = await p.evaluate(() => ({ n: __jeu.qualite.niveau, pr: __jeu.qualite.pr, w: __jeu.rendu.domElement.width }));
  await p.waitForTimeout(9000);
  const q1 = await p.evaluate(() => ({ n: __jeu.qualite.niveau, pr: __jeu.qualite.pr, w: __jeu.rendu.domElement.width, ips: __jeu.ips }));
  ok(q0.pr <= 1.75 && q1.n > q0.n && q1.w < q0.w, `appareil lent : la qualité baisse toute seule (niveau ${q0.n} → ${q1.n}, toile ${q0.w} → ${q1.w} px de large, ${q1.ips} images/s)`);
  sansErreur(p, 'qualité adaptative'); await p.context().close();
}

const b = await chromium.launch({ args: ARGS });
try {
  if (PARTIES.includes('parcours')) await parcours(b);
  if (PARTIES.includes('tailles')) await tailles(b);
  if (PARTIES.includes('limites')) await limites(b);
  if (PARTIES.includes('perf')) await perf(b);
} catch (e) { ok(false, 'le script s\'est arrêté : ' + (e.stack || e).toString().split('\n').slice(0, 4).join(' / ')); }
await b.close();
console.log(`\n${fautes ? 'ÉCHEC' : 'OK'} — ${bons} vérifications réussies, ${fautes} échec(s). Captures : ${OUT}`);
process.exit(fautes ? 1 : 0);
